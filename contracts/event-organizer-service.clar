;; ==================================================
;; Community Event Organizer Contract
;; ==================================================
;; A comprehensive event management system with RSVP tracking,
;; payment collection, and resource planning capabilities.

;; ==================================================
;; Constants and Error Codes
;; ==================================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_EVENT_NOT_FOUND (err u1002))
(define-constant ERR_EVENT_FULL (err u1003))
(define-constant ERR_ALREADY_REGISTERED (err u1004))
(define-constant ERR_NOT_REGISTERED (err u1005))
(define-constant ERR_PAYMENT_REQUIRED (err u1006))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u1007))
(define-constant ERR_EVENT_ENDED (err u1008))
(define-constant ERR_INVALID_CAPACITY (err u1009))
(define-constant ERR_REFUND_FAILED (err u1010))
(define-constant ERR_RESOURCE_NOT_FOUND (err u1011))
(define-constant ERR_INSUFFICIENT_RESOURCES (err u1012))

;; ==================================================
;; Data Variables
;; ==================================================

(define-data-var next-event-id uint u1)
(define-data-var next-resource-id uint u1)

;; ==================================================
;; Data Maps
;; ==================================================

;; Event storage
(define-map events
  { event-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    start-block: uint,
    end-block: uint,
    max-capacity: uint,
    current-attendees: uint,
    ticket-price: uint,
    is-active: bool,
    created-at: uint
  })

;; RSVP tracking
(define-map rsvps
  { event-id: uint, attendee: principal }
  {
    registered-at: uint,
    payment-amount: uint,
    status: (string-ascii 20) ;; "confirmed", "cancelled", "waitlist"
  })

;; Resource planning
(define-map resources
  { resource-id: uint }
  {
    name: (string-ascii 100),
    quantity-available: uint,
    cost-per-unit: uint,
    owner: principal
  })

;; Event resource allocation
(define-map event-resources
  { event-id: uint, resource-id: uint }
  {
    quantity-allocated: uint,
    total-cost: uint,
    allocated-at: uint
  })

;; Event organizer permissions
(define-map authorized-organizers
  { organizer: principal }
  { is-authorized: bool })

;; ==================================================
;; Authorization Functions
;; ==================================================

(define-private (is-contract-owner (caller principal))
  (is-eq caller CONTRACT_OWNER))

(define-private (is-authorized-organizer (caller principal))
  (or
    (is-contract-owner caller)
    (default-to false (get is-authorized (map-get? authorized-organizers { organizer: caller })))))

(define-private (is-event-organizer (event-id uint) (caller principal))
  (match (map-get? events { event-id: event-id })
    event-data (is-eq caller (get organizer event-data))
    false))

;; ==================================================
;; Event Management Functions
;; ==================================================

(define-public (create-event
  (title (string-ascii 100))
  (description (string-ascii 500))
  (start-block uint)
  (end-block uint)
  (max-capacity uint)
  (ticket-price uint))
  (let
    ((event-id (var-get next-event-id)))
    (asserts! (is-authorized-organizer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> max-capacity u0) ERR_INVALID_CAPACITY)
    (asserts! (> start-block stacks-block-height) ERR_EVENT_ENDED)
    (asserts! (> end-block start-block) ERR_EVENT_ENDED)

    (map-set events
      { event-id: event-id }
      {
        organizer: tx-sender,
        title: title,
        description: description,
        start-block: start-block,
        end-block: end-block,
        max-capacity: max-capacity,
        current-attendees: u0,
        ticket-price: ticket-price,
        is-active: true,
        created-at: stacks-block-height
      })

    (var-set next-event-id (+ event-id u1))
    (ok event-id)))

(define-public (update-event
  (event-id uint)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (max-capacity uint)
  (ticket-price uint))
  (match (map-get? events { event-id: event-id })
    event-data
    (begin
      (asserts! (is-event-organizer event-id tx-sender) ERR_NOT_AUTHORIZED)
      (asserts! (>= max-capacity (get current-attendees event-data)) ERR_INVALID_CAPACITY)

      (map-set events
        { event-id: event-id }
        (merge event-data {
          title: title,
          description: description,
          max-capacity: max-capacity,
          ticket-price: ticket-price
        }))
      (ok true))
    ERR_EVENT_NOT_FOUND))

(define-public (cancel-event (event-id uint))
  (match (map-get? events { event-id: event-id })
    event-data
    (begin
      (asserts! (is-event-organizer event-id tx-sender) ERR_NOT_AUTHORIZED)

      (map-set events
        { event-id: event-id }
        (merge event-data { is-active: false }))
      (ok true))
    ERR_EVENT_NOT_FOUND))

;; ==================================================
;; RSVP Functions
;; ==================================================

(define-public (rsvp-to-event (event-id uint))
  (match (map-get? events { event-id: event-id })
    event-data
    (let
      ((ticket-price (get ticket-price event-data))
       (current-attendees (get current-attendees event-data))
       (max-capacity (get max-capacity event-data)))

      (asserts! (get is-active event-data) ERR_EVENT_ENDED)
      (asserts! (> (get start-block event-data) stacks-block-height) ERR_EVENT_ENDED)
      (asserts! (is-none (map-get? rsvps { event-id: event-id, attendee: tx-sender })) ERR_ALREADY_REGISTERED)
      (asserts! (< current-attendees max-capacity) ERR_EVENT_FULL)

      ;; Handle payment if required
      (if (> ticket-price u0)
        (begin
          (try! (stx-transfer? ticket-price tx-sender (get organizer event-data)))
          (map-set rsvps
            { event-id: event-id, attendee: tx-sender }
            {
              registered-at: stacks-block-height,
              payment-amount: ticket-price,
              status: "confirmed"
            }))
        (map-set rsvps
          { event-id: event-id, attendee: tx-sender }
          {
            registered-at: stacks-block-height,
            payment-amount: u0,
            status: "confirmed"
          }))

      ;; Update attendee count
      (map-set events
        { event-id: event-id }
        (merge event-data { current-attendees: (+ current-attendees u1) }))

      (ok true))
    ERR_EVENT_NOT_FOUND))

(define-public (cancel-rsvp (event-id uint))
  (match (map-get? rsvps { event-id: event-id, attendee: tx-sender })
    rsvp-data
    (match (map-get? events { event-id: event-id })
      event-data
      (let
        ((payment-amount (get payment-amount rsvp-data))
         (current-attendees (get current-attendees event-data)))

        (asserts! (> (get start-block event-data) stacks-block-height) ERR_EVENT_ENDED)

        ;; Process refund if payment was made
        (if (> payment-amount u0)
          (try! (as-contract (stx-transfer? payment-amount (get organizer event-data) tx-sender)))
          true)

        ;; Update RSVP status
        (map-set rsvps
          { event-id: event-id, attendee: tx-sender }
          (merge rsvp-data { status: "cancelled" }))

        ;; Update attendee count
        (map-set events
          { event-id: event-id }
          (merge event-data { current-attendees: (- current-attendees u1) }))

        (ok true))
      ERR_EVENT_NOT_FOUND)
    ERR_NOT_REGISTERED))

;; ==================================================
;; Resource Management Functions
;; ==================================================

(define-public (add-resource
  (name (string-ascii 100))
  (quantity-available uint)
  (cost-per-unit uint))
  (let
    ((resource-id (var-get next-resource-id)))

    (map-set resources
      { resource-id: resource-id }
      {
        name: name,
        quantity-available: quantity-available,
        cost-per-unit: cost-per-unit,
        owner: tx-sender
      })

    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)))

(define-public (allocate-resource
  (event-id uint)
  (resource-id uint)
  (quantity uint))
  (match (map-get? events { event-id: event-id })
    event-data
    (match (map-get? resources { resource-id: resource-id })
      resource-data
      (let
        ((available-quantity (get quantity-available resource-data))
         (cost-per-unit (get cost-per-unit resource-data))
         (total-cost (* quantity cost-per-unit))
         (current-allocation (default-to u0
           (get quantity-allocated
             (map-get? event-resources { event-id: event-id, resource-id: resource-id })))))

        (asserts! (is-event-organizer event-id tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (<= (+ current-allocation quantity) available-quantity) ERR_INSUFFICIENT_RESOURCES)

        ;; Process payment for resource allocation
        (if (> total-cost u0)
          (try! (stx-transfer? total-cost tx-sender (get owner resource-data)))
          true)

        ;; Update resource allocation
        (map-set event-resources
          { event-id: event-id, resource-id: resource-id }
          {
            quantity-allocated: (+ current-allocation quantity),
            total-cost: (+ (default-to u0
              (get total-cost
                (map-get? event-resources { event-id: event-id, resource-id: resource-id })))
              total-cost),
            allocated-at: stacks-block-height
          })

        (ok true))
      ERR_RESOURCE_NOT_FOUND)
    ERR_EVENT_NOT_FOUND))

;; ==================================================
;; Administrative Functions
;; ==================================================

(define-public (authorize-organizer (organizer principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_NOT_AUTHORIZED)
    (map-set authorized-organizers
      { organizer: organizer }
      { is-authorized: true })
    (ok true)))

(define-public (revoke-organizer (organizer principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_NOT_AUTHORIZED)
    (map-delete authorized-organizers { organizer: organizer })
    (ok true)))

;; ==================================================
;; Read-Only Functions
;; ==================================================

(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id }))

(define-read-only (get-rsvp (event-id uint) (attendee principal))
  (map-get? rsvps { event-id: event-id, attendee: attendee }))

(define-read-only (get-resource (resource-id uint))
  (map-get? resources { resource-id: resource-id }))

(define-read-only (get-event-resource-allocation (event-id uint) (resource-id uint))
  (map-get? event-resources { event-id: event-id, resource-id: resource-id }))

(define-read-only (is-user-registered (event-id uint) (attendee principal))
  (is-some (map-get? rsvps { event-id: event-id, attendee: attendee })))

(define-read-only (get-current-event-id)
  (- (var-get next-event-id) u1))

(define-read-only (get-current-resource-id)
  (- (var-get next-resource-id) u1))

(define-read-only (is-organizer-authorized (organizer principal))
  (is-authorized-organizer organizer))

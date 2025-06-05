(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_EVENT_NOT_FOUND (err u101))
(define-constant ERR_TICKET_NOT_FOUND (err u102))
(define-constant ERR_TICKET_ALREADY_USED (err u103))
(define-constant ERR_TICKET_NOT_OWNED (err u104))
(define-constant ERR_EVENT_SOLD_OUT (err u105))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u106))
(define-constant ERR_EVENT_ENDED (err u107))
(define-constant ERR_INVALID_PRICE (err u108))
(define-constant ERR_INVALID_CAPACITY (err u109))

(define-data-var next-event-id uint u1)
(define-data-var next-ticket-id uint u1)

(define-map events
  uint
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    venue: (string-ascii 100),
    date: uint,
    price: uint,
    capacity: uint,
    sold: uint,
    organizer: principal,
    active: bool
  }
)

(define-map tickets
  uint
  {
    event-id: uint,
    owner: principal,
    used: bool,
    purchase-date: uint,
    seat-number: uint
  }
)

(define-map user-tickets
  principal
  (list 100 uint)
)

(define-map event-tickets
  uint
  (list 1000 uint)
)

(define-public (create-event 
  (name (string-ascii 100))
  (description (string-ascii 500))
  (venue (string-ascii 100))
  (date uint)
  (price uint)
  (capacity uint))
  (let ((event-id (var-get next-event-id)))
    (asserts! (> price u0) ERR_INVALID_PRICE)
    (asserts! (> capacity u0) ERR_INVALID_CAPACITY)
    (asserts! (> date stacks-block-height) ERR_EVENT_ENDED)
    (map-set events event-id {
      name: name,
      description: description,
      venue: venue,
      date: date,
      price: price,
      capacity: capacity,
      sold: u0,
      organizer: tx-sender,
      active: true
    })
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

(define-public (buy-ticket (event-id uint))
  (let (
    (event-data (unwrap! (map-get? events event-id) ERR_EVENT_NOT_FOUND))
    (ticket-id (var-get next-ticket-id))
    (current-sold (get sold event-data))
    (user-ticket-list (default-to (list) (map-get? user-tickets tx-sender)))
    (event-ticket-list (default-to (list) (map-get? event-tickets event-id)))
  )
    (asserts! (get active event-data) ERR_EVENT_ENDED)
    (asserts! (< current-sold (get capacity event-data)) ERR_EVENT_SOLD_OUT)
    (asserts! (>= (stx-get-balance tx-sender) (get price event-data)) ERR_INSUFFICIENT_PAYMENT)
    
    (try! (stx-transfer? (get price event-data) tx-sender (get organizer event-data)))
    
    (map-set tickets ticket-id {
      event-id: event-id,
      owner: tx-sender,
      used: false,
      purchase-date: stacks-block-height,
      seat-number: (+ current-sold u1)
    })
    
    (map-set events event-id (merge event-data { sold: (+ current-sold u1) }))
    
    (map-set user-tickets tx-sender (unwrap! (as-max-len? (append user-ticket-list ticket-id) u100) ERR_NOT_AUTHORIZED))
    (map-set event-tickets event-id (unwrap! (as-max-len? (append event-ticket-list ticket-id) u1000) ERR_NOT_AUTHORIZED))
    
    (var-set next-ticket-id (+ ticket-id u1))
    (ok ticket-id)
  )
)

(define-public (transfer-ticket (ticket-id uint) (new-owner principal))
  (let ((ticket-data (unwrap! (map-get? tickets ticket-id) ERR_TICKET_NOT_FOUND)))
    (asserts! (is-eq (get owner ticket-data) tx-sender) ERR_TICKET_NOT_OWNED)
    (asserts! (not (get used ticket-data)) ERR_TICKET_ALREADY_USED)
    
    (map-set tickets ticket-id (merge ticket-data { owner: new-owner }))
    
    (let (
      (sender-tickets (default-to (list) (map-get? user-tickets tx-sender)))
      (receiver-tickets (default-to (list) (map-get? user-tickets new-owner)))
      (filtered-sender-tickets (filter is-not-ticket-id sender-tickets))
    )
      (map-set user-tickets tx-sender filtered-sender-tickets)
      (map-set user-tickets new-owner (unwrap! (as-max-len? (append receiver-tickets ticket-id) u100) ERR_NOT_AUTHORIZED))
    )
    (ok true)
  )
)

(define-public (use-ticket (ticket-id uint))
  (let ((ticket-data (unwrap! (map-get? tickets ticket-id) ERR_TICKET_NOT_FOUND)))
    (asserts! (is-eq (get owner ticket-data) tx-sender) ERR_TICKET_NOT_OWNED)
    (asserts! (not (get used ticket-data)) ERR_TICKET_ALREADY_USED)
    
    (map-set tickets ticket-id (merge ticket-data { used: true }))
    (ok true)
  )
)

(define-public (cancel-event (event-id uint))
  (let ((event-data (unwrap! (map-get? events event-id) ERR_EVENT_NOT_FOUND)))
    (asserts! (is-eq (get organizer event-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get active event-data) ERR_EVENT_ENDED)
    
    (map-set events event-id (merge event-data { active: false }))
    (ok true)
  )
)

(define-private (is-not-ticket-id (id uint))
  (not (is-eq id (var-get next-ticket-id)))
)

(define-read-only (get-event (event-id uint))
  (map-get? events event-id)
)

(define-read-only (get-ticket (ticket-id uint))
  (map-get? tickets ticket-id)
)

(define-read-only (get-user-tickets (user principal))
  (map-get? user-tickets user)
)

(define-read-only (get-event-tickets (event-id uint))
  (map-get? event-tickets event-id)
)

(define-read-only (verify-ticket (ticket-id uint))
  (match (map-get? tickets ticket-id)
    ticket-data (ok {
      valid: true,
      event-id: (get event-id ticket-data),
      owner: (get owner ticket-data),
      used: (get used ticket-data),
      seat-number: (get seat-number ticket-data)
    })
    (ok { valid: false, event-id: u0, owner: tx-sender, used: false, seat-number: u0 })
  )
)

(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

(define-read-only (get-next-ticket-id)
  (var-get next-ticket-id)
)

(define-read-only (get-available-tickets (event-id uint))
  (match (map-get? events event-id)
    event-data (ok (- (get capacity event-data) (get sold event-data)))
    ERR_EVENT_NOT_FOUND
  )
)
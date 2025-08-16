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
(define-constant ERR_LISTING_NOT_FOUND (err u110))
(define-constant ERR_LISTING_EXPIRED (err u111))
(define-constant ERR_INVALID_LISTING_PRICE (err u112))
(define-constant ERR_CANNOT_BUY_OWN_LISTING (err u113))
(define-constant ERR_LISTING_NOT_OWNED (err u114))
(define-constant ERR_BID_TOO_LOW (err u115))
(define-constant ERR_BID_NOT_FOUND (err u116))
(define-constant ERR_BID_NOT_OWNED (err u117))
(define-constant ERR_LISTING_NOT_ACTIVE (err u118))
(define-constant ERR_INSUFFICIENT_BALANCE (err u119))
(define-constant ERR_ATTENDANCE_ALREADY_RECORDED (err u120))
(define-constant ERR_EVENT_NOT_STARTED (err u121))
(define-constant ERR_INVALID_CHECK_IN_TIME (err u122))
(define-constant ERR_ANALYTICS_NOT_AVAILABLE (err u123))

(define-constant MARKETPLACE_FEE_RATE u25)

(define-data-var next-event-id uint u1)
(define-data-var next-ticket-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var next-bid-id uint u1)
(define-data-var marketplace-revenue uint u0)
(define-data-var next-attendance-id uint u1)
(define-data-var total-events-tracked uint u0)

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

(define-map marketplace-listings
  uint
  {
    ticket-id: uint,
    seller: principal,
    price: uint,
    listing-type: (string-ascii 10),
    expires-at: uint,
    active: bool,
    created-at: uint
  }
)

(define-map marketplace-bids
  uint
  {
    listing-id: uint,
    bidder: principal,
    amount: uint,
    created-at: uint,
    active: bool
  }
)

(define-map ticket-listings
  uint
  uint
)

(define-map user-listings
  principal
  (list 50 uint)
)

(define-map user-bids
  principal
  (list 50 uint)
)

(define-map listing-bids
  uint
  (list 20 uint)
)

(define-map attendance-records
  uint
  {
    ticket-id: uint,
    event-id: uint,
    attendee: principal,
    check-in-time: uint,
    seat-number: uint,
    entry-method: (string-ascii 20)
  }
)

(define-map event-analytics
  uint
  {
    event-id: uint,
    total-attendance: uint,
    attendance-rate: uint,
    peak-check-in-time: uint,
    average-check-in-time: uint,
    no-show-count: uint,
    early-arrival-count: uint,
    last-updated: uint
  }
)

(define-map ticket-attendance
  uint
  uint
)

(define-map event-attendance-list
  uint
  (list 1000 uint)
)

(define-map organizer-analytics
  principal
  {
    total-events: uint,
    total-tickets-sold: uint,
    total-attendance: uint,
    average-attendance-rate: uint,
    revenue-generated: uint,
    last-event-date: uint
  }
)

(define-map seat-analytics
  { event-id: uint, seat-number: uint }
  {
    occupied: bool,
    check-in-time: uint,
    attendee: principal
  }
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

(define-data-var target-ticket-id uint u0)

(define-private (is-not-target-ticket (id uint))
  (not (is-eq id (var-get target-ticket-id)))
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

(define-public (list-ticket-for-sale (ticket-id uint) (price uint) (listing-type (string-ascii 10)) (expires-at uint))
  (let (
    (ticket-data (unwrap! (map-get? tickets ticket-id) ERR_TICKET_NOT_FOUND))
    (listing-id (var-get next-listing-id))
    (user-listing-list (default-to (list) (map-get? user-listings tx-sender)))
  )
    (asserts! (is-eq (get owner ticket-data) tx-sender) ERR_TICKET_NOT_OWNED)
    (asserts! (not (get used ticket-data)) ERR_TICKET_ALREADY_USED)
    (asserts! (> price u0) ERR_INVALID_LISTING_PRICE)
    (asserts! (> expires-at stacks-block-height) ERR_LISTING_EXPIRED)
    (asserts! (is-none (map-get? ticket-listings ticket-id)) ERR_LISTING_NOT_FOUND)
    
    (map-set marketplace-listings listing-id {
      ticket-id: ticket-id,
      seller: tx-sender,
      price: price,
      listing-type: listing-type,
      expires-at: expires-at,
      active: true,
      created-at: stacks-block-height
    })
    
    (map-set ticket-listings ticket-id listing-id)
    (map-set user-listings tx-sender (unwrap! (as-max-len? (append user-listing-list listing-id) u50) ERR_NOT_AUTHORIZED))
    
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

(define-public (buy-listed-ticket (listing-id uint))
  (let (
    (listing-data (unwrap! (map-get? marketplace-listings listing-id) ERR_LISTING_NOT_FOUND))
    (ticket-data (unwrap! (map-get? tickets (get ticket-id listing-data)) ERR_TICKET_NOT_FOUND))
    (seller (get seller listing-data))
    (price (get price listing-data))
    (marketplace-fee (/ (* price MARKETPLACE_FEE_RATE) u1000))
    (seller-amount (- price marketplace-fee))
  )
    (asserts! (get active listing-data) ERR_LISTING_NOT_ACTIVE)
    (asserts! (< stacks-block-height (get expires-at listing-data)) ERR_LISTING_EXPIRED)
    (asserts! (not (is-eq tx-sender seller)) ERR_CANNOT_BUY_OWN_LISTING)
    (asserts! (>= (stx-get-balance tx-sender) price) ERR_INSUFFICIENT_BALANCE)
    (asserts! (is-eq "fixed" (get listing-type listing-data)) ERR_LISTING_NOT_ACTIVE)
    
    (try! (stx-transfer? seller-amount tx-sender seller))
    (try! (stx-transfer? marketplace-fee tx-sender CONTRACT_OWNER))
    
    (map-set tickets (get ticket-id listing-data) (merge ticket-data { owner: tx-sender }))
    (map-set marketplace-listings listing-id (merge listing-data { active: false }))
    (map-delete ticket-listings (get ticket-id listing-data))
    
    (try! (update-user-tickets-on-purchase seller tx-sender (get ticket-id listing-data)))
    
    (var-set marketplace-revenue (+ (var-get marketplace-revenue) marketplace-fee))
    (ok true)
  )
)

(define-public (cancel-listing (listing-id uint))
  (let ((listing-data (unwrap! (map-get? marketplace-listings listing-id) ERR_LISTING_NOT_FOUND)))
    (asserts! (is-eq (get seller listing-data) tx-sender) ERR_LISTING_NOT_OWNED)
    (asserts! (get active listing-data) ERR_LISTING_NOT_ACTIVE)
    
    (map-set marketplace-listings listing-id (merge listing-data { active: false }))
    (map-delete ticket-listings (get ticket-id listing-data))
    (ok true)
  )
)

(define-public (place-bid (listing-id uint) (amount uint))
  (let (
    (listing-data (unwrap! (map-get? marketplace-listings listing-id) ERR_LISTING_NOT_FOUND))
    (bid-id (var-get next-bid-id))
    (user-bid-list (default-to (list) (map-get? user-bids tx-sender)))
    (listing-bid-list (default-to (list) (map-get? listing-bids listing-id)))
  )
    (asserts! (get active listing-data) ERR_LISTING_NOT_ACTIVE)
    (asserts! (< stacks-block-height (get expires-at listing-data)) ERR_LISTING_EXPIRED)
    (asserts! (not (is-eq tx-sender (get seller listing-data))) ERR_CANNOT_BUY_OWN_LISTING)
    (asserts! (> amount u0) ERR_BID_TOO_LOW)
    (asserts! (>= (stx-get-balance tx-sender) amount) ERR_INSUFFICIENT_BALANCE)
    
    (map-set marketplace-bids bid-id {
      listing-id: listing-id,
      bidder: tx-sender,
      amount: amount,
      created-at: stacks-block-height,
      active: true
    })
    
    (map-set user-bids tx-sender (unwrap! (as-max-len? (append user-bid-list bid-id) u50) ERR_NOT_AUTHORIZED))
    (map-set listing-bids listing-id (unwrap! (as-max-len? (append listing-bid-list bid-id) u20) ERR_NOT_AUTHORIZED))
    
    (var-set next-bid-id (+ bid-id u1))
    (ok bid-id)
  )
)

(define-public (accept-bid (bid-id uint))
  (let (
    (bid-data (unwrap! (map-get? marketplace-bids bid-id) ERR_BID_NOT_FOUND))
    (listing-data (unwrap! (map-get? marketplace-listings (get listing-id bid-data)) ERR_LISTING_NOT_FOUND))
    (ticket-data (unwrap! (map-get? tickets (get ticket-id listing-data)) ERR_TICKET_NOT_FOUND))
    (bidder (get bidder bid-data))
    (amount (get amount bid-data))
    (marketplace-fee (/ (* amount MARKETPLACE_FEE_RATE) u1000))
    (seller-amount (- amount marketplace-fee))
  )
    (asserts! (is-eq (get seller listing-data) tx-sender) ERR_LISTING_NOT_OWNED)
    (asserts! (get active listing-data) ERR_LISTING_NOT_ACTIVE)
    (asserts! (get active bid-data) ERR_BID_NOT_FOUND)
    (asserts! (< stacks-block-height (get expires-at listing-data)) ERR_LISTING_EXPIRED)
    (asserts! (>= (stx-get-balance bidder) amount) ERR_INSUFFICIENT_BALANCE)
    
    (try! (stx-transfer? seller-amount bidder tx-sender))
    (try! (stx-transfer? marketplace-fee bidder CONTRACT_OWNER))
    
    (map-set tickets (get ticket-id listing-data) (merge ticket-data { owner: bidder }))
    (map-set marketplace-listings (get listing-id bid-data) (merge listing-data { active: false }))
    (map-set marketplace-bids bid-id (merge bid-data { active: false }))
    (map-delete ticket-listings (get ticket-id listing-data))
    
    (try! (update-user-tickets-on-purchase tx-sender bidder (get ticket-id listing-data)))
    (try! (deactivate-listing-bids (get listing-id bid-data)))
    
    (var-set marketplace-revenue (+ (var-get marketplace-revenue) marketplace-fee))
    (ok true)
  )
)

(define-public (withdraw-bid (bid-id uint))
  (let ((bid-data (unwrap! (map-get? marketplace-bids bid-id) ERR_BID_NOT_FOUND)))
    (asserts! (is-eq (get bidder bid-data) tx-sender) ERR_BID_NOT_OWNED)
    (asserts! (get active bid-data) ERR_BID_NOT_FOUND)
    
    (map-set marketplace-bids bid-id (merge bid-data { active: false }))
    (ok true)
  )
)

(define-private (update-user-tickets-on-purchase (seller principal) (buyer principal) (ticket-id uint))
  (let (
    (seller-tickets (default-to (list) (map-get? user-tickets seller)))
    (buyer-tickets (default-to (list) (map-get? user-tickets buyer)))
  )
    (var-set target-ticket-id ticket-id)
    (let ((filtered-seller-tickets (filter is-not-target-ticket seller-tickets)))
      (map-set user-tickets seller filtered-seller-tickets)
      (map-set user-tickets buyer (unwrap! (as-max-len? (append buyer-tickets ticket-id) u100) ERR_NOT_AUTHORIZED))
      (ok true)
    )
  )
)

(define-private (deactivate-listing-bids (listing-id uint))
  (let ((bid-list (default-to (list) (map-get? listing-bids listing-id))))
    (fold deactivate-bid bid-list (ok true))
  )
)

(define-private (deactivate-bid (bid-id uint) (result (response bool uint)))
  (match result
    success (match (map-get? marketplace-bids bid-id)
      bid-data (begin
        (map-set marketplace-bids bid-id (merge bid-data { active: false }))
        (ok true)
      )
      (ok true)
    )
    error (err error)
  )
)

(define-read-only (get-marketplace-listing (listing-id uint))
  (map-get? marketplace-listings listing-id)
)

(define-read-only (get-marketplace-bid (bid-id uint))
  (map-get? marketplace-bids bid-id)
)

(define-read-only (get-user-listings (user principal))
  (map-get? user-listings user)
)

(define-read-only (get-user-bids (user principal))
  (map-get? user-bids user)
)

(define-read-only (get-listing-bids (listing-id uint))
  (map-get? listing-bids listing-id)
)

(define-read-only (get-ticket-listing (ticket-id uint))
  (map-get? ticket-listings ticket-id)
)

(define-read-only (get-marketplace-revenue)
  (var-get marketplace-revenue)
)

(define-read-only (get-next-listing-id)
  (var-get next-listing-id)
)

(define-read-only (get-next-bid-id)
  (var-get next-bid-id)
)

(define-read-only (calculate-marketplace-fee (price uint))
  (ok (/ (* price MARKETPLACE_FEE_RATE) u1000))
)

(define-read-only (is-listing-active (listing-id uint))
  (match (map-get? marketplace-listings listing-id)
    listing-data (ok (and (get active listing-data) (< stacks-block-height (get expires-at listing-data))))
    ERR_LISTING_NOT_FOUND
  )
)

(define-read-only (get-highest-bid (listing-id uint))
  (let ((bid-list (default-to (list) (map-get? listing-bids listing-id))))
    (fold find-highest-bid bid-list { bid-id: u0, amount: u0 })
  )
)

(define-private (find-highest-bid (bid-id uint) (current-highest { bid-id: uint, amount: uint }))
  (match (map-get? marketplace-bids bid-id)
    bid-data (if (and (get active bid-data) (> (get amount bid-data) (get amount current-highest)))
                { bid-id: bid-id, amount: (get amount bid-data) }
                current-highest)
    current-highest
  )
)

(define-public (record-attendance (ticket-id uint) (entry-method (string-ascii 20)))
  (let (
    (ticket-data (unwrap! (map-get? tickets ticket-id) ERR_TICKET_NOT_FOUND))
    (event-data (unwrap! (map-get? events (get event-id ticket-data)) ERR_EVENT_NOT_FOUND))
    (attendance-id (var-get next-attendance-id))
    (current-attendance-list (default-to (list) (map-get? event-attendance-list (get event-id ticket-data))))
  )
    (asserts! (is-eq (get owner ticket-data) tx-sender) ERR_TICKET_NOT_OWNED)
    (asserts! (not (get used ticket-data)) ERR_TICKET_ALREADY_USED)
    (asserts! (is-none (map-get? ticket-attendance ticket-id)) ERR_ATTENDANCE_ALREADY_RECORDED)
    (asserts! (>= stacks-block-height (get date event-data)) ERR_EVENT_NOT_STARTED)
    (asserts! (get active event-data) ERR_EVENT_ENDED)
    
    (map-set attendance-records attendance-id {
      ticket-id: ticket-id,
      event-id: (get event-id ticket-data),
      attendee: tx-sender,
      check-in-time: stacks-block-height,
      seat-number: (get seat-number ticket-data),
      entry-method: entry-method
    })
    
    (map-set ticket-attendance ticket-id attendance-id)
    (map-set tickets ticket-id (merge ticket-data { used: true }))
    
    (map-set seat-analytics 
      { event-id: (get event-id ticket-data), seat-number: (get seat-number ticket-data) }
      {
        occupied: true,
        check-in-time: stacks-block-height,
        attendee: tx-sender
      }
    )
    
    (map-set event-attendance-list (get event-id ticket-data) 
      (unwrap! (as-max-len? (append current-attendance-list attendance-id) u1000) ERR_NOT_AUTHORIZED))
    
    (unwrap-panic (update-event-analytics (get event-id ticket-data)))
    (unwrap-panic (update-organizer-analytics (get organizer event-data) (get price event-data)))
    
    (var-set next-attendance-id (+ attendance-id u1))
    (ok attendance-id)
  )
)

(define-public (bulk-record-attendance (ticket-ids (list 50 uint)) (entry-method (string-ascii 20)))
  (begin
    (var-set total-events-tracked (+ (var-get total-events-tracked) u1))
    (fold process-attendance-record ticket-ids (ok u0))
  )
)

(define-private (process-attendance-record (ticket-id uint) (result (response uint uint)))
  (match result
    success (match (record-attendance ticket-id "bulk-scan")
      attendance-result (ok (+ success u1))
      error (ok success)
    )
    error (err error)
  )
)

(define-public (generate-event-report (event-id uint))
  (let (
    (event-data (unwrap! (map-get? events event-id) ERR_EVENT_NOT_FOUND))
    (analytics-data (default-to 
      { 
        event-id: event-id, total-attendance: u0, attendance-rate: u0, 
        peak-check-in-time: u0, average-check-in-time: u0, no-show-count: u0, 
        early-arrival-count: u0, last-updated: u0 
      } 
      (map-get? event-analytics event-id)))
  )
    (asserts! (is-eq (get organizer event-data) tx-sender) ERR_NOT_AUTHORIZED)
    (unwrap-panic (update-event-analytics event-id))
    (ok analytics-data)
  )
)

(define-private (update-event-analytics (event-id uint))
  (let (
    (event-data (unwrap! (map-get? events event-id) ERR_EVENT_NOT_FOUND))
    (attendance-list (default-to (list) (map-get? event-attendance-list event-id)))
    (total-sold (get sold event-data))
    (total-attended (len attendance-list))
    (attendance-rate (if (> total-sold u0) (/ (* total-attended u100) total-sold) u0))
    (no-show-count (- total-sold total-attended))
  )
    (map-set event-analytics event-id {
      event-id: event-id,
      total-attendance: total-attended,
      attendance-rate: attendance-rate,
      peak-check-in-time: (get date event-data),
      average-check-in-time: (get date event-data),
      no-show-count: no-show-count,
      early-arrival-count: u0,
      last-updated: stacks-block-height
    })
    (ok true)
  )
)

(define-private (update-organizer-analytics (organizer principal) (ticket-price uint))
  (let (
    (current-stats (default-to 
      { 
        total-events: u0, total-tickets-sold: u0, total-attendance: u0, 
        average-attendance-rate: u0, revenue-generated: u0, last-event-date: u0 
      } 
      (map-get? organizer-analytics organizer)))
    (new-total-events (+ (get total-events current-stats) u1))
    (new-total-tickets (+ (get total-tickets-sold current-stats) u1))
    (new-total-attendance (+ (get total-attendance current-stats) u1))
    (new-revenue (+ (get revenue-generated current-stats) ticket-price))
    (new-attendance-rate (if (> new-total-tickets u0) (/ (* new-total-attendance u100) new-total-tickets) u0))
  )
    (map-set organizer-analytics organizer {
      total-events: new-total-events,
      total-tickets-sold: new-total-tickets,
      total-attendance: new-total-attendance,
      average-attendance-rate: new-attendance-rate,
      revenue-generated: new-revenue,
      last-event-date: stacks-block-height
    })
    (ok true)
  )
)

(define-public (get-attendance-insights (event-id uint))
  (let (
    (event-data (unwrap! (map-get? events event-id) ERR_EVENT_NOT_FOUND))
    (analytics-data (unwrap! (map-get? event-analytics event-id) ERR_ANALYTICS_NOT_AVAILABLE))
  )
    (asserts! (is-eq (get organizer event-data) tx-sender) ERR_NOT_AUTHORIZED)
    (ok {
      event-name: (get name event-data),
      capacity: (get capacity event-data),
      tickets-sold: (get sold event-data),
      actual-attendance: (get total-attendance analytics-data),
      attendance-rate: (get attendance-rate analytics-data),
      no-shows: (get no-show-count analytics-data),
      revenue-per-attendee: (if (> (get total-attendance analytics-data) u0) 
                              (/ (* (get sold event-data) (get price event-data)) (get total-attendance analytics-data)) 
                              u0)
    })
  )
)

(define-public (analyze-seat-utilization (event-id uint))
  (let ((event-data (unwrap! (map-get? events event-id) ERR_EVENT_NOT_FOUND)))
    (asserts! (is-eq (get organizer event-data) tx-sender) ERR_NOT_AUTHORIZED)
    (ok (calculate-seat-metrics event-id (get capacity event-data)))
  )
)

(define-private (calculate-seat-metrics (event-id uint) (capacity uint))
  (let (
    (total-attendance (default-to u0 (get total-attendance (map-get? event-analytics event-id))))
    (utilization-rate (if (> capacity u0) (/ (* total-attendance u100) capacity) u0))
  )
    {
      total-seats: capacity,
      occupied-seats: total-attendance,
      utilization-rate: utilization-rate,
      empty-seats: (- capacity total-attendance)
    }
  )
)

(define-read-only (get-attendance-record (attendance-id uint))
  (map-get? attendance-records attendance-id)
)

(define-read-only (get-event-analytics (event-id uint))
  (map-get? event-analytics event-id)
)

(define-read-only (get-organizer-analytics (organizer principal))
  (map-get? organizer-analytics organizer)
)

(define-read-only (get-seat-analytics (event-id uint) (seat-number uint))
  (map-get? seat-analytics { event-id: event-id, seat-number: seat-number })
)

(define-read-only (get-ticket-attendance-status (ticket-id uint))
  (map-get? ticket-attendance ticket-id)
)

(define-read-only (get-event-attendance-list (event-id uint))
  (map-get? event-attendance-list event-id)
)

(define-read-only (get-next-attendance-id)
  (var-get next-attendance-id)
)

(define-read-only (calculate-event-revenue (event-id uint))
  (match (map-get? events event-id)
    event-data (ok (* (get sold event-data) (get price event-data)))
    ERR_EVENT_NOT_FOUND
  )
)

(define-read-only (get-attendance-summary (event-id uint))
  (match (map-get? events event-id)
    event-data (match (map-get? event-analytics event-id)
      analytics-data (ok {
        tickets-sold: (get sold event-data),
        actual-attendance: (get total-attendance analytics-data),
        attendance-percentage: (get attendance-rate analytics-data),
        no-shows: (get no-show-count analytics-data),
        revenue-collected: (* (get sold event-data) (get price event-data)),
        venue-capacity: (get capacity event-data)
      })
      ERR_ANALYTICS_NOT_AVAILABLE
    )
    ERR_EVENT_NOT_FOUND
  )
)

(define-read-only (get-organizer-performance (organizer principal))
  (match (map-get? organizer-analytics organizer)
    analytics-data (ok {
      events-organized: (get total-events analytics-data),
      total-revenue: (get revenue-generated analytics-data),
      average-attendance-rate: (get average-attendance-rate analytics-data),
      total-tickets-sold: (get total-tickets-sold analytics-data),
      total-attendees: (get total-attendance analytics-data)
    })
    ERR_ANALYTICS_NOT_AVAILABLE
  )
)

(define-read-only (is-seat-occupied (event-id uint) (seat-number uint))
  (match (map-get? seat-analytics { event-id: event-id, seat-number: seat-number })
    seat-data (ok (get occupied seat-data))
    (ok false)
  )
)

(define-read-only (get-platform-analytics)
  (ok {
    total-events-tracked: (var-get total-events-tracked),
    total-attendance-records: (var-get next-attendance-id),
    marketplace-revenue: (var-get marketplace-revenue)
  })
)




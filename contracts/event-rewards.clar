;; Event Rewards & Loyalty System Contract
;; Incentivizes repeat attendance through loyalty points and tier-based benefits

;; Error constants
(define-constant err-not-authorized (err u300))
(define-constant err-not-found (err u301))
(define-constant err-insufficient-points (err u302))
(define-constant err-invalid-amount (err u303))
(define-constant err-already-redeemed (err u304))
(define-constant err-tier-not-found (err u305))
(define-constant err-invalid-discount (err u306))

;; Constants
(define-constant contract-owner tx-sender)
(define-constant base-points-per-attendance u100)
(define-constant max-discount-percentage u50)

;; Data variables
(define-data-var next-reward-id uint u1)
(define-data-var total-points-issued uint u0)

;; User loyalty data
(define-map user-loyalty
  { user: principal }
  {
    total-points: uint,
    points-spent: uint,
    current-tier: uint,
    events-attended: uint,
    total-spent: uint,
    last-activity: uint
  }
)

;; Loyalty tier definitions
(define-map loyalty-tiers
  { tier: uint }
  {
    name: (string-ascii 20),
    min-points: uint,
    max-discount: uint,
    points-multiplier: uint,
    special-benefits: (string-ascii 100)
  }
)

;; Point redemption records
(define-map point-redemptions
  { redemption-id: uint }
  {
    user: principal,
    points-used: uint,
    discount-amount: uint,
    event-id: uint,
    redeemed-at: uint
  }
)

;; Event point bonuses (organizers can set bonus points for special events)
(define-map event-point-bonuses
  { event-id: uint }
  {
    bonus-points: uint,
    bonus-reason: (string-ascii 50),
    set-by: principal
  }
)

;; User redemption history tracking
(define-map user-redemptions
  { user: principal }
  (list 50 uint)
)

;; Read-only functions
(define-read-only (get-user-loyalty (user principal))
  (default-to
    {
      total-points: u0,
      points-spent: u0,
      current-tier: u0,
      events-attended: u0,
      total-spent: u0,
      last-activity: u0
    }
    (map-get? user-loyalty { user: user })
  )
)

(define-read-only (get-loyalty-tier (tier uint))
  (map-get? loyalty-tiers { tier: tier })
)

(define-read-only (get-user-available-points (user principal))
  (let
    (
      (loyalty-data (get-user-loyalty user))
      (total-points (get total-points loyalty-data))
      (points-spent (get points-spent loyalty-data))
    )
    (ok (- total-points points-spent))
  )
)

(define-read-only (calculate-discount-amount (points uint) (ticket-price uint))
  (let
    (
      (discount-percentage (min (/ points u10) max-discount-percentage))
      (discount-amount (/ (* ticket-price discount-percentage) u100))
    )
    (ok discount-amount)
  )
)

(define-read-only (get-event-bonus (event-id uint))
  (map-get? event-point-bonuses { event-id: event-id })
)

(define-read-only (get-redemption-history (user principal))
  (default-to (list) (map-get? user-redemptions { user: user }))
)

;; Initialize loyalty tier system
(define-public (initialize-loyalty-tiers)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    ;; Bronze tier (0-499 points)
    (map-set loyalty-tiers { tier: u1 } { 
      name: "Bronze", 
      min-points: u0, 
      max-discount: u10, 
      points-multiplier: u100, 
      special-benefits: "Early access to select events" 
    })
    ;; Silver tier (500-1499 points)
    (map-set loyalty-tiers { tier: u2 } { 
      name: "Silver", 
      min-points: u500, 
      max-discount: u20, 
      points-multiplier: u150, 
      special-benefits: "Priority customer support" 
    })
    ;; Gold tier (1500-2999 points)
    (map-set loyalty-tiers { tier: u3 } { 
      name: "Gold", 
      min-points: u1500, 
      max-discount: u35, 
      points-multiplier: u200, 
      special-benefits: "VIP entrance and special offers" 
    })
    ;; Platinum tier (3000+ points)
    (map-set loyalty-tiers { tier: u4 } { 
      name: "Platinum", 
      min-points: u3000, 
      max-discount: u50, 
      points-multiplier: u300, 
      special-benefits: "Exclusive events and concierge service" 
    })
    (ok true)
  )
)

;; Award points for event attendance
(define-public (award-attendance-points (user principal) (event-id uint) (ticket-price uint))
  (let
    (
      (loyalty-data (get-user-loyalty user))
      (current-tier (calculate-user-tier (get total-points loyalty-data)))
      (tier-data (get-loyalty-tier current-tier))
      (base-points base-points-per-attendance)
      (multiplier (match tier-data tier (get points-multiplier tier) u100))
      (event-bonus (default-to u0 (get bonus-points (map-get? event-point-bonuses { event-id: event-id }))))
      (points-earned (+ (/ (* base-points multiplier) u100) event-bonus))
      (new-total-points (+ (get total-points loyalty-data) points-earned))
      (new-events-attended (+ (get events-attended loyalty-data) u1))
      (new-total-spent (+ (get total-spent loyalty-data) ticket-price))
      (new-tier (calculate-user-tier new-total-points))
    )
    (map-set user-loyalty
      { user: user }
      {
        total-points: new-total-points,
        points-spent: (get points-spent loyalty-data),
        current-tier: new-tier,
        events-attended: new-events-attended,
        total-spent: new-total-spent,
        last-activity: stacks-block-height
      }
    )
    (var-set total-points-issued (+ (var-get total-points-issued) points-earned))
    (ok points-earned)
  )
)

;; Redeem points for ticket discount
(define-public (redeem-points-for-discount (points-to-redeem uint) (event-id uint) (ticket-price uint))
  (let
    (
      (loyalty-data (get-user-loyalty tx-sender))
      (available-points (- (get total-points loyalty-data) (get points-spent loyalty-data)))
      (discount-amount (unwrap! (calculate-discount-amount points-to-redeem ticket-price) err-invalid-amount))
      (redemption-id (var-get next-reward-id))
      (user-redemption-list (get-redemption-history tx-sender))
    )
    (asserts! (>= available-points points-to-redeem) err-insufficient-points)
    (asserts! (> points-to-redeem u0) err-invalid-amount)
    
    ;; Update user loyalty record
    (map-set user-loyalty
      { user: tx-sender }
      (merge loyalty-data {
        points-spent: (+ (get points-spent loyalty-data) points-to-redeem),
        last-activity: stacks-block-height
      })
    )
    
    ;; Record redemption
    (map-set point-redemptions
      { redemption-id: redemption-id }
      {
        user: tx-sender,
        points-used: points-to-redeem,
        discount-amount: discount-amount,
        event-id: event-id,
        redeemed-at: stacks-block-height
      }
    )
    
    ;; Update user redemption history
    (map-set user-redemptions
      { user: tx-sender }
      (unwrap! (as-max-len? (append user-redemption-list redemption-id) u50) err-not-authorized)
    )
    
    (var-set next-reward-id (+ redemption-id u1))
    (ok discount-amount)
  )
)

;; Set bonus points for special events (organizer only)
(define-public (set-event-bonus (event-id uint) (bonus-points uint) (reason (string-ascii 50)))
  (begin
    ;; Note: In a full implementation, we'd validate the organizer through main contract
    ;; For now, any user can set bonuses for simplicity
    (asserts! (> bonus-points u0) err-invalid-amount)
    (map-set event-point-bonuses
      { event-id: event-id }
      {
        bonus-points: bonus-points,
        bonus-reason: reason,
        set-by: tx-sender
      }
    )
    (ok true)
  )
)

;; Transfer points between users (gift functionality)
(define-public (transfer-points (recipient principal) (points uint))
  (let
    (
      (sender-loyalty (get-user-loyalty tx-sender))
      (recipient-loyalty (get-user-loyalty recipient))
      (available-points (- (get total-points sender-loyalty) (get points-spent sender-loyalty)))
    )
    (asserts! (>= available-points points) err-insufficient-points)
    (asserts! (> points u0) err-invalid-amount)
    (asserts! (not (is-eq tx-sender recipient)) err-not-authorized)
    
    ;; Deduct points from sender
    (map-set user-loyalty
      { user: tx-sender }
      (merge sender-loyalty {
        points-spent: (+ (get points-spent sender-loyalty) points),
        last-activity: stacks-block-height
      })
    )
    
    ;; Add points to recipient
    (map-set user-loyalty
      { user: recipient }
      (merge recipient-loyalty {
        total-points: (+ (get total-points recipient-loyalty) points),
        last-activity: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Calculate user tier based on total points
(define-private (calculate-user-tier (total-points uint))
  (if (>= total-points u3000) u4
    (if (>= total-points u1500) u3
      (if (>= total-points u500) u2 u1)
    )
  )
)

;; Helper function for minimum calculation
(define-private (min (a uint) (b uint))
  (if (< a b) a b)
)

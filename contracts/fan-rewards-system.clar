;; Fan Engagement Rewards System
;; A loyalty program for sports teams and entertainment venues
;; Handles ticket purchasing, merchandise discounts, and exclusive access rewards

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_POINTS (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_MEMBER_NOT_FOUND (err u103))
(define-constant ERR_REWARD_NOT_FOUND (err u104))
(define-constant ERR_INSUFFICIENT_BALANCE (err u105))

;; Reward tier thresholds
(define-constant BRONZE_THRESHOLD u100)
(define-constant SILVER_THRESHOLD u500)
(define-constant GOLD_THRESHOLD u1000)
(define-constant PLATINUM_THRESHOLD u2500)

;; Data maps and variables
(define-map fan-profiles principal {
    points: uint,
    tier: (string-ascii 20),
    total-spent: uint,
    tickets-purchased: uint,
    last-activity: uint
})

(define-map reward-catalog uint {
    name: (string-ascii 50),
    description: (string-ascii 200),
    points-cost: uint,
    category: (string-ascii 20),
    active: bool,
    exclusive-tier: (optional (string-ascii 20))
})

(define-map ticket-purchases uint {
    fan: principal,
    event-name: (string-ascii 100),
    ticket-price: uint,
    points-earned: uint,
    purchase-date: uint
})

(define-data-var next-reward-id uint u1)
(define-data-var next-ticket-id uint u1)
(define-data-var total-rewards-redeemed uint u0)

;; Private functions
(define-private (calculate-tier (points uint))
    (if (>= points PLATINUM_THRESHOLD)
        "platinum"
        (if (>= points GOLD_THRESHOLD)
            "gold"
            (if (>= points SILVER_THRESHOLD)
                "silver"
                (if (>= points BRONZE_THRESHOLD)
                    "bronze"
                    "fan")))))

(define-private (calculate-points-earned (amount uint) (tier (string-ascii 20)))
    (let ((base-points (/ amount u10)))
        (if (is-eq tier "platinum")
            (* base-points u3)
            (if (is-eq tier "gold")
                (* base-points u2)
                (if (is-eq tier "silver")
                    (+ base-points (/ base-points u2))
                    base-points)))))

(define-private (get-discount-rate (tier (string-ascii 20)))
    (if (is-eq tier "platinum")
        u25 ;; 25% discount
        (if (is-eq tier "gold")
            u20 ;; 20% discount
            (if (is-eq tier "silver")
                u15 ;; 15% discount
                (if (is-eq tier "bronze")
                    u10 ;; 10% discount
                    u0)))))

;; Public functions
(define-public (register-fan)
    (let ((existing-profile (map-get? fan-profiles tx-sender)))
        (if (is-none existing-profile)
            (begin
                (map-set fan-profiles tx-sender {
                    points: u0,
                    tier: "fan",
                    total-spent: u0,
                    tickets-purchased: u0,
                    last-activity: stacks-block-height
                })
                (ok "Fan registered successfully"))
            (ok "Fan already registered"))))

(define-public (purchase-ticket (event-name (string-ascii 100)) (ticket-price uint))
    (let ((fan-profile (unwrap! (map-get? fan-profiles tx-sender) ERR_MEMBER_NOT_FOUND))
          (current-tier (get tier fan-profile))
          (points-earned (calculate-points-earned ticket-price current-tier))
          (new-points (+ (get points fan-profile) points-earned))
          (new-total-spent (+ (get total-spent fan-profile) ticket-price))
          (new-tier (calculate-tier new-points))
          (ticket-id (var-get next-ticket-id)))
        (if (> ticket-price u0)
            (begin
                ;; Update fan profile
                (map-set fan-profiles tx-sender {
                    points: new-points,
                    tier: new-tier,
                    total-spent: new-total-spent,
                    tickets-purchased: (+ (get tickets-purchased fan-profile) u1),
                    last-activity: stacks-block-height
                })
                ;; Record ticket purchase
                (map-set ticket-purchases ticket-id {
                    fan: tx-sender,
                    event-name: event-name,
                    ticket-price: ticket-price,
                    points-earned: points-earned,
                    purchase-date: stacks-block-height
                })
                (var-set next-ticket-id (+ ticket-id u1))
                (ok {ticket-id: ticket-id, points-earned: points-earned, new-tier: new-tier}))
            ERR_INVALID_AMOUNT)))

(define-public (add-reward (name (string-ascii 50)) 
                          (description (string-ascii 200))
                          (points-cost uint)
                          (category (string-ascii 20))
                          (exclusive-tier (optional (string-ascii 20))))
    (if (is-eq tx-sender CONTRACT_OWNER)
        (let ((reward-id (var-get next-reward-id)))
            (map-set reward-catalog reward-id {
                name: name,
                description: description,
                points-cost: points-cost,
                category: category,
                active: true,
                exclusive-tier: exclusive-tier
            })
            (var-set next-reward-id (+ reward-id u1))
            (ok reward-id))
        ERR_NOT_AUTHORIZED))

(define-public (redeem-reward (reward-id uint))
    (let ((fan-profile (unwrap! (map-get? fan-profiles tx-sender) ERR_MEMBER_NOT_FOUND))
          (reward (unwrap! (map-get? reward-catalog reward-id) ERR_REWARD_NOT_FOUND))
          (fan-points (get points fan-profile))
          (reward-cost (get points-cost reward))
          (fan-tier (get tier fan-profile))
          (exclusive-tier (get exclusive-tier reward)))
        (if (and (get active reward)
                 (>= fan-points reward-cost)
                 (or (is-none exclusive-tier)
                     (is-eq (some fan-tier) exclusive-tier)))
            (begin
                (map-set fan-profiles tx-sender
                    (merge fan-profile {
                        points: (- fan-points reward-cost),
                        last-activity: stacks-block-height
                    }))
                (var-set total-rewards-redeemed (+ (var-get total-rewards-redeemed) u1))
                (ok "Reward redeemed successfully"))
            (if (< fan-points reward-cost)
                ERR_INSUFFICIENT_POINTS
                ERR_NOT_AUTHORIZED))))

(define-public (calculate-merchandise-discount (original-price uint))
    (let ((fan-profile (unwrap! (map-get? fan-profiles tx-sender) ERR_MEMBER_NOT_FOUND))
          (tier (get tier fan-profile))
          (discount-rate (get-discount-rate tier))
          (discount-amount (/ (* original-price discount-rate) u100))
          (final-price (- original-price discount-amount)))
        (ok {original-price: original-price, 
             discount-rate: discount-rate,
             discount-amount: discount-amount,
             final-price: final-price})))

;; Read-only functions
(define-read-only (get-fan-profile (fan principal))
    (map-get? fan-profiles fan))

(define-read-only (get-reward (reward-id uint))
    (map-get? reward-catalog reward-id))

(define-read-only (get-ticket-purchase (ticket-id uint))
    (map-get? ticket-purchases ticket-id))

(define-read-only (get-total-rewards-redeemed)
    (var-get total-rewards-redeemed))

(define-read-only (check-exclusive-access (fan principal) (required-tier (string-ascii 20)))
    (match (map-get? fan-profiles fan)
        fan-profile
            (let ((fan-tier (get tier fan-profile)))
                (or (is-eq fan-tier required-tier)
                    (and (is-eq required-tier "bronze") 
                         (or (is-eq fan-tier "silver") (is-eq fan-tier "gold") (is-eq fan-tier "platinum")))
                    (and (is-eq required-tier "silver")
                         (or (is-eq fan-tier "gold") (is-eq fan-tier "platinum")))
                    (and (is-eq required-tier "gold")
                         (is-eq fan-tier "platinum"))))
        false))

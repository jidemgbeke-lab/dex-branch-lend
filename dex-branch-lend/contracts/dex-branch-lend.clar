;; DexBranchLend - Prediction Market with Dynamic Lending
;; A simplified implementation combining prediction markets with lending pools

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-market-closed (err u103))
(define-constant err-market-not-resolved (err u104))
(define-constant err-already-predicted (err u105))
(define-constant err-invalid-amount (err u106))

;; Data Variables
(define-data-var market-counter uint u0)
(define-data-var total-protocol-fees uint u0)

;; Data Maps
(define-map markets
    uint
    {
        creator: principal,
        description: (string-ascii 256),
        total-pool: uint,
        yes-pool: uint,
        no-pool: uint,
        resolution-block: uint,
        is-resolved: bool,
        outcome: (optional bool),
        is-active: bool
    }
)

(define-map predictions
    { market-id: uint, user: principal }
    {
        amount: uint,
        prediction: bool,
        claimed: bool
    }
)

(define-map lending-pools
    uint
    {
        total-deposited: uint,
        total-borrowed: uint,
        interest-rate: uint,
        last-update-block: uint
    }
)

(define-map user-deposits
    { pool-id: uint, user: principal }
    {
        amount: uint,
        deposit-block: uint
    }
)

;; Read-only functions
(define-read-only (get-market (market-id uint))
    (map-get? markets market-id)
)

(define-read-only (get-prediction (market-id uint) (user principal))
    (map-get? predictions { market-id: market-id, user: user })
)

(define-read-only (get-lending-pool (pool-id uint))
    (map-get? lending-pools pool-id)
)

(define-read-only (get-user-deposit (pool-id uint) (user principal))
    (map-get? user-deposits { pool-id: pool-id, user: user })
)

(define-read-only (get-market-counter)
    (ok (var-get market-counter))
)

(define-read-only (calculate-potential-return (market-id uint) (amount uint) (prediction bool))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (yes-pool (get yes-pool market))
            (no-pool (get no-pool market))
            (total-pool (get total-pool market))
        )
        (if prediction
            (ok (/ (* amount total-pool) (+ yes-pool amount)))
            (ok (/ (* amount total-pool) (+ no-pool amount)))
        )
    )
)

;; Public functions

;; Create a new prediction market
(define-public (create-market (description (string-ascii 256)) (resolution-block uint))
    (let
        (
            (market-id (+ (var-get market-counter) u1))
        )
        (asserts! (> resolution-block block-height) (err u107))
        (map-set markets market-id
            {
                creator: tx-sender,
                description: description,
                total-pool: u0,
                yes-pool: u0,
                no-pool: u0,
                resolution-block: resolution-block,
                is-resolved: false,
                outcome: none,
                is-active: true
            }
        )
        (map-set lending-pools market-id
            {
                total-deposited: u0,
                total-borrowed: u0,
                interest-rate: u500, ;; 5% base rate
                last-update-block: block-height
            }
        )
        (var-set market-counter market-id)
        (ok market-id)
    )
)

;; Place a prediction and stake tokens
(define-public (place-prediction (market-id uint) (amount uint) (prediction bool))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (existing-prediction (map-get? predictions { market-id: market-id, user: tx-sender }))
        )
        (asserts! (get is-active market) err-market-closed)
        (asserts! (< block-height (get resolution-block market)) err-market-closed)
        (asserts! (is-none existing-prediction) err-already-predicted)
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Update market pools
        (map-set markets market-id
            (merge market {
                total-pool: (+ (get total-pool market) amount),
                yes-pool: (if prediction 
                    (+ (get yes-pool market) amount) 
                    (get yes-pool market)),
                no-pool: (if (not prediction) 
                    (+ (get no-pool market) amount) 
                    (get no-pool market))
            })
        )
        
        ;; Record user prediction
        (map-set predictions { market-id: market-id, user: tx-sender }
            {
                amount: amount,
                prediction: prediction,
                claimed: false
            }
        )
        
        (ok true)
    )
)

;; Resolve a market (only creator or owner)
(define-public (resolve-market (market-id uint) (outcome bool))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
        )
        (asserts! (or (is-eq tx-sender (get creator market)) 
                     (is-eq tx-sender contract-owner)) err-owner-only)
        (asserts! (>= block-height (get resolution-block market)) (err u108))
        (asserts! (not (get is-resolved market)) (err u109))
        
        (map-set markets market-id
            (merge market {
                is-resolved: true,
                outcome: (some outcome),
                is-active: false
            })
        )
        (ok true)
    )
)

;; Claim winnings from resolved market
(define-public (claim-winnings (market-id uint))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (prediction-data (unwrap! (get-prediction market-id tx-sender) err-not-found))
            (outcome (unwrap! (get outcome market) err-market-not-resolved))
        )
        (asserts! (get is-resolved market) err-market-not-resolved)
        (asserts! (not (get claimed prediction-data)) (err u110))
        (asserts! (is-eq (get prediction prediction-data) outcome) (err u111))
        
        (let
            (
                (user-amount (get amount prediction-data))
                (winning-pool (if outcome (get yes-pool market) (get no-pool market)))
                (total-pool (get total-pool market))
                (winnings (/ (* user-amount total-pool) winning-pool))
            )
            ;; Mark as claimed
            (map-set predictions { market-id: market-id, user: tx-sender }
                (merge prediction-data { claimed: true })
            )
            (ok winnings)
        )
    )
)

;; Deposit to lending pool
(define-public (deposit-to-pool (pool-id uint) (amount uint))
    (let
        (
            (pool (unwrap! (get-lending-pool pool-id) err-not-found))
            (existing-deposit (default-to 
                { amount: u0, deposit-block: block-height }
                (get-user-deposit pool-id tx-sender)))
        )
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Update lending pool
        (map-set lending-pools pool-id
            (merge pool {
                total-deposited: (+ (get total-deposited pool) amount),
                last-update-block: block-height
            })
        )
        
        ;; Update user deposit
        (map-set user-deposits { pool-id: pool-id, user: tx-sender }
            {
                amount: (+ (get amount existing-deposit) amount),
                deposit-block: block-height
            }
        )
        (ok true)
    )
)

;; Withdraw from lending pool
(define-public (withdraw-from-pool (pool-id uint) (amount uint))
    (let
        (
            (pool (unwrap! (get-lending-pool pool-id) err-not-found))
            (deposit (unwrap! (get-user-deposit pool-id tx-sender) err-not-found))
        )
        (asserts! (>= (get amount deposit) amount) err-insufficient-balance)
        
        ;; Update lending pool
        (map-set lending-pools pool-id
            (merge pool {
                total-deposited: (- (get total-deposited pool) amount),
                last-update-block: block-height
            })
        )
        
        ;; Update user deposit
        (map-set user-deposits { pool-id: pool-id, user: tx-sender }
            (merge deposit {
                amount: (- (get amount deposit) amount)
            })
        )
        (ok true)
    )
)

;; Calculate yield for user deposit
(define-read-only (calculate-yield (pool-id uint) (user principal))
    (let
        (
            (pool (unwrap! (get-lending-pool pool-id) err-not-found))
            (deposit (unwrap! (get-user-deposit pool-id user) err-not-found))
            (blocks-elapsed (- block-height (get deposit-block deposit)))
            (interest-rate (get interest-rate pool))
            (principal-amount (get amount deposit))
        )
        ;; Simple interest calculation: (principal * rate * blocks) / (100 * blocks-per-year)
        ;; Assuming ~52560 blocks per year (10 min per block)
        (ok (/ (* (* principal-amount interest-rate) blocks-elapsed) u5256000))
    )
)

;; Update interest rate (owner only)
(define-public (update-interest-rate (pool-id uint) (new-rate uint))
    (let
        (
            (pool (unwrap! (get-lending-pool pool-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set lending-pools pool-id
            (merge pool { interest-rate: new-rate })
        )
        (ok true)
    )
)

;; Sports Revenue Tokens Contract
;; Tokenize sports team revenue streams into fan-owned shares
;; Distribute earnings from tickets and merchandise
;; Enable fan governance voting and track team performance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-not-authorized (err u105))
(define-constant err-proposal-expired (err u106))
(define-constant err-already-voted (err u107))
(define-constant err-invalid-percentage (err u108))

;; Token Configuration
(define-fungible-token fan-revenue-token)
(define-data-var token-name (string-ascii 32) "SportsFanToken")
(define-data-var token-symbol (string-ascii 10) "SFT")
(define-data-var token-decimals uint u6)
(define-data-var total-token-supply uint u1000000000000) ;; 1M tokens with 6 decimals

;; Revenue and Performance Data
(define-data-var total-revenue-pool uint u0)
(define-data-var current-season uint u2024)
(define-data-var team-performance-score uint u0) ;; Out of 10000
(define-data-var next-proposal-id uint u1)
(define-data-var revenue-distribution-rate uint u2500) ;; 25% of revenue to fans

;; Fan and Token Holder Data
(define-map token-holders principal {
    balance: uint,
    total-earned: uint,
    last-claim-block: uint,
    fan-level: (string-ascii 16), ;; "bronze", "silver", "gold", "platinum"
    voting-power: uint
})

;; Revenue Stream Tracking
(define-map revenue-streams (string-ascii 32) {
    stream-type: (string-ascii 16), ;; "tickets", "merchandise", "media", "sponsorship"
    total-generated: uint,
    monthly-average: uint,
    active: bool,
    distribution-percentage: uint
})

;; Team Performance Metrics
(define-map performance-metrics {
    season: uint,
    metric-type: (string-ascii 16) ;; "wins", "attendance", "revenue"
} {
    value: uint,
    target: uint,
    bonus-multiplier: uint
})

;; Governance Proposals
(define-map fan-proposals uint {
    proposer: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    proposal-type: (string-ascii 16), ;; "merchandise", "stadium", "marketing"
    votes-for: uint,
    votes-against: uint,
    expiry-block: uint,
    executed: bool
})

(define-map proposal-votes {
    proposal-id: uint,
    voter: principal
} {
    vote: bool,
    voting-power: uint
})

;; Token Management Functions
(define-public (initialize-token)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ft-mint? fan-revenue-token (var-get total-token-supply) contract-owner)
    )
)

(define-public (purchase-fan-tokens (amount uint))
    (let (
        (caller tx-sender)
        (token-price u1000000) ;; 1 STX per token
        (stx-cost (* amount token-price))
        (existing-holder (map-get? token-holders caller))
        (current-balance (if (is-some existing-holder) 
                            (get balance (unwrap-panic existing-holder)) 
                            u0))
        (new-balance (+ current-balance amount))
        (fan-level (determine-fan-level new-balance))
        (voting-power (calculate-voting-power new-balance))
    )
        (asserts! (> amount u0) err-invalid-amount)
        (try! (stx-transfer? stx-cost caller (as-contract tx-sender)))
        (try! (as-contract (ft-transfer? fan-revenue-token amount tx-sender caller)))
        
        (map-set token-holders caller {
            balance: new-balance,
            total-earned: (if (is-some existing-holder) 
                             (get total-earned (unwrap-panic existing-holder)) 
                             u0),
            last-claim-block: stacks-block-height,
            fan-level: fan-level,
            voting-power: voting-power
        })
        
        (ok amount)
    )
)

;; Revenue Distribution Functions
(define-public (add-revenue (stream-id (string-ascii 32)) (amount uint))
    (let (
        (stream-data (unwrap! (map-get? revenue-streams stream-id) err-not-found))
        (updated-total (+ (get total-generated stream-data) amount))
        (fan-share (/ (* amount (var-get revenue-distribution-rate)) u10000))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set revenue-streams stream-id (merge stream-data {
            total-generated: updated-total
        }))
        
        (var-set total-revenue-pool (+ (var-get total-revenue-pool) fan-share))
        (ok fan-share)
    )
)

(define-public (claim-revenue-share)
    (let (
        (caller tx-sender)
        (holder-data (unwrap! (map-get? token-holders caller) err-not-found))
        (holder-balance (get balance holder-data))
        (total-supply (var-get total-token-supply))
        (revenue-pool (var-get total-revenue-pool))
        (holder-share (if (> total-supply u0)
                         (/ (* revenue-pool holder-balance) total-supply)
                         u0))
        (performance-bonus (calculate-performance-bonus holder-share))
        (total-payout (+ holder-share performance-bonus))
    )
        (asserts! (> total-payout u0) err-insufficient-balance)
        (try! (as-contract (stx-transfer? total-payout tx-sender caller)))
        
        (map-set token-holders caller (merge holder-data {
            total-earned: (+ (get total-earned holder-data) total-payout),
            last-claim-block: stacks-block-height
        }))
        
        (var-set total-revenue-pool (- revenue-pool holder-share))
        (ok total-payout)
    )
)

;; Governance Functions
(define-public (create-fan-proposal (title (string-ascii 64)) (description (string-ascii 256)) (proposal-type (string-ascii 16)))
    (let (
        (caller tx-sender)
        (holder-data (unwrap! (map-get? token-holders caller) err-not-authorized))
        (proposal-id (var-get next-proposal-id))
        (min-voting-power u1000) ;; Minimum tokens required to propose
    )
        (asserts! (>= (get voting-power holder-data) min-voting-power) err-not-authorized)
        
        (map-set fan-proposals proposal-id {
            proposer: caller,
            title: title,
            description: description,
            proposal-type: proposal-type,
            votes-for: u0,
            votes-against: u0,
            expiry-block: (+ stacks-block-height u1008), ;; ~1 week
            executed: false
        })
        
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (vote bool))
    (let (
        (caller tx-sender)
        (holder-data (unwrap! (map-get? token-holders caller) err-not-authorized))
        (proposal (unwrap! (map-get? fan-proposals proposal-id) err-not-found))
        (existing-vote (map-get? proposal-votes {proposal-id: proposal-id, voter: caller}))
        (voting-power (get voting-power holder-data))
    )
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (<= stacks-block-height (get expiry-block proposal)) err-proposal-expired)
        
        (map-set proposal-votes {proposal-id: proposal-id, voter: caller} {
            vote: vote,
            voting-power: voting-power
        })
        
        (if vote
            (map-set fan-proposals proposal-id (merge proposal {
                votes-for: (+ (get votes-for proposal) voting-power)
            }))
            (map-set fan-proposals proposal-id (merge proposal {
                votes-against: (+ (get votes-against proposal) voting-power)
            }))
        )
        
        (ok true)
    )
)

;; Team Performance Tracking
(define-public (update-team-performance (metric-type (string-ascii 16)) (value uint))
    (let (
        (season (var-get current-season))
        (existing-metric (map-get? performance-metrics {season: season, metric-type: metric-type}))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set performance-metrics {season: season, metric-type: metric-type} {
            value: value,
            target: (if (is-some existing-metric) 
                       (get target (unwrap-panic existing-metric)) 
                       u0),
            bonus-multiplier: (if (is-some existing-metric) 
                                 (get bonus-multiplier (unwrap-panic existing-metric)) 
                                 u10000)
        })
        
        (ok true)
    )
)

(define-public (set-revenue-stream (stream-id (string-ascii 32)) (stream-type (string-ascii 16)) (distribution-percentage uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= distribution-percentage u10000) err-invalid-percentage)
        
        (map-set revenue-streams stream-id {
            stream-type: stream-type,
            total-generated: u0,
            monthly-average: u0,
            active: true,
            distribution-percentage: distribution-percentage
        })
        
        (ok true)
    )
)

;; Helper Functions
(define-private (determine-fan-level (balance uint))
    (if (>= balance u100000)
        "platinum"
        (if (>= balance u50000)
            "gold"
            (if (>= balance u10000)
                "silver"
                "bronze"
            )
        )
    )
)

(define-private (calculate-voting-power (balance uint))
    (let (
        (base-power (/ balance u1000)) ;; 1 vote per 1000 tokens
        (max-power u10000)
    )
        (if (> base-power max-power) max-power base-power)
    )
)

(define-private (calculate-performance-bonus (base-amount uint))
    (let (
        (performance-score (var-get team-performance-score))
        (bonus-rate (if (> performance-score u7500) u500   ;; 5% bonus for excellent performance
                       (if (> performance-score u5000) u250  ;; 2.5% bonus for good performance
                           u0)))                              ;; No bonus for poor performance
    )
        (/ (* base-amount bonus-rate) u10000)
    )
)

;; Read-only Functions
(define-read-only (get-token-info)
    {
        name: (var-get token-name),
        symbol: (var-get token-symbol),
        decimals: (var-get token-decimals),
        total-supply: (var-get total-token-supply)
    }
)

(define-read-only (get-fan-info (fan principal))
    (map-get? token-holders fan)
)

(define-read-only (get-revenue-stream (stream-id (string-ascii 32)))
    (map-get? revenue-streams stream-id)
)

(define-read-only (get-team-performance (season uint) (metric-type (string-ascii 16)))
    (map-get? performance-metrics {season: season, metric-type: metric-type})
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? fan-proposals proposal-id)
)

(define-read-only (get-revenue-stats)
    {
        total-pool: (var-get total-revenue-pool),
        distribution-rate: (var-get revenue-distribution-rate),
        performance-score: (var-get team-performance-score),
        current-season: (var-get current-season)
    }
)

(define-read-only (get-balance (user principal))
    (ok (ft-get-balance fan-revenue-token user))
)

;; title: sports-revenue-tokens
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;


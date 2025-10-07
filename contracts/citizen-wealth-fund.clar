;; Citizen Wealth Fund Contract
;; Manage national resource revenues through citizen governance
;; Enable direct citizen investment in sovereign assets
;; Automate dividend distributions and track asset performance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-not-citizen (err u105))
(define-constant err-proposal-expired (err u106))
(define-constant err-already-voted (err u107))
(define-constant err-invalid-proposal (err u108))

;; Data Variables
(define-data-var fund-total-assets uint u0)
(define-data-var total-citizens uint u0)
(define-data-var dividend-rate uint u500) ;; 5% base rate
(define-data-var proposal-threshold uint u1000) ;; Minimum votes needed
(define-data-var next-proposal-id uint u1)

;; Data Maps
(define-map citizens principal {
    registered: bool,
    investment-amount: uint,
    dividend-balance: uint,
    last-dividend-claim: uint,
    voting-power: uint
})

(define-map asset-allocations {
    asset-type: (string-ascii 64)
} {
    allocation-percentage: uint,
    current-value: uint,
    performance-score: uint
})

(define-map governance-proposals uint {
    proposer: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    proposal-type: (string-ascii 32), ;; "allocation", "dividend", "governance"
    target-value: uint,
    votes-for: uint,
    votes-against: uint,
    expiry-block: uint,
    executed: bool
})

(define-map proposal-votes {
    proposal-id: uint,
    voter: principal
} {
    vote: bool, ;; true for yes, false for no
    voting-power: uint
})

(define-map revenue-streams (string-ascii 64) {
    source-type: (string-ascii 32), ;; "oil", "minerals", "gas", "other"
    monthly-revenue: uint,
    total-generated: uint,
    active: bool
})

;; Citizen Registration Functions
(define-public (register-citizen)
    (let (
        (caller tx-sender)
        (existing-citizen (map-get? citizens caller))
    )
        (asserts! (is-none existing-citizen) err-already-exists)
        (map-set citizens caller {
            registered: true,
            investment-amount: u0,
            dividend-balance: u0,
            last-dividend-claim: stacks-block-height,
            voting-power: u1
        })
        (var-set total-citizens (+ (var-get total-citizens) u1))
        (ok true)
    )
)

;; Investment Functions
(define-public (invest-in-fund (amount uint))
    (let (
        (caller tx-sender)
        (citizen-data (unwrap! (map-get? citizens caller) err-not-citizen))
        (new-investment (+ (get investment-amount citizen-data) amount))
        (new-voting-power (/ new-investment u100)) ;; 1 vote per 100 STX invested
    )
        (asserts! (> amount u0) err-invalid-amount)
        (try! (stx-transfer? amount caller (as-contract tx-sender)))
        
        (map-set citizens caller (merge citizen-data {
            investment-amount: new-investment,
            voting-power: (if (> new-voting-power u1) new-voting-power u1)
        }))
        
        (var-set fund-total-assets (+ (var-get fund-total-assets) amount))
        (ok new-investment)
    )
)

;; Dividend Distribution Functions
(define-public (calculate-dividends (citizen principal))
    (let (
        (citizen-data (unwrap! (map-get? citizens citizen) err-not-citizen))
        (investment-amount (get investment-amount citizen-data))
        (total-assets (var-get fund-total-assets))
        (dividend-pool (* total-assets (var-get dividend-rate)))
        (citizen-share (if (> total-assets u0)
                          (/ (* dividend-pool investment-amount) (* total-assets u10000))
                          u0))
    )
        (ok citizen-share)
    )
)

(define-public (claim-dividends)
    (let (
        (caller tx-sender)
        (citizen-data (unwrap! (map-get? citizens caller) err-not-citizen))
        (dividend-amount (unwrap! (calculate-dividends caller) err-not-found))
        (updated-balance (+ (get dividend-balance citizen-data) dividend-amount))
    )
        (asserts! (> dividend-amount u0) err-insufficient-balance)
        (try! (as-contract (stx-transfer? dividend-amount tx-sender caller)))
        
        (map-set citizens caller (merge citizen-data {
            dividend-balance: u0,
            last-dividend-claim: stacks-block-height
        }))
        
        (ok dividend-amount)
    )
)

;; Governance Functions
(define-public (create-proposal (title (string-ascii 128)) (description (string-ascii 512)) (proposal-type (string-ascii 32)) (target-value uint))
    (let (
        (caller tx-sender)
        (citizen-data (unwrap! (map-get? citizens caller) err-not-citizen))
        (proposal-id (var-get next-proposal-id))
        (expiry-block (+ stacks-block-height u2016)) ;; ~2 weeks
    )
        (asserts! (>= (get voting-power citizen-data) u10) err-insufficient-balance)
        
        (map-set governance-proposals proposal-id {
            proposer: caller,
            title: title,
            description: description,
            proposal-type: proposal-type,
            target-value: target-value,
            votes-for: u0,
            votes-against: u0,
            expiry-block: expiry-block,
            executed: false
        })
        
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (vote bool))
    (let (
        (caller tx-sender)
        (citizen-data (unwrap! (map-get? citizens caller) err-not-citizen))
        (proposal (unwrap! (map-get? governance-proposals proposal-id) err-invalid-proposal))
        (existing-vote (map-get? proposal-votes {proposal-id: proposal-id, voter: caller}))
        (voting-power (get voting-power citizen-data))
    )
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (<= stacks-block-height (get expiry-block proposal)) err-proposal-expired)
        
        (map-set proposal-votes {proposal-id: proposal-id, voter: caller} {
            vote: vote,
            voting-power: voting-power
        })
        
        (if vote
            (map-set governance-proposals proposal-id (merge proposal {
                votes-for: (+ (get votes-for proposal) voting-power)
            }))
            (map-set governance-proposals proposal-id (merge proposal {
                votes-against: (+ (get votes-against proposal) voting-power)
            }))
        )
        
        (ok true)
    )
)

;; Asset Management Functions
(define-public (update-asset-allocation (asset-type (string-ascii 64)) (percentage uint) (current-value uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= percentage u10000) err-invalid-amount) ;; Max 100%
        
        (map-set asset-allocations {asset-type: asset-type} {
            allocation-percentage: percentage,
            current-value: current-value,
            performance-score: (if (> current-value u0) (/ (* current-value u10000) (var-get fund-total-assets)) u0)
        })
        
        (ok true)
    )
)

(define-public (add-revenue-stream (stream-id (string-ascii 64)) (source-type (string-ascii 32)) (monthly-revenue uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> monthly-revenue u0) err-invalid-amount)
        
        (map-set revenue-streams stream-id {
            source-type: source-type,
            monthly-revenue: monthly-revenue,
            total-generated: u0,
            active: true
        })
        
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-citizen-info (citizen principal))
    (map-get? citizens citizen)
)

(define-read-only (get-fund-stats)
    {
        total-assets: (var-get fund-total-assets),
        total-citizens: (var-get total-citizens),
        dividend-rate: (var-get dividend-rate),
        proposal-threshold: (var-get proposal-threshold)
    }
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? governance-proposals proposal-id)
)

(define-read-only (get-asset-allocation (asset-type (string-ascii 64)))
    (map-get? asset-allocations {asset-type: asset-type})
)

(define-read-only (get-revenue-stream (stream-id (string-ascii 64)))
    (map-get? revenue-streams stream-id)
)

(define-read-only (get-voting-power (citizen principal))
    (match (map-get? citizens citizen)
        citizen-data (ok (get voting-power citizen-data))
        err-not-citizen
    )
)

;; title: citizen-wealth-fund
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


;; StreamShape - Decentralized Creator Economy Platform
;; 
;; A smart contract implementing dynamic value streaming, engagement-based rewards,
;; and community-driven content verification for creators.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-invalid-params (err u106))

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var min-validator-stake uint u1000000) ;; 1 STX minimum stake
(define-data-var total-creators uint u0)
(define-data-var total-content uint u0)

;; Data Maps

;; Creator profiles with reputation score
(define-map creators
    principal
    {
        registered-at: uint,
        total-content: uint,
        total-earnings: uint,
        credit-score: uint,
        is-active: bool
    }
)

;; Content registry with engagement metrics
(define-map content
    uint ;; content-id
    {
        creator: principal,
        created-at: uint,
        content-hash: (string-ascii 64),
        engagement-score: uint,
        total-earned: uint,
        milestone-tier: uint,
        is-verified: bool
    }
)

;; Temporal Value Locks for streaming payments
(define-map value-locks
    uint ;; lock-id
    {
        content-id: uint,
        amount: uint,
        unlock-height: uint,
        beneficiary: principal,
        is-claimed: bool
    }
)

;; Validator stakes for IP verification
(define-map validators
    principal
    {
        staked-amount: uint,
        verified-count: uint,
        reputation: uint
    }
)

;; Content verification votes
(define-map verification-votes
    {content-id: uint, validator: principal}
    {vote: bool, timestamp: uint}
)

;; Engagement tracking for micro-payments
(define-map engagement-payments
    {content-id: uint, user: principal}
    {total-paid: uint, last-interaction: uint}
)

;; DAO governance proposals
(define-map proposals
    uint ;; proposal-id
    {
        proposer: principal,
        description: (string-utf8 256),
        votes-for: uint,
        votes-against: uint,
        ends-at: uint,
        executed: bool
    }
)

;; Read-only functions

(define-read-only (get-creator (creator-address principal))
    (map-get? creators creator-address)
)

(define-read-only (get-content (content-id uint))
    (map-get? content content-id)
)

(define-read-only (get-validator (validator-address principal))
    (map-get? validators validator-address)
)

(define-read-only (get-platform-fee)
    (var-get platform-fee-percentage)
)

(define-read-only (get-total-creators)
    (var-get total-creators)
)

(define-read-only (get-total-content)
    (var-get total-content)
)

(define-read-only (calculate-creator-share (amount uint))
    (let
        (
            (fee (/ (* amount (var-get platform-fee-percentage)) u100))
        )
        (- amount fee)
    )
)

;; Public functions

;; Register as a creator
(define-public (register-creator)
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? creators caller)) err-already-exists)
        (map-set creators caller
            {
                registered-at: block-height,
                total-content: u0,
                total-earnings: u0,
                credit-score: u100,
                is-active: true
            }
        )
        (var-set total-creators (+ (var-get total-creators) u1))
        (ok true)
    )
)

;; Publish new content
(define-public (publish-content (content-hash (string-ascii 64)))
    (let
        (
            (caller tx-sender)
            (creator-data (unwrap! (map-get? creators caller) err-unauthorized))
            (new-content-id (+ (var-get total-content) u1))
        )
        (asserts! (get is-active creator-data) err-unauthorized)
        (map-set content new-content-id
            {
                creator: caller,
                created-at: block-height,
                content-hash: content-hash,
                engagement-score: u0,
                total-earned: u0,
                milestone-tier: u0,
                is-verified: false
            }
        )
        (map-set creators caller
            (merge creator-data {total-content: (+ (get total-content creator-data) u1)})
        )
        (var-set total-content new-content-id)
        (ok new-content-id)
    )
)

;; Micro-payment for engagement
(define-public (pay-for-engagement (content-id uint) (amount uint))
    (let
        (
            (caller tx-sender)
            (content-data (unwrap! (map-get? content content-id) err-not-found))
            (creator (get creator content-data))
            (creator-share (calculate-creator-share amount))
            (platform-fee (- amount creator-share))
        )
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Transfer payment
        (try! (stx-transfer? creator-share caller creator))
        (try! (stx-transfer? platform-fee caller contract-owner))
        
        ;; Update engagement metrics
        (map-set content content-id
            (merge content-data 
                {
                    engagement-score: (+ (get engagement-score content-data) u1),
                    total-earned: (+ (get total-earned content-data) creator-share)
                }
            )
        )
        
        ;; Update creator earnings
        (match (map-get? creators creator)
            creator-info
            (map-set creators creator
                (merge creator-info {total-earnings: (+ (get total-earnings creator-info) creator-share)})
            )
            false
        )
        
        ;; Track user engagement
        (map-set engagement-payments {content-id: content-id, user: caller}
            {
                total-paid: (+ amount (default-to u0 (get total-paid (map-get? engagement-payments {content-id: content-id, user: caller})))),
                last-interaction: block-height
            }
        )
        
        (ok true)
    )
)

;; Stake to become a validator
(define-public (stake-as-validator (amount uint))
    (let
        (
            (caller tx-sender)
        )
        (asserts! (>= amount (var-get min-validator-stake)) err-invalid-amount)
        (try! (stx-transfer? amount caller (as-contract tx-sender)))
        
        (map-set validators caller
            {
                staked-amount: amount,
                verified-count: u0,
                reputation: u100
            }
        )
        (ok true)
    )
)

;; Verify content authenticity
(define-public (verify-content (content-id uint) (is-authentic bool))
    (let
        (
            (caller tx-sender)
            (validator-data (unwrap! (map-get? validators caller) err-unauthorized))
            (content-data (unwrap! (map-get? content content-id) err-not-found))
        )
        (map-set verification-votes {content-id: content-id, validator: caller}
            {vote: is-authentic, timestamp: block-height}
        )
        
        (map-set validators caller
            (merge validator-data {verified-count: (+ (get verified-count validator-data) u1)})
        )
        
        ;; Mark content as verified if authentic vote
        (if is-authentic
            (map-set content content-id
                (merge content-data {is-verified: true})
            )
            true
        )
        
        (ok true)
    )
)

;; Create Temporal Value Lock for future payments
(define-public (create-value-lock (content-id uint) (amount uint) (unlock-blocks uint))
    (let
        (
            (caller tx-sender)
            (content-data (unwrap! (map-get? content content-id) err-not-found))
            (creator (get creator content-data))
            (lock-id (+ content-id (* block-height u1000000)))
        )
        (try! (stx-transfer? amount caller (as-contract tx-sender)))
        
        (map-set value-locks lock-id
            {
                content-id: content-id,
                amount: amount,
                unlock-height: (+ block-height unlock-blocks),
                beneficiary: creator,
                is-claimed: false
            }
        )
        (ok lock-id)
    )
)

;; Claim unlocked value from TVL
(define-public (claim-value-lock (lock-id uint))
    (let
        (
            (caller tx-sender)
            (lock-data (unwrap! (map-get? value-locks lock-id) err-not-found))
        )
        (asserts! (is-eq caller (get beneficiary lock-data)) err-unauthorized)
        (asserts! (not (get is-claimed lock-data)) err-unauthorized)
        (asserts! (>= block-height (get unlock-height lock-data)) err-unauthorized)
        
        (try! (as-contract (stx-transfer? (get amount lock-data) tx-sender caller)))
        
        (map-set value-locks lock-id
            (merge lock-data {is-claimed: true})
        )
        (ok true)
    )
)

;; Update creator credit score based on performance
(define-public (update-credit-score (creator-address principal) (new-score uint))
    (let
        (
            (creator-data (unwrap! (map-get? creators creator-address) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-score u1000) err-invalid-params)
        
        (map-set creators creator-address
            (merge creator-data {credit-score: new-score})
        )
        (ok true)
    )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u20) err-invalid-params)
        (var-set platform-fee-percentage new-fee)
        (ok true)
    )
)

;; Initialize contract
(begin
    (var-set platform-fee-percentage u5)
    (var-set min-validator-stake u1000000)
)

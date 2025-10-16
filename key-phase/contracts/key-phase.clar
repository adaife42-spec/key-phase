;; CreatorVault Smart Contract
;; A blockchain-powered platform for creator monetization and IP protection

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-bond-locked (err u106))

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var min-bond-amount uint u1000000) ;; 1 STX minimum

;; Data Maps

;; Creator Identity Tokens
(define-map creators
    principal
    {
        identity-token-id: uint,
        reputation-score: uint,
        total-revenue: uint,
        creation-timestamp: uint,
        is-verified: bool
    }
)

;; IP Fingerprints (Proof-of-Creation)
(define-map ip-fingerprints
    uint ;; fingerprint-id
    {
        creator: principal,
        content-hash: (buff 32),
        timestamp: uint,
        license-type: (string-ascii 20),
        is-licensed: bool
    }
)

;; Patronage Bonds
(define-map patronage-bonds
    {bond-id: uint}
    {
        patron: principal,
        creator: principal,
        amount: uint,
        purchase-timestamp: uint,
        maturity-timestamp: uint,
        appreciation-rate: uint,
        is-redeemed: bool,
        voting-power: uint
    }
)

;; Creator Bond Holders (for tracking patrons per creator)
(define-map creator-patrons
    {creator: principal, patron: principal}
    {
        total-invested: uint,
        active-bonds: uint
    }
)

;; Commissioned Works
(define-map commissions
    uint ;; commission-id
    {
        client: principal,
        creator: principal,
        total-amount: uint,
        escrow-amount: uint,
        milestones-completed: uint,
        total-milestones: uint,
        is-completed: bool
    }
)

;; Revenue Distribution Tracking
(define-map revenue-shares
    {creator: principal, share-id: uint}
    {
        recipient: principal,
        percentage: uint,
        total-distributed: uint
    }
)

;; Counters
(define-data-var fingerprint-nonce uint u0)
(define-data-var bond-nonce uint u0)
(define-data-var commission-nonce uint u0)
(define-data-var identity-token-nonce uint u0)

;; Read-only functions

(define-read-only (get-creator-info (creator principal))
    (map-get? creators creator)
)

(define-read-only (get-ip-fingerprint (fingerprint-id uint))
    (map-get? ip-fingerprints fingerprint-id)
)

(define-read-only (get-patronage-bond (bond-id uint))
    (map-get? patronage-bonds {bond-id: bond-id})
)

(define-read-only (get-commission (commission-id uint))
    (map-get? commissions commission-id)
)

(define-read-only (get-patron-investment (creator principal) (patron principal))
    (map-get? creator-patrons {creator: creator, patron: patron})
)

(define-read-only (calculate-bond-value (bond-id uint))
    (let (
        (bond (unwrap! (map-get? patronage-bonds {bond-id: bond-id}) (err err-not-found)))
        (base-amount (get amount bond))
        (appreciation (get appreciation-rate bond))
        (time-held (- block-height (get purchase-timestamp bond)))
    )
        (ok (+ base-amount (/ (* base-amount appreciation time-held) u100000)))
    )
)

(define-read-only (get-platform-fee)
    (var-get platform-fee-percentage)
)

;; Public functions

;; Register as a creator and mint identity token
(define-public (register-creator)
    (let (
        (caller tx-sender)
        (token-id (+ (var-get identity-token-nonce) u1))
    )
        (asserts! (is-none (map-get? creators caller)) err-already-exists)
        (map-set creators caller {
            identity-token-id: token-id,
            reputation-score: u100,
            total-revenue: u0,
            creation-timestamp: block-height,
            is-verified: false
        })
        (var-set identity-token-nonce token-id)
        (ok token-id)
    )
)

;; Create IP fingerprint (Proof-of-Creation)
(define-public (create-ip-fingerprint (content-hash (buff 32)) (license-type (string-ascii 20)))
    (let (
        (caller tx-sender)
        (fingerprint-id (+ (var-get fingerprint-nonce) u1))
        (creator-data (unwrap! (map-get? creators caller) err-unauthorized))
    )
        (map-set ip-fingerprints fingerprint-id {
            creator: caller,
            content-hash: content-hash,
            timestamp: block-height,
            license-type: license-type,
            is-licensed: false
        })
        (var-set fingerprint-nonce fingerprint-id)
        (ok fingerprint-id)
    )
)

;; Purchase patronage bond
(define-public (purchase-patronage-bond (creator principal) (amount uint) (maturity-blocks uint))
    (let (
        (caller tx-sender)
        (bond-id (+ (var-get bond-nonce) u1))
        (creator-data (unwrap! (map-get? creators creator) err-not-found))
        (min-amount (var-get min-bond-amount))
        (reputation (get reputation-score creator-data))
        (appreciation-rate (/ (* reputation u10) u100)) ;; Rate based on reputation
    )
        (asserts! (>= amount min-amount) err-invalid-amount)
        (try! (stx-transfer? amount caller (as-contract tx-sender)))
        
        (map-set patronage-bonds {bond-id: bond-id} {
            patron: caller,
            creator: creator,
            amount: amount,
            purchase-timestamp: block-height,
            maturity-timestamp: (+ block-height maturity-blocks),
            appreciation-rate: appreciation-rate,
            is-redeemed: false,
            voting-power: (/ amount u1000000)
        })
        
        ;; Update patron tracking
        (match (map-get? creator-patrons {creator: creator, patron: caller})
            existing (map-set creator-patrons {creator: creator, patron: caller} {
                total-invested: (+ (get total-invested existing) amount),
                active-bonds: (+ (get active-bonds existing) u1)
            })
            (map-set creator-patrons {creator: creator, patron: caller} {
                total-invested: amount,
                active-bonds: u1
            })
        )
        
        (var-set bond-nonce bond-id)
        (ok bond-id)
    )
)

;; Redeem matured patronage bond
(define-public (redeem-bond (bond-id uint))
    (let (
        (caller tx-sender)
        (bond (unwrap! (map-get? patronage-bonds {bond-id: bond-id}) err-not-found))
        (bond-value (unwrap! (calculate-bond-value bond-id) err-not-found))
    )
        (asserts! (is-eq caller (get patron bond)) err-unauthorized)
        (asserts! (>= block-height (get maturity-timestamp bond)) err-bond-locked)
        (asserts! (not (get is-redeemed bond)) err-already-exists)
        
        (try! (as-contract (stx-transfer? bond-value tx-sender caller)))
        
        (map-set patronage-bonds {bond-id: bond-id}
            (merge bond {is-redeemed: true})
        )
        
        (ok bond-value)
    )
)

;; Create commissioned work with escrow
(define-public (create-commission (creator principal) (total-amount uint) (total-milestones uint))
    (let (
        (caller tx-sender)
        (commission-id (+ (var-get commission-nonce) u1))
    )
        (asserts! (> total-amount u0) err-invalid-amount)
        (asserts! (> total-milestones u0) err-invalid-amount)
        (asserts! (is-some (map-get? creators creator)) err-not-found)
        
        (try! (stx-transfer? total-amount caller (as-contract tx-sender)))
        
        (map-set commissions commission-id {
            client: caller,
            creator: creator,
            total-amount: total-amount,
            escrow-amount: total-amount,
            milestones-completed: u0,
            total-milestones: total-milestones,
            is-completed: false
        })
        
        (var-set commission-nonce commission-id)
        (ok commission-id)
    )
)

;; Release milestone payment
(define-public (release-milestone (commission-id uint))
    (let (
        (caller tx-sender)
        (commission (unwrap! (map-get? commissions commission-id) err-not-found))
        (milestone-payment (/ (get total-amount commission) (get total-milestones commission)))
        (platform-fee (/ (* milestone-payment (var-get platform-fee-percentage)) u100))
        (creator-payment (- milestone-payment platform-fee))
    )
        (asserts! (is-eq caller (get client commission)) err-unauthorized)
        (asserts! (< (get milestones-completed commission) (get total-milestones commission)) err-already-exists)
        (asserts! (not (get is-completed commission)) err-already-exists)
        
        (try! (as-contract (stx-transfer? creator-payment tx-sender (get creator commission))))
        (try! (as-contract (stx-transfer? platform-fee tx-sender contract-owner)))
        
        (let ((new-milestones (+ (get milestones-completed commission) u1)))
            (map-set commissions commission-id
                (merge commission {
                    milestones-completed: new-milestones,
                    escrow-amount: (- (get escrow-amount commission) milestone-payment),
                    is-completed: (is-eq new-milestones (get total-milestones commission))
                })
            )
        )
        
        ;; Update creator revenue
        (match (map-get? creators (get creator commission))
            creator-data (map-set creators (get creator commission)
                (merge creator-data {
                    total-revenue: (+ (get total-revenue creator-data) creator-payment)
                })
            )
            false
        )
        
        (ok milestone-payment)
    )
)

;; Distribute revenue to collaborators
(define-public (distribute-revenue (share-id uint) (amount uint))
    (let (
        (caller tx-sender)
        (share (unwrap! (map-get? revenue-shares {creator: caller, share-id: share-id}) err-not-found))
        (recipient-amount (/ (* amount (get percentage share)) u100))
    )
        (try! (stx-transfer? recipient-amount caller (get recipient share)))
        
        (map-set revenue-shares {creator: caller, share-id: share-id}
            (merge share {
                total-distributed: (+ (get total-distributed share) recipient-amount)
            })
        )
        
        (ok recipient-amount)
    )
)

;; Update creator reputation (owner only)
(define-public (update-reputation (creator principal) (new-score uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (map-get? creators creator)
            creator-data (begin
                (map-set creators creator
                    (merge creator-data {reputation-score: new-score})
                )
                (ok true)
            )
            err-not-found
        )
    )
)

;; Verify creator (owner only)
(define-public (verify-creator (creator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (map-get? creators creator)
            creator-data (begin
                (map-set creators creator
                    (merge creator-data {is-verified: true})
                )
                (ok true)
            )
            err-not-found
        )
    )
)

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u20) err-invalid-amount) ;; Max 20% fee
        (var-set platform-fee-percentage new-fee)
        (ok true)
    )
)
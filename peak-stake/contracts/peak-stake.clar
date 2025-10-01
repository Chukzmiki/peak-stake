;; PeakStake - Decentralized Media Licensing Platform
;; A stake-to-access content licensing platform with dynamic pricing

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-license-expired (err u106))
(define-constant err-insufficient-funds (err u107))

;; Minimum stake amounts (in microSTX)
(define-constant min-creator-stake u1000000) ;; 1 STX
(define-constant min-licensee-stake u500000) ;; 0.5 STX
(define-constant platform-fee-percent u5) ;; 5% platform fee

;; Data Variables
(define-data-var next-content-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var total-platform-fees uint u0)

;; Data Maps

;; Content Registry
(define-map contents
  uint
  {
    creator: principal,
    content-hash: (string-ascii 64),
    base-price: uint,
    reputation-multiplier: uint,
    total-licenses: uint,
    active: bool,
    created-at: uint
  }
)

;; Creator Stakes
(define-map creator-stakes
  principal
  {
    staked-amount: uint,
    reputation-score: uint,
    total-earnings: uint,
    violations: uint
  }
)

;; Licensee Stakes
(define-map licensee-stakes
  principal
  {
    staked-amount: uint,
    reputation-score: uint,
    total-spent: uint,
    violations: uint
  }
)

;; Licenses
(define-map licenses
  uint
  {
    content-id: uint,
    licensee: principal,
    price-paid: uint,
    usage-context: (string-ascii 50),
    audience-tier: uint,
    expires-at: uint,
    active: bool,
    issued-at: uint
  }
)

;; Read-only functions

(define-read-only (get-content (content-id uint))
  (map-get? contents content-id)
)

(define-read-only (get-creator-stake (creator principal))
  (map-get? creator-stakes creator)
)

(define-read-only (get-licensee-stake (licensee principal))
  (map-get? licensee-stakes licensee)
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses license-id)
)

(define-read-only (calculate-dynamic-price (content-id uint) (audience-tier uint))
  (let
    (
      (content (unwrap! (map-get? contents content-id) (err err-not-found)))
      (base-price (get base-price content))
      (reputation-mult (get reputation-multiplier content))
      (demand-factor (+ u100 (* (get total-licenses content) u2)))
    )
    (ok (* (* base-price audience-tier) (/ (* demand-factor reputation-mult) u10000)))
  )
)

(define-read-only (get-platform-fees)
  (var-get total-platform-fees)
)

;; Public functions

;; Register as creator with stake
(define-public (register-creator (stake-amount uint))
  (begin
    (asserts! (>= stake-amount min-creator-stake) err-insufficient-stake)
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    (ok (map-set creator-stakes tx-sender {
      staked-amount: stake-amount,
      reputation-score: u100,
      total-earnings: u0,
      violations: u0
    }))
  )
)

;; Register as licensee with stake
(define-public (register-licensee (stake-amount uint))
  (begin
    (asserts! (>= stake-amount min-licensee-stake) err-insufficient-stake)
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    (ok (map-set licensee-stakes tx-sender {
      staked-amount: stake-amount,
      reputation-score: u100,
      total-spent: u0,
      violations: u0
    }))
  )
)

;; Register content
(define-public (register-content (content-hash (string-ascii 64)) (base-price uint))
  (let
    (
      (content-id (var-get next-content-id))
      (creator-info (unwrap! (map-get? creator-stakes tx-sender) err-unauthorized))
    )
    (asserts! (> base-price u0) err-invalid-params)
    (map-set contents content-id {
      creator: tx-sender,
      content-hash: content-hash,
      base-price: base-price,
      reputation-multiplier: (get reputation-score creator-info),
      total-licenses: u0,
      active: true,
      created-at: block-height
    })
    (var-set next-content-id (+ content-id u1))
    (ok content-id)
  )
)

;; Purchase license
(define-public (purchase-license 
  (content-id uint) 
  (usage-context (string-ascii 50))
  (audience-tier uint)
  (duration-blocks uint))
  (let
    (
      (content (unwrap! (map-get? contents content-id) err-not-found))
      (licensee-info (unwrap! (map-get? licensee-stakes tx-sender) err-unauthorized))
      (dynamic-price (unwrap! (calculate-dynamic-price content-id audience-tier) err-invalid-params))
      (platform-fee (/ (* dynamic-price platform-fee-percent) u100))
      (creator-payment (- dynamic-price platform-fee))
      (license-id (var-get next-license-id))
    )
    (asserts! (get active content) err-not-found)
    (asserts! (> audience-tier u0) err-invalid-params)
    (asserts! (> duration-blocks u0) err-invalid-params)
    
    ;; Transfer payment from licensee to contract
    (try! (stx-transfer? dynamic-price tx-sender (as-contract tx-sender)))
    
    ;; Transfer creator payment
    (try! (as-contract (stx-transfer? creator-payment tx-sender (get creator content))))
    
    ;; Update platform fees
    (var-set total-platform-fees (+ (var-get total-platform-fees) platform-fee))
    
    ;; Create license
    (map-set licenses license-id {
      content-id: content-id,
      licensee: tx-sender,
      price-paid: dynamic-price,
      usage-context: usage-context,
      audience-tier: audience-tier,
      expires-at: (+ block-height duration-blocks),
      active: true,
      issued-at: block-height
    })
    
    ;; Update content stats
    (map-set contents content-id
      (merge content { total-licenses: (+ (get total-licenses content) u1) })
    )
    
    ;; Update creator earnings
    (map-set creator-stakes (get creator content)
      (merge (unwrap-panic (map-get? creator-stakes (get creator content)))
        { total-earnings: (+ (get total-earnings (unwrap-panic (map-get? creator-stakes (get creator content)))) creator-payment) }
      )
    )
    
    ;; Update licensee spending
    (map-set licensee-stakes tx-sender
      (merge licensee-info
        { total-spent: (+ (get total-spent licensee-info) dynamic-price) }
      )
    )
    
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

;; Verify active license
(define-public (verify-license (license-id uint))
  (let
    (
      (license (unwrap! (map-get? licenses license-id) err-not-found))
    )
    (asserts! (get active license) err-license-expired)
    (asserts! (< block-height (get expires-at license)) err-license-expired)
    (ok true)
  )
)

;; Update reputation (owner only, would be called by oracle)
(define-public (update-creator-reputation (creator principal) (new-score uint))
  (let
    (
      (creator-info (unwrap! (map-get? creator-stakes creator) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set creator-stakes creator
      (merge creator-info { reputation-score: new-score })
    ))
  )
)

;; Slash stake for violations (owner only, would be called by oracle)
(define-public (slash-stake (violator principal) (amount uint) (is-creator bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (if is-creator
      (let
        (
          (creator-info (unwrap! (map-get? creator-stakes violator) err-not-found))
        )
        (asserts! (>= (get staked-amount creator-info) amount) err-insufficient-funds)
        (map-set creator-stakes violator
          (merge creator-info {
            staked-amount: (- (get staked-amount creator-info) amount),
            violations: (+ (get violations creator-info) u1)
          })
        )
        (ok true)
      )
      (let
        (
          (licensee-info (unwrap! (map-get? licensee-stakes violator) err-not-found))
        )
        (asserts! (>= (get staked-amount licensee-info) amount) err-insufficient-funds)
        (map-set licensee-stakes violator
          (merge licensee-info {
            staked-amount: (- (get staked-amount licensee-info) amount),
            violations: (+ (get violations licensee-info) u1)
          })
        )
        (ok true)
      )
    )
  )
)

;; Withdraw creator stake (after satisfying minimum holding period)
(define-public (withdraw-creator-stake (amount uint))
  (let
    (
      (creator-info (unwrap! (map-get? creator-stakes tx-sender) err-not-found))
    )
    (asserts! (>= (get staked-amount creator-info) amount) err-insufficient-funds)
    (asserts! (>= (- (get staked-amount creator-info) amount) min-creator-stake) err-insufficient-stake)
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (ok (map-set creator-stakes tx-sender
      (merge creator-info { staked-amount: (- (get staked-amount creator-info) amount) })
    ))
  )
)

;; Withdraw platform fees (owner only)
(define-public (withdraw-platform-fees)
  (let
    (
      (fees (var-get total-platform-fees))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> fees u0) err-insufficient-funds)
    (try! (as-contract (stx-transfer? fees tx-sender contract-owner)))
    (var-set total-platform-fees u0)
    (ok fees)
  )
)

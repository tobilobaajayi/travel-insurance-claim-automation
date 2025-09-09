;; Claim Processing Contract
;; Handles insurance claim filing, review, and payouts

(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_CLAIM_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_CLAIM_PROCESSED (err u402))
(define-constant ERR_INSUFFICIENT_FUNDS (err u403))
(define-constant ERR_INVALID_POLICY (err u405))
(define-constant ERR_CONTRACT_PAUSED (err u406))
(define-constant ERR_POLICY_EXPIRED (err u407))

;; Claim status constants
(define-constant STATUS_SUBMITTED "submitted")
(define-constant STATUS_UNDER_REVIEW "under-review")
(define-constant STATUS_APPROVED "approved")
(define-constant STATUS_DENIED "denied")
(define-constant STATUS_PAID "paid")

(define-data-var contract-owner principal tx-sender)
(define-data-var contract-paused bool false)
(define-data-var next-claim-id uint u1)
(define-data-var total-claims uint u0)
(define-data-var total-payouts uint u0)

;; Claim data structure
(define-map claims
  uint
  {
    policy-id: uint,
    claimant: principal,
    claim-type: (string-ascii 50),
    claim-amount: uint,
    incident-date: uint,
    description: (string-ascii 500),
    evidence: (string-ascii 200),
    status: (string-ascii 20),
    submitted-at: uint,
    reviewed-at: (optional uint),
    reviewer: (optional principal),
    payout-amount: uint,
    denial-reason: (optional (string-ascii 200))
  }
)

(define-map claimant-claims principal (list 20 uint))
(define-map policy-claims uint (list 10 uint))
(define-map claim-documents uint (list 5 (string-ascii 200)))
(define-map claim-reviewers principal bool)
(define-map payout-history uint { amount: uint, date: uint, tx-hash: (string-ascii 64) })

;; Read-only functions
(define-read-only (get-claim (claim-id uint))
  (ok (map-get? claims claim-id))
)

(define-read-only (get-claimant-claims (claimant principal))
  (ok (default-to (list) (map-get? claimant-claims claimant)))
)

(define-read-only (get-policy-claims (policy-id uint))
  (ok (default-to (list) (map-get? policy-claims policy-id)))
)

(define-read-only (get-claim-documents (claim-id uint))
  (ok (default-to (list) (map-get? claim-documents claim-id)))
)

(define-read-only (get-contract-stats)
  (ok {
    total-claims: (var-get total-claims),
    total-payouts: (var-get total-payouts),
    next-claim-id: (var-get next-claim-id),
    is-paused: (var-get contract-paused)
  })
)

(define-read-only (is-reviewer (reviewer principal))
  (default-to false (map-get? claim-reviewers reviewer))
)

(define-read-only (calculate-payout (claim-amount uint) (policy-coverage uint))
  (let (
    (max-payout (if (<= claim-amount policy-coverage) claim-amount policy-coverage))
    (deductible (/ max-payout u20)) ;; 5% deductible
  )
    (ok (if (> max-payout deductible) (- max-payout deductible) u0))
  )
)

;; Private functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-contract-active)
  (not (var-get contract-paused))
)

(define-private (add-claim-to-claimant (claimant principal) (claim-id uint))
  (let (
    (current-claims (default-to (list) (map-get? claimant-claims claimant)))
  )
    (map-set claimant-claims claimant (unwrap! (as-max-len? (append current-claims claim-id) u20) ERR_INVALID_INPUT))
    (ok true)
  )
)

(define-private (add-claim-to-policy (policy-id uint) (claim-id uint))
  (let (
    (current-claims (default-to (list) (map-get? policy-claims policy-id)))
  )
    (map-set policy-claims policy-id (unwrap! (as-max-len? (append current-claims claim-id) u10) ERR_INVALID_INPUT))
    (ok true)
  )
)

;; Public functions
(define-public (submit-claim
  (policy-id uint)
  (claim-type (string-ascii 50))
  (claim-amount uint)
  (incident-date uint)
  (description (string-ascii 500))
  (evidence (string-ascii 200))
)
  (let (
    (claim-id (var-get next-claim-id))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (> claim-amount u0) ERR_INVALID_INPUT)
    (asserts! (> (len description) u10) ERR_INVALID_INPUT)
    (asserts! (<= incident-date block-height) ERR_INVALID_INPUT)
    
    ;; Create claim record
    (map-set claims claim-id {
      policy-id: policy-id,
      claimant: tx-sender,
      claim-type: claim-type,
      claim-amount: claim-amount,
      incident-date: incident-date,
      description: description,
      evidence: evidence,
      status: STATUS_SUBMITTED,
      submitted-at: block-height,
      reviewed-at: none,
      reviewer: none,
      payout-amount: u0,
      denial-reason: none
    })
    
    ;; Add supporting documents
    (map-set claim-documents claim-id (list evidence))
    
    ;; Link claim to claimant and policy
    (try! (add-claim-to-claimant tx-sender claim-id))
    (try! (add-claim-to-policy policy-id claim-id))
    
    ;; Update counters
    (var-set next-claim-id (+ claim-id u1))
    (var-set total-claims (+ (var-get total-claims) u1))
    
    (ok claim-id)
  )
)

(define-public (add-claim-document (claim-id uint) (document (string-ascii 200)))
  (let (
    (claim-data (unwrap! (map-get? claims claim-id) ERR_CLAIM_NOT_FOUND))
    (current-docs (default-to (list) (map-get? claim-documents claim-id)))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq tx-sender (get claimant claim-data)) ERR_NOT_AUTHORIZED)
    (asserts! (or (is-eq (get status claim-data) STATUS_SUBMITTED) (is-eq (get status claim-data) STATUS_UNDER_REVIEW)) ERR_CLAIM_PROCESSED)
    
    (map-set claim-documents claim-id 
      (unwrap! (as-max-len? (append current-docs document) u5) ERR_INVALID_INPUT)
    )
    (ok true)
  )
)

(define-public (start-claim-review (claim-id uint))
  (let (
    (claim-data (unwrap! (map-get? claims claim-id) ERR_CLAIM_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-reviewer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status claim-data) STATUS_SUBMITTED) ERR_CLAIM_PROCESSED)
    
    (map-set claims claim-id 
      (merge claim-data {
        status: STATUS_UNDER_REVIEW,
        reviewed-at: (some block-height),
        reviewer: (some tx-sender)
      })
    )
    (ok true)
  )
)

(define-public (approve-claim (claim-id uint) (payout-amount uint))
  (let (
    (claim-data (unwrap! (map-get? claims claim-id) ERR_CLAIM_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-reviewer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status claim-data) STATUS_UNDER_REVIEW) ERR_CLAIM_PROCESSED)
    (asserts! (> payout-amount u0) ERR_INVALID_INPUT)
    
    (map-set claims claim-id 
      (merge claim-data {
        status: STATUS_APPROVED,
        payout-amount: payout-amount
      })
    )
    (ok true)
  )
)

(define-public (deny-claim (claim-id uint) (denial-reason (string-ascii 200)))
  (let (
    (claim-data (unwrap! (map-get? claims claim-id) ERR_CLAIM_NOT_FOUND))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-reviewer tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status claim-data) STATUS_UNDER_REVIEW) ERR_CLAIM_PROCESSED)
    
    (map-set claims claim-id 
      (merge claim-data {
        status: STATUS_DENIED,
        denial-reason: (some denial-reason)
      })
    )
    (ok true)
  )
)

(define-public (process-payout (claim-id uint))
  (let (
    (claim-data (unwrap! (map-get? claims claim-id) ERR_CLAIM_NOT_FOUND))
    (payout-amount (get payout-amount claim-data))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status claim-data) STATUS_APPROVED) ERR_CLAIM_PROCESSED)
    (asserts! (> payout-amount u0) ERR_INVALID_INPUT)
    
    ;; Transfer payout to claimant
    (try! (as-contract (stx-transfer? payout-amount tx-sender (get claimant claim-data))))
    
    ;; Update claim status
    (map-set claims claim-id 
      (merge claim-data { status: STATUS_PAID })
    )
    
    ;; Record payout
    (map-set payout-history claim-id {
      amount: payout-amount,
      date: block-height,
      tx-hash: "payout-processed"
    })
    
    (var-set total-payouts (+ (var-get total-payouts) payout-amount))
    (ok payout-amount)
  )
)

;; Admin functions
(define-public (add-reviewer (reviewer principal))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (map-set claim-reviewers reviewer true)
    (ok true)
  )
)

(define-public (remove-reviewer (reviewer principal))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (map-set claim-reviewers reviewer false)
    (ok true)
  )
)

(define-public (pause-contract)
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (var-set contract-paused true)
    (ok true)
  )
)

(define-public (unpause-contract)
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (var-set contract-paused false)
    (ok true)
  )
)

(define-public (transfer-ownership (new-owner principal))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

;; Initialize with contract owner as first reviewer
(begin
  (map-set claim-reviewers tx-sender true)
)

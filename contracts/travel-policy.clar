;; Travel Policy Contract
;; Manages travel insurance policies and coverage

(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_POLICY_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_POLICY_EXPIRED (err u402))
(define-constant ERR_INSUFFICIENT_PREMIUM (err u403))
(define-constant ERR_POLICY_ACTIVE (err u405))
(define-constant ERR_CONTRACT_PAUSED (err u406))

(define-data-var contract-owner principal tx-sender)
(define-data-var contract-paused bool false)
(define-data-var next-policy-id uint u1)
(define-data-var total-policies uint u0)
(define-data-var total-premiums uint u0)

;; Policy data structure
(define-map policies
  uint
  {
    holder: principal,
    destination: (string-ascii 100),
    coverage-amount: uint,
    premium-paid: uint,
    start-date: uint,
    end-date: uint,
    policy-type: (string-ascii 50),
    is-active: bool,
    created-at: uint,
    coverage-details: (string-ascii 200)
  }
)

(define-map policy-holders principal (list 20 uint))
(define-map policy-benefits uint (list 10 (string-ascii 100)))
(define-map premium-payments uint (list 20 { amount: uint, date: uint, tx-id: (string-ascii 64) }))

;; Read-only functions
(define-read-only (get-policy (policy-id uint))
  (ok (map-get? policies policy-id))
)

(define-read-only (get-holder-policies (holder principal))
  (ok (default-to (list) (map-get? policy-holders holder)))
)

(define-read-only (get-policy-benefits (policy-id uint))
  (ok (default-to (list) (map-get? policy-benefits policy-id)))
)

(define-read-only (get-contract-stats)
  (ok {
    total-policies: (var-get total-policies),
    total-premiums: (var-get total-premiums),
    next-policy-id: (var-get next-policy-id),
    is-paused: (var-get contract-paused)
  })
)

(define-read-only (is-policy-active (policy-id uint))
  (match (map-get? policies policy-id)
    policy-data 
      (ok (and 
        (get is-active policy-data)
        (>= block-height (get start-date policy-data))
        (<= block-height (get end-date policy-data))
      ))
    (err ERR_POLICY_NOT_FOUND)
  )
)

(define-read-only (calculate-premium (coverage-amount uint) (duration uint) (destination (string-ascii 100)))
  (let (
    (base-rate u5) ;; 0.5% base rate
    (duration-factor (if (> duration u30) u150 u100)) ;; 1.5x for > 30 days
    (base-premium (/ (* coverage-amount base-rate) u1000))
  )
    (ok (/ (* base-premium duration-factor) u100))
  )
)

;; Private functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-contract-active)
  (not (var-get contract-paused))
)

(define-private (add-policy-to-holder (holder principal) (policy-id uint))
  (let (
    (current-policies (default-to (list) (map-get? policy-holders holder)))
  )
    (map-set policy-holders holder (unwrap! (as-max-len? (append current-policies policy-id) u20) ERR_INVALID_INPUT))
    (ok true)
  )
)

;; Public functions
(define-public (create-policy
  (destination (string-ascii 100))
  (coverage-amount uint)
  (start-date uint)
  (end-date uint)
  (policy-type (string-ascii 50))
  (coverage-details (string-ascii 200))
)
  (let (
    (policy-id (var-get next-policy-id))
    (duration (- end-date start-date))
    (required-premium (unwrap! (calculate-premium coverage-amount duration destination) ERR_INVALID_INPUT))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (> coverage-amount u0) ERR_INVALID_INPUT)
    (asserts! (> end-date start-date) ERR_INVALID_INPUT)
    (asserts! (>= (stx-get-balance tx-sender) required-premium) ERR_INSUFFICIENT_PREMIUM)
    
    ;; Transfer premium to contract
    (try! (stx-transfer? required-premium tx-sender (as-contract tx-sender)))
    
    ;; Create policy record
    (map-set policies policy-id {
      holder: tx-sender,
      destination: destination,
      coverage-amount: coverage-amount,
      premium-paid: required-premium,
      start-date: start-date,
      end-date: end-date,
      policy-type: policy-type,
      is-active: true,
      created-at: block-height,
      coverage-details: coverage-details
    })
    
    ;; Add default benefits
    (map-set policy-benefits policy-id (list 
      "Trip Cancellation" "Medical Emergency" "Lost Luggage" 
      "Flight Delay" "Emergency Evacuation"
    ))
    
    ;; Record premium payment
    (map-set premium-payments policy-id (list {
      amount: required-premium,
      date: block-height,
      tx-id: "initial-payment"
    }))
    
    ;; Add to holder's policies
    (try! (add-policy-to-holder tx-sender policy-id))
    
    ;; Update counters
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-policies (+ (var-get total-policies) u1))
    (var-set total-premiums (+ (var-get total-premiums) required-premium))
    
    (ok policy-id)
  )
)

(define-public (extend-policy (policy-id uint) (new-end-date uint))
  (let (
    (policy-data (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
    (additional-duration (- new-end-date (get end-date policy-data)))
    (additional-premium (unwrap! (calculate-premium (get coverage-amount policy-data) additional-duration (get destination policy-data)) ERR_INVALID_INPUT))
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq tx-sender (get holder policy-data)) ERR_NOT_AUTHORIZED)
    (asserts! (> new-end-date (get end-date policy-data)) ERR_INVALID_INPUT)
    (asserts! (>= (stx-get-balance tx-sender) additional-premium) ERR_INSUFFICIENT_PREMIUM)
    
    ;; Transfer additional premium
    (try! (stx-transfer? additional-premium tx-sender (as-contract tx-sender)))
    
    ;; Update policy
    (map-set policies policy-id 
      (merge policy-data {
        end-date: new-end-date,
        premium-paid: (+ (get premium-paid policy-data) additional-premium)
      })
    )
    
    (var-set total-premiums (+ (var-get total-premiums) additional-premium))
    (ok true)
  )
)

(define-public (cancel-policy (policy-id uint))
  (let (
    (policy-data (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
    (refund-amount (/ (get premium-paid policy-data) u2)) ;; 50% refund
  )
    (asserts! (is-contract-active) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq tx-sender (get holder policy-data)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active policy-data) ERR_POLICY_EXPIRED)
    
    ;; Deactivate policy
    (map-set policies policy-id 
      (merge policy-data { is-active: false })
    )
    
    ;; Refund partial premium
    (try! (as-contract (stx-transfer? refund-amount tx-sender (get holder policy-data))))
    
    (ok refund-amount)
  )
)

(define-public (add-coverage-benefit (policy-id uint) (benefit (string-ascii 100)))
  (let (
    (policy-data (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
    (current-benefits (default-to (list) (map-get? policy-benefits policy-id)))
  )
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    
    (map-set policy-benefits policy-id 
      (unwrap! (as-max-len? (append current-benefits benefit) u10) ERR_INVALID_INPUT)
    )
    (ok true)
  )
)

;; Admin functions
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

(define-public (withdraw-reserves (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (try! (as-contract (stx-transfer? amount tx-sender (var-get contract-owner))))
    (ok true)
  )
)

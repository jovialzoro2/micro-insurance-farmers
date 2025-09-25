;; Micro-Insurance Smart Contract for Farmers
;; Provides decentralized insurance coverage for agricultural risks

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-POLICY-EXPIRED (err u104))
(define-constant ERR-POLICY-ACTIVE (err u105))
(define-constant ERR-CLAIM-EXISTS (err u106))
(define-constant ERR-INVALID-CLAIM (err u107))
(define-constant ERR-UNAUTHORIZED (err u108))
(define-constant MIN-COVERAGE-AMOUNT u1000000) ;; 1 STX minimum
(define-constant MAX-COVERAGE-AMOUNT u100000000000) ;; 100,000 STX maximum
(define-constant POLICY-DURATION u52560) ;; ~1 year in blocks

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-pool-funds uint u0)
(define-data-var total-policies-issued uint u0)
(define-data-var total-claims-paid uint u0)

;; Data Maps
(define-map policies
  { policy-id: uint }
  {
    farmer: principal,
    coverage-amount: uint,
    premium-paid: uint,
    start-block: uint,
    end-block: uint,
    crop-type: (string-ascii 50),
    location: (string-ascii 100),
    active: bool
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    farmer: principal,
    claim-amount: uint,
    incident-type: (string-ascii 100),
    incident-date: uint,
    status: (string-ascii 20),
    submitted-block: uint,
    evidence: (string-ascii 500)
  }
)

(define-map farmer-policies
  { farmer: principal }
  { policy-ids: (list 100 uint) }
)

(define-map premium-payments
  { policy-id: uint, payment-id: uint }
  {
    amount: uint,
    payment-block: uint,
    farmer: principal
  }
)

;; Public Functions

;; Create new insurance policy
(define-public (create-policy (coverage-amount uint) (crop-type (string-ascii 50)) (location (string-ascii 100)))
  (let
    (
      (policy-id (var-get next-policy-id))
      (premium-rate u10) ;; 10% premium rate
      (premium-amount (/ (* coverage-amount premium-rate) u100))
      (current-block stacks-block-height)
      (end-block (+ current-block POLICY-DURATION))
    )
    (asserts! (and (>= coverage-amount MIN-COVERAGE-AMOUNT) (<= coverage-amount MAX-COVERAGE-AMOUNT)) ERR-INVALID-AMOUNT)
    (asserts! (>= (stx-get-balance tx-sender) premium-amount) ERR-INSUFFICIENT-FUNDS)
    
    ;; Transfer premium to contract
    (try! (stx-transfer? premium-amount tx-sender (as-contract tx-sender)))
    
    ;; Create policy record
    (map-set policies
      { policy-id: policy-id }
      {
        farmer: tx-sender,
        coverage-amount: coverage-amount,
        premium-paid: premium-amount,
        start-block: current-block,
        end-block: end-block,
        crop-type: crop-type,
        location: location,
        active: true
      }
    )
    
    ;; Update farmer's policy list
    (let
      (
        (current-policies (default-to { policy-ids: (list) } (map-get? farmer-policies { farmer: tx-sender })))
        (updated-policies (unwrap-panic (as-max-len? (append (get policy-ids current-policies) policy-id) u100)))
      )
      (map-set farmer-policies { farmer: tx-sender } { policy-ids: updated-policies })
    )
    
    ;; Update contract state
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-pool-funds (+ (var-get total-pool-funds) premium-amount))
    (var-set total-policies-issued (+ (var-get total-policies-issued) u1))
    
    (ok policy-id)
  )
)

;; Submit insurance claim
(define-public (submit-claim (policy-id uint) (claim-amount uint) (incident-type (string-ascii 100)) (evidence (string-ascii 500)))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-NOT-FOUND))
      (claim-id (var-get next-claim-id))
      (current-block stacks-block-height)
    )
    ;; Verify policy belongs to sender and is active
    (asserts! (is-eq (get farmer policy) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (get active policy) ERR-POLICY-EXPIRED)
    (asserts! (<= current-block (get end-block policy)) ERR-POLICY-EXPIRED)
    (asserts! (<= claim-amount (get coverage-amount policy)) ERR-INVALID-AMOUNT)
    
    ;; Create claim record
    (map-set claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        farmer: tx-sender,
        claim-amount: claim-amount,
        incident-type: incident-type,
        incident-date: current-block,
        status: "pending",
        submitted-block: current-block,
        evidence: evidence
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; Process claim (owner only)
(define-public (process-claim (claim-id uint) (approved bool))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR-NOT-FOUND))
      (policy-id (get policy-id claim))
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-eq (get status claim) "pending") ERR-INVALID-CLAIM)
    
    (if approved
      (begin
        ;; Approve claim and transfer funds
        (asserts! (>= (var-get total-pool-funds) (get claim-amount claim)) ERR-INSUFFICIENT-FUNDS)
        (try! (as-contract (stx-transfer? (get claim-amount claim) tx-sender (get farmer claim))))
        
        ;; Update records
        (map-set claims { claim-id: claim-id } (merge claim { status: "approved" }))
        (var-set total-pool-funds (- (var-get total-pool-funds) (get claim-amount claim)))
        (var-set total-claims-paid (+ (var-get total-claims-paid) (get claim-amount claim)))
        
        ;; Deactivate policy after payout
        (map-set policies { policy-id: policy-id } (merge policy { active: false }))
        (ok true)
      )
      (begin
        ;; Reject claim
        (map-set claims { claim-id: claim-id } (merge claim { status: "rejected" }))
        (ok false)
      )
    )
  )
)

;; Add additional premium payment
(define-public (pay-additional-premium (policy-id uint) (amount uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-NOT-FOUND))
      (payment-id u1) ;; Simplified payment tracking
    )
    (asserts! (is-eq (get farmer policy) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= (stx-get-balance tx-sender) amount) ERR-INSUFFICIENT-FUNDS)
    
    ;; Transfer additional premium
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Record payment
    (map-set premium-payments
      { policy-id: policy-id, payment-id: payment-id }
      {
        amount: amount,
        payment-block: stacks-block-height,
        farmer: tx-sender
      }
    )
    
    ;; Update pool funds
    (var-set total-pool-funds (+ (var-get total-pool-funds) amount))
    (ok true)
  )
)

;; Cancel policy (if unused)
(define-public (cancel-policy (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get farmer policy) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (get active policy) ERR-POLICY-EXPIRED)
    
    ;; Deactivate policy
    (map-set policies { policy-id: policy-id } (merge policy { active: false }))
    (ok true)
  )
)

;; Read-only Functions

;; Get policy details
(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

;; Get claim details
(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

;; Get farmer's policies
(define-read-only (get-farmer-policies (farmer principal))
  (map-get? farmer-policies { farmer: farmer })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-pool-funds: (var-get total-pool-funds),
    total-policies-issued: (var-get total-policies-issued),
    total-claims-paid: (var-get total-claims-paid),
    next-policy-id: (var-get next-policy-id),
    next-claim-id: (var-get next-claim-id)
  }
)

;; Check if policy is active
(define-read-only (is-policy-active (policy-id uint))
  (match (map-get? policies { policy-id: policy-id })
    policy (and (get active policy) (<= stacks-block-height (get end-block policy)))
    false
  )
)

;; Calculate premium for coverage amount
(define-read-only (calculate-premium (coverage-amount uint))
  (let
    (
      (premium-rate u10) ;; 10% base rate
    )
    (/ (* coverage-amount premium-rate) u100)
  )
)

;; Get pool balance
(define-read-only (get-pool-balance)
  (var-get total-pool-funds)
)

;; Private Functions

;; Validate policy parameters (internal use)
(define-private (validate-policy-params (coverage-amount uint) (crop-type (string-ascii 50)))
  (and
    (>= coverage-amount MIN-COVERAGE-AMOUNT)
    (<= coverage-amount MAX-COVERAGE-AMOUNT)
    (> (len crop-type) u0)
  )
)


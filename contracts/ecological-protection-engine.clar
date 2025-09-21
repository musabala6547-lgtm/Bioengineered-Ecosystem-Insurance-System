;; title: ecological-protection-engine
;; version: 1.0
;; summary: Insurance for ecosystem failures, species extinctions, and environmental restoration costs
;; description: Automated claim processing and payout distribution for bioengineered ecosystem protection

;; traits
;;

;; token definitions
;;

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u1))
(define-constant err-policy-not-found (err u2))
(define-constant err-insufficient-premium (err u3))
(define-constant err-claim-denied (err u4))
(define-constant err-invalid-risk-level (err u5))
(define-constant err-policy-expired (err u6))
(define-constant err-claim-already-processed (err u7))
(define-constant err-insufficient-reserves (err u8))

;; Insurance tier thresholds and payouts
(define-constant tier-1-threshold u25) ;; Early warning (10-25% payout)
(define-constant tier-2-threshold u50) ;; Moderate risk (25-50% payout)
(define-constant tier-3-threshold u75) ;; Critical threat (50-75% payout)
(define-constant tier-4-threshold u100) ;; Ecosystem collapse (75-100% payout)

(define-constant base-premium-rate u100)
(define-constant risk-multiplier-low u100)
(define-constant risk-multiplier-medium u150)
(define-constant risk-multiplier-high u200)
(define-constant risk-multiplier-critical u300)

;; data vars
(define-data-var insurance-fund uint u1000000) ;; Total insurance reserve fund
(define-data-var total-policies uint u0)
(define-data-var total-claims-processed uint u0)
(define-data-var total-payouts uint u0)
(define-data-var active-policies uint u0)
(define-data-var claims-processing-enabled bool true)
(define-data-var minimum-reserve-ratio uint u20) ;; 20% minimum reserve ratio

;; data maps
(define-map insurance-policies
  { policy-id: (string-ascii 32) }
  {
    policyholder: principal,
    ecosystem-id: (string-ascii 64),
    coverage-amount: uint,
    premium-paid: uint,
    risk-category: (string-ascii 16),
    policy-start: uint,
    policy-duration: uint,
    coverage-types: (string-ascii 128),
    status: (string-ascii 16)
  }
)

(define-map risk-assessments
  { ecosystem-id: (string-ascii 64) }
  {
    overall-risk-score: uint,
    population-risk: uint,
    genetic-risk: uint,
    environmental-risk: uint,
    climate-risk: uint,
    last-assessed: uint,
    risk-category: (string-ascii 16)
  }
)

(define-map insurance-claims
  { claim-id: (string-ascii 32) }
  {
    policy-id: (string-ascii 32),
    claimant: principal,
    claim-type: (string-ascii 16),
    damage-assessment: uint,
    claimed-amount: uint,
    approved-amount: uint,
    payout-tier: uint,
    filed-at: uint,
    processed-at: uint,
    status: (string-ascii 16)
  }
)

(define-map restoration-projects
  { project-id: (string-ascii 32) }
  {
    ecosystem-id: (string-ascii 64),
    project-type: (string-ascii 32),
    estimated-cost: uint,
    approved-funding: uint,
    completion-timeline: uint,
    success-criteria: (string-ascii 128),
    status: (string-ascii 16),
    initiated-at: uint
  }
)

(define-map premium-calculations
  { ecosystem-id: (string-ascii 64) }
  {
    base-premium: uint,
    risk-adjustment: uint,
    coverage-multiplier: uint,
    final-premium: uint,
    last-calculated: uint
  }
)

(define-map payout-history
  { transaction-id: (string-ascii 32) }
  {
    policy-id: (string-ascii 32),
    recipient: principal,
    amount: uint,
    payout-reason: (string-ascii 32),
    payout-tier: uint,
    processed-at: uint
  }
)

;; public functions

;; Initialize insurance fund
(define-public (initialize-insurance-fund (initial-fund uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set insurance-fund initial-fund)
    (ok true)
  )
)

;; Create new insurance policy
(define-public (create-policy
  (policy-id (string-ascii 32))
  (ecosystem-id (string-ascii 64))
  (coverage-amount uint)
  (duration uint)
  (coverage-types (string-ascii 128))
)
  (let (
    (risk-data (get-ecosystem-risk ecosystem-id))
    (premium-required (calculate-premium ecosystem-id coverage-amount risk-data))
  )
    (asserts! (> coverage-amount u0) err-insufficient-premium)
    (asserts! (> duration u0) err-invalid-risk-level)
    
    ;; Create policy record
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        policyholder: tx-sender,
        ecosystem-id: ecosystem-id,
        coverage-amount: coverage-amount,
        premium-paid: u0, ;; Will be updated when premium is paid
        risk-category: (get risk-category risk-data),
        policy-start: stacks-block-height,
        policy-duration: duration,
        coverage-types: coverage-types,
        status: "PENDING"
      }
    )
    
    ;; Update policy counters
    (var-set total-policies (+ (var-get total-policies) u1))
    
    (ok premium-required)
  )
)

;; Pay premium and activate policy
(define-public (pay-premium (policy-id (string-ascii 32)) (premium-amount uint))
  (let (
    (policy-data (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
    (required-premium (calculate-premium 
                        (get ecosystem-id policy-data) 
                        (get coverage-amount policy-data) 
                        (get-ecosystem-risk (get ecosystem-id policy-data))))
  )
    (asserts! (is-eq tx-sender (get policyholder policy-data)) err-unauthorized)
    (asserts! (>= premium-amount required-premium) err-insufficient-premium)
    
    ;; Update policy with premium payment
    (map-set insurance-policies
      { policy-id: policy-id }
      (merge policy-data {
        premium-paid: premium-amount,
        status: "ACTIVE"
      })
    )
    
    ;; Add premium to insurance fund
    (var-set insurance-fund (+ (var-get insurance-fund) premium-amount))
    (var-set active-policies (+ (var-get active-policies) u1))
    
    (ok true)
  )
)

;; Update ecosystem risk assessment
(define-public (update-risk-assessment
  (ecosystem-id (string-ascii 64))
  (overall-risk uint)
  (population-risk uint)
  (genetic-risk uint)
  (environmental-risk uint)
  (climate-risk uint)
)
  (let (
    (risk-category (determine-risk-category overall-risk))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (and (<= overall-risk u100) (<= population-risk u100)) err-invalid-risk-level)
    (asserts! (and (<= genetic-risk u100) (<= environmental-risk u100)) err-invalid-risk-level)
    (asserts! (<= climate-risk u100) err-invalid-risk-level)
    
    (map-set risk-assessments
      { ecosystem-id: ecosystem-id }
      {
        overall-risk-score: overall-risk,
        population-risk: population-risk,
        genetic-risk: genetic-risk,
        environmental-risk: environmental-risk,
        climate-risk: climate-risk,
        last-assessed: stacks-block-height,
        risk-category: risk-category
      }
    )
    
    (ok risk-category)
  )
)

;; File insurance claim
(define-public (file-claim
  (claim-id (string-ascii 32))
  (policy-id (string-ascii 32))
  (claim-type (string-ascii 16))
  (damage-assessment uint)
  (claimed-amount uint)
)
  (let (
    (policy-data (unwrap! (map-get? insurance-policies { policy-id: policy-id }) err-policy-not-found))
    (policy-expiry (+ (get policy-start policy-data) (get policy-duration policy-data)))
  )
    (asserts! (is-eq tx-sender (get policyholder policy-data)) err-unauthorized)
    (asserts! (is-eq (get status policy-data) "ACTIVE") err-policy-expired)
    (asserts! (<= stacks-block-height policy-expiry) err-policy-expired)
    (asserts! (<= claimed-amount (get coverage-amount policy-data)) err-claim-denied)
    
    ;; Create claim record
    (map-set insurance-claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        claim-type: claim-type,
        damage-assessment: damage-assessment,
        claimed-amount: claimed-amount,
        approved-amount: u0,
        payout-tier: u0,
        filed-at: stacks-block-height,
        processed-at: u0,
        status: "PENDING"
      }
    )
    
    (ok true)
  )
)

;; Process insurance claim (automated)
(define-public (process-claim (claim-id (string-ascii 32)) (ecosystem-health-score uint))
  (let (
    (claim-data (unwrap! (map-get? insurance-claims { claim-id: claim-id }) err-claim-denied))
    (policy-data (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim-data) }) err-policy-not-found))
    (payout-result (calculate-payout ecosystem-health-score (get claimed-amount claim-data) (get coverage-amount policy-data)))
    (payout-amount (get payout-amount payout-result))
    (payout-tier (get tier payout-result))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (is-eq (get status claim-data) "PENDING") err-claim-already-processed)
    (asserts! (>= (var-get insurance-fund) payout-amount) err-insufficient-reserves)
    
    ;; Update claim with approval
    (map-set insurance-claims
      { claim-id: claim-id }
      (merge claim-data {
        approved-amount: payout-amount,
        payout-tier: payout-tier,
        processed-at: stacks-block-height,
        status: "APPROVED"
      })
    )
    
    ;; Process payout if amount > 0
    (if (> payout-amount u0)
      (begin
        (var-set insurance-fund (- (var-get insurance-fund) payout-amount))
        (var-set total-payouts (+ (var-get total-payouts) payout-amount))
        (unwrap! (record-payout claim-id policy-data payout-amount payout-tier) err-claim-denied)
      )
      true
    )
    
    (var-set total-claims-processed (+ (var-get total-claims-processed) u1))
    
    (ok payout-amount)
  )
)

;; Initiate ecosystem restoration project
(define-public (initiate-restoration
  (project-id (string-ascii 32))
  (ecosystem-id (string-ascii 64))
  (project-type (string-ascii 32))
  (estimated-cost uint)
  (timeline uint)
  (success-criteria (string-ascii 128))
)
  (let (
    (available-funds (var-get insurance-fund))
    (reserve-requirement (/ (* available-funds (var-get minimum-reserve-ratio)) u100))
    (available-for-restoration (- available-funds reserve-requirement))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (>= available-for-restoration estimated-cost) err-insufficient-reserves)
    
    (map-set restoration-projects
      { project-id: project-id }
      {
        ecosystem-id: ecosystem-id,
        project-type: project-type,
        estimated-cost: estimated-cost,
        approved-funding: estimated-cost,
        completion-timeline: timeline,
        success-criteria: success-criteria,
        status: "APPROVED",
        initiated-at: stacks-block-height
      }
    )
    
    ;; Allocate funds for restoration
    (var-set insurance-fund (- (var-get insurance-fund) estimated-cost))
    
    (ok true)
  )
)

;; Adjust premium rates based on risk changes
(define-public (adjust-premium-rates (ecosystem-id (string-ascii 64)) (rate-adjustment uint))
  (let (
    (current-calculation (map-get? premium-calculations { ecosystem-id: ecosystem-id }))
    (base-premium (if (is-some current-calculation) 
                     (get base-premium (unwrap! current-calculation err-policy-not-found))
                     base-premium-rate))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (<= rate-adjustment u500) err-invalid-risk-level) ;; Max 5x adjustment
    
    (map-set premium-calculations
      { ecosystem-id: ecosystem-id }
      {
        base-premium: base-premium,
        risk-adjustment: rate-adjustment,
        coverage-multiplier: u100,
        final-premium: (/ (* base-premium rate-adjustment) u100),
        last-calculated: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; read only functions

;; Get policy information
(define-read-only (get-policy-info (policy-id (string-ascii 32)))
  (map-get? insurance-policies { policy-id: policy-id })
)

;; Get risk assessment data
(define-read-only (get-risk-assessment (ecosystem-id (string-ascii 64)))
  (map-get? risk-assessments { ecosystem-id: ecosystem-id })
)

;; Get claim information
(define-read-only (get-claim-info (claim-id (string-ascii 32)))
  (map-get? insurance-claims { claim-id: claim-id })
)

;; Get restoration project info
(define-read-only (get-restoration-project (project-id (string-ascii 32)))
  (map-get? restoration-projects { project-id: project-id })
)

;; Get current insurance fund balance
(define-read-only (get-fund-balance)
  (var-get insurance-fund)
)

;; Get insurance statistics
(define-read-only (get-insurance-stats)
  {
    total-fund: (var-get insurance-fund),
    total-policies: (var-get total-policies),
    active-policies: (var-get active-policies),
    total-claims: (var-get total-claims-processed),
    total-payouts: (var-get total-payouts),
    claims-enabled: (var-get claims-processing-enabled)
  }
)

;; Calculate premium for ecosystem and coverage
(define-read-only (calculate-premium-quote (ecosystem-id (string-ascii 64)) (coverage-amount uint))
  (let (
    (risk-data (get-ecosystem-risk ecosystem-id))
  )
    (calculate-premium ecosystem-id coverage-amount risk-data)
  )
)

;; private functions

;; Get ecosystem risk data with defaults
(define-private (get-ecosystem-risk (ecosystem-id (string-ascii 64)))
  (default-to 
    { overall-risk-score: u50, population-risk: u50, genetic-risk: u50, 
      environmental-risk: u50, climate-risk: u50, last-assessed: u0, risk-category: "MEDIUM" }
    (map-get? risk-assessments { ecosystem-id: ecosystem-id })
  )
)

;; Calculate premium based on risk and coverage
(define-private (calculate-premium (ecosystem-id (string-ascii 64)) (coverage-amount uint) (risk-data (tuple (overall-risk-score uint) (population-risk uint) (genetic-risk uint) (environmental-risk uint) (climate-risk uint) (last-assessed uint) (risk-category (string-ascii 16)))))
  (let (
    (base-rate base-premium-rate)
    (risk-multiplier (get-risk-multiplier (get risk-category risk-data)))
    (coverage-factor (/ coverage-amount u10000)) ;; Scale coverage amount
  )
    (/ (* (* base-rate risk-multiplier) coverage-factor) u10000)
  )
)

;; Determine risk category based on overall risk score
(define-private (determine-risk-category (overall-risk uint))
  (if (<= overall-risk u25)
    "LOW"
    (if (<= overall-risk u50)
      "MEDIUM"
      (if (<= overall-risk u75)
        "HIGH"
        "CRITICAL"
      )
    )
  )
)

;; Get risk multiplier for premium calculation
(define-private (get-risk-multiplier (risk-category (string-ascii 16)))
  (if (is-eq risk-category "LOW")
    risk-multiplier-low
    (if (is-eq risk-category "MEDIUM")
      risk-multiplier-medium
      (if (is-eq risk-category "HIGH")
        risk-multiplier-high
        risk-multiplier-critical
      )
    )
  )
)

;; Calculate payout amount and tier based on ecosystem health
(define-private (calculate-payout (health-score uint) (claimed-amount uint) (coverage-amount uint))
  (let (
    (damage-severity (- u100 health-score)) ;; Inverted health score
    (payout-percentage (determine-payout-percentage damage-severity))
    (tier (determine-payout-tier damage-severity))
    (calculated-payout (/ (* claimed-amount payout-percentage) u100))
    (final-payout (if (<= calculated-payout coverage-amount) calculated-payout coverage-amount))
  )
    { payout-amount: final-payout, tier: tier }
  )
)

;; Determine payout percentage based on damage severity
(define-private (determine-payout-percentage (damage-severity uint))
  (if (<= damage-severity tier-1-threshold)
    u15 ;; 15% payout for early warning
    (if (<= damage-severity tier-2-threshold)
      u35 ;; 35% payout for moderate risk
      (if (<= damage-severity tier-3-threshold)
        u60 ;; 60% payout for critical threat
        u85 ;; 85% payout for ecosystem collapse
      )
    )
  )
)

;; Determine payout tier based on damage severity
(define-private (determine-payout-tier (damage-severity uint))
  (if (<= damage-severity tier-1-threshold)
    u1
    (if (<= damage-severity tier-2-threshold)
      u2
      (if (<= damage-severity tier-3-threshold)
        u3
        u4
      )
    )
  )
)

;; Record payout transaction
(define-private (record-payout (claim-id (string-ascii 32)) (policy-data (tuple (policyholder principal) (ecosystem-id (string-ascii 64)) (coverage-amount uint) (premium-paid uint) (risk-category (string-ascii 16)) (policy-start uint) (policy-duration uint) (coverage-types (string-ascii 128)) (status (string-ascii 16)))) (payout-amount uint) (tier uint))
  (let (
    (transaction-id "PAYOUT-TX")
  )
    (map-set payout-history
      { transaction-id: transaction-id }
      {
        policy-id: claim-id, ;; Using claim-id as policy reference
        recipient: (get policyholder policy-data),
        amount: payout-amount,
        payout-reason: "CLAIM",
        payout-tier: tier,
        processed-at: stacks-block-height
      }
    )
    (ok true)
  )
)


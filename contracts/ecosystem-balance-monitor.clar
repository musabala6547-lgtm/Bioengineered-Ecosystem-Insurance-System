;; title: ecosystem-balance-monitor
;; version: 1.0
;; summary: Real-time monitoring of species populations, genetic diversity, and ecological interactions
;; description: Provides automated threshold breach detection and ecosystem stability analysis

;; traits
;;

;; token definitions
;;

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u1))
(define-constant err-species-not-found (err u2))
(define-constant err-invalid-parameters (err u3))
(define-constant err-threshold-breach (err u4))
(define-constant err-insufficient-data (err u5))

;; Ecosystem health thresholds
(define-constant critical-population-threshold u100)
(define-constant genetic-diversity-minimum u50)
(define-constant interaction-stability-minimum u70)
(define-constant population-variance-maximum u30)

;; data vars
(define-data-var ecosystem-id (string-ascii 64) "ECO-001")
(define-data-var monitoring-active bool true)
(define-data-var alert-threshold-level uint u3)
(define-data-var last-assessment-block uint u0)
(define-data-var total-species-count uint u0)
(define-data-var ecosystem-health-score uint u100)

;; data maps
(define-map species-populations
  { species-id: (string-ascii 32) }
  { 
    current-population: uint,
    baseline-population: uint,
    genetic-diversity-index: uint,
    last-updated: uint,
    conservation-status: (string-ascii 16)
  }
)

(define-map ecological-interactions
  { interaction-id: (string-ascii 32) }
  {
    predator-species: (string-ascii 32),
    prey-species: (string-ascii 32),
    interaction-strength: uint,
    stability-rating: uint,
    last-measured: uint
  }
)

(define-map threshold-alerts
  { alert-id: (string-ascii 32) }
  {
    species-affected: (string-ascii 32),
    alert-type: (string-ascii 16),
    severity-level: uint,
    triggered-at: uint,
    resolved: bool
  }
)

(define-map monitoring-parameters
  { parameter-name: (string-ascii 32) }
  {
    current-value: uint,
    threshold-min: uint,
    threshold-max: uint,
    measurement-unit: (string-ascii 16),
    last-checked: uint
  }
)

;; public functions

;; Initialize ecosystem monitoring with baseline data
(define-public (initialize-ecosystem (eco-id (string-ascii 64)) (species-count uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set ecosystem-id eco-id)
    (var-set total-species-count species-count)
    (var-set last-assessment-block stacks-block-height)
    (ok true)
  )
)

;; Register a new species for monitoring
(define-public (register-species 
  (species-id (string-ascii 32)) 
  (initial-population uint) 
  (genetic-diversity uint)
  (status (string-ascii 16))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (> initial-population u0) err-invalid-parameters)
    (map-set species-populations
      { species-id: species-id }
      {
        current-population: initial-population,
        baseline-population: initial-population,
        genetic-diversity-index: genetic-diversity,
        last-updated: stacks-block-height,
        conservation-status: status
      }
    )
    (ok true)
  )
)

;; Update species population data
(define-public (update-species-population 
  (species-id (string-ascii 32)) 
  (new-population uint)
  (genetic-diversity uint)
)
  (let (
    (existing-data (unwrap! (map-get? species-populations { species-id: species-id }) err-species-not-found))
    (baseline-pop (get baseline-population existing-data))
    (population-change (if (>= new-population baseline-pop) 
                         (- new-population baseline-pop)
                         (- baseline-pop new-population)))
    (change-percentage (/ (* population-change u100) baseline-pop))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    ;; Update population data
    (map-set species-populations
      { species-id: species-id }
      (merge existing-data {
        current-population: new-population,
        genetic-diversity-index: genetic-diversity,
        last-updated: stacks-block-height
      })
    )
    
    ;; Check for threshold breaches
    (if (> change-percentage population-variance-maximum)
      (unwrap! (trigger-population-alert species-id new-population change-percentage) err-threshold-breach)
      true
    )
    
    ;; Check genetic diversity
    (if (< genetic-diversity genetic-diversity-minimum)
      (unwrap! (trigger-genetic-alert species-id genetic-diversity) err-threshold-breach)
      true
    )
    
    (ok true)
  )
)

;; Record ecological interactions between species
(define-public (record-interaction 
  (interaction-id (string-ascii 32))
  (predator (string-ascii 32))
  (prey (string-ascii 32))
  (strength uint)
  (stability uint)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (and (> strength u0) (<= strength u100)) err-invalid-parameters)
    (asserts! (and (> stability u0) (<= stability u100)) err-invalid-parameters)
    
    (map-set ecological-interactions
      { interaction-id: interaction-id }
      {
        predator-species: predator,
        prey-species: prey,
        interaction-strength: strength,
        stability-rating: stability,
        last-measured: stacks-block-height
      }
    )
    
    ;; Check interaction stability
    (if (< stability interaction-stability-minimum)
      (unwrap! (trigger-interaction-alert interaction-id stability) err-threshold-breach)
      true
    )
    
    (ok true)
  )
)

;; Set monitoring parameters and thresholds
(define-public (set-monitoring-parameter 
  (param-name (string-ascii 32))
  (current-val uint)
  (min-threshold uint)
  (max-threshold uint)
  (unit (string-ascii 16))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (< min-threshold max-threshold) err-invalid-parameters)
    
    (map-set monitoring-parameters
      { parameter-name: param-name }
      {
        current-value: current-val,
        threshold-min: min-threshold,
        threshold-max: max-threshold,
        measurement-unit: unit,
        last-checked: stacks-block-height
      }
    )
    
    ;; Check if current value is within acceptable range
    (if (or (< current-val min-threshold) (> current-val max-threshold))
      (unwrap! (trigger-parameter-alert param-name current-val) err-threshold-breach)
      true
    )
    
    (ok true)
  )
)

;; Perform comprehensive ecosystem health assessment
(define-public (assess-ecosystem-health)
  (let (
    (health-score (calculate-ecosystem-health))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set ecosystem-health-score health-score)
    (var-set last-assessment-block stacks-block-height)
    
    ;; Trigger alerts based on health score
    (if (< health-score u30)
      (unwrap! (trigger-critical-health-alert health-score) err-threshold-breach)
      (if (< health-score u60)
        (unwrap! (trigger-moderate-health-alert health-score) err-threshold-breach)
        true
      )
    )
    
    (ok health-score)
  )
)

;; read only functions

;; Get species population data
(define-read-only (get-species-data (species-id (string-ascii 32)))
  (map-get? species-populations { species-id: species-id })
)

;; Get ecological interaction data
(define-read-only (get-interaction-data (interaction-id (string-ascii 32)))
  (map-get? ecological-interactions { interaction-id: interaction-id })
)

;; Get current ecosystem health score
(define-read-only (get-ecosystem-health)
  (var-get ecosystem-health-score)
)

;; Get monitoring parameter data
(define-read-only (get-monitoring-parameter (param-name (string-ascii 32)))
  (map-get? monitoring-parameters { parameter-name: param-name })
)

;; Get alert information
(define-read-only (get-alert-data (alert-id (string-ascii 32)))
  (map-get? threshold-alerts { alert-id: alert-id })
)

;; Check if monitoring is active
(define-read-only (is-monitoring-active)
  (var-get monitoring-active)
)

;; Get ecosystem summary statistics
(define-read-only (get-ecosystem-summary)
  {
    ecosystem-id: (var-get ecosystem-id),
    total-species: (var-get total-species-count),
    health-score: (var-get ecosystem-health-score),
    last-assessment: (var-get last-assessment-block),
    monitoring-active: (var-get monitoring-active)
  }
)

;; private functions

;; Calculate overall ecosystem health score
(define-private (calculate-ecosystem-health)
  ;; Simplified health calculation based on multiple factors
  ;; In real implementation, this would use more sophisticated algorithms
  (let (
    (base-score u100)
    (species-count (var-get total-species-count))
  )
    ;; Return a calculated health score (simplified for demonstration)
    (if (> species-count u10)
      (if (> species-count u20) u90 u80)
      u60
    )
  )
)

;; Trigger population-related alerts
(define-private (trigger-population-alert (species-id (string-ascii 32)) (population uint) (change-pct uint))
  (let (
    (alert-id "POP-ALERT")
    (severity (if (> change-pct u50) u3 (if (> change-pct u30) u2 u1)))
  )
    (map-set threshold-alerts
      { alert-id: alert-id }
      {
        species-affected: species-id,
        alert-type: "POPULATION",
        severity-level: severity,
        triggered-at: stacks-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Trigger genetic diversity alerts
(define-private (trigger-genetic-alert (species-id (string-ascii 32)) (diversity uint))
  (let (
    (alert-id "GEN-ALERT")
  )
    (map-set threshold-alerts
      { alert-id: alert-id }
      {
        species-affected: species-id,
        alert-type: "GENETIC",
        severity-level: u2,
        triggered-at: stacks-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Trigger interaction stability alerts
(define-private (trigger-interaction-alert (interaction-id (string-ascii 32)) (stability uint))
  (let (
    (alert-id "INT-ALERT")
    (severity (if (< stability u30) u3 u2))
  )
    (map-set threshold-alerts
      { alert-id: alert-id }
      {
        species-affected: interaction-id,
        alert-type: "INTERACTION",
        severity-level: severity,
        triggered-at: stacks-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Trigger parameter threshold alerts
(define-private (trigger-parameter-alert (param-name (string-ascii 32)) (value uint))
  (let (
    (alert-id "PAR-ALERT")
  )
    (map-set threshold-alerts
      { alert-id: alert-id }
      {
        species-affected: param-name,
        alert-type: "PARAMETER",
        severity-level: u2,
        triggered-at: stacks-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Trigger critical health alerts
(define-private (trigger-critical-health-alert (health-score uint))
  (let (
    (alert-id "ECOSYSTEM-CRIT")
  )
    (map-set threshold-alerts
      { alert-id: alert-id }
      {
        species-affected: "ECOSYSTEM",
        alert-type: "CRITICAL",
        severity-level: u3,
        triggered-at: stacks-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Trigger moderate health alerts
(define-private (trigger-moderate-health-alert (health-score uint))
  (let (
    (alert-id "ECOSYSTEM-MOD")
  )
    (map-set threshold-alerts
      { alert-id: alert-id }
      {
        species-affected: "ECOSYSTEM",
        alert-type: "MODERATE",
        severity-level: u2,
        triggered-at: stacks-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)


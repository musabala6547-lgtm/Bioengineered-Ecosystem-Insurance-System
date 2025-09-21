;; title: environmental-stability-tracker
;; version: 1.0
;; summary: Monitoring of habitat conditions, resource availability, and ecosystem health indicators
;; description: Tracks environmental parameters and habitat quality for bioengineered ecosystems

;; traits
;;

;; token definitions
;;

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u1))
(define-constant err-sensor-not-found (err u2))
(define-constant err-invalid-reading (err u3))
(define-constant err-threshold-exceeded (err u4))
(define-constant err-habitat-degraded (err u5))
(define-constant err-resource-depleted (err u6))

;; Environmental parameter thresholds
(define-constant temperature-min u15)
(define-constant temperature-max u35)
(define-constant humidity-min u40)
(define-constant humidity-max u80)
(define-constant ph-min u60)
(define-constant ph-max u80)
(define-constant oxygen-min u70)
(define-constant co2-max u40)
(define-constant nutrient-min u50)
(define-constant stability-threshold u70)

;; data vars
(define-data-var habitat-id (string-ascii 64) "HAB-001")
(define-data-var monitoring-enabled bool true)
(define-data-var last-stability-check uint u0)
(define-data-var overall-stability-score uint u100)
(define-data-var active-sensors uint u0)
(define-data-var climate-stability-rating uint u100)
(define-data-var resource-availability-score uint u100)

;; data maps
(define-map environmental-sensors
  { sensor-id: (string-ascii 32) }
  {
    sensor-type: (string-ascii 16),
    current-reading: uint,
    baseline-value: uint,
    min-threshold: uint,
    max-threshold: uint,
    location: (string-ascii 32),
    last-updated: uint,
    status: (string-ascii 16)
  }
)

(define-map habitat-conditions
  { zone-id: (string-ascii 32) }
  {
    temperature: uint,
    humidity: uint,
    ph-level: uint,
    oxygen-level: uint,
    co2-level: uint,
    light-intensity: uint,
    quality-score: uint,
    last-assessed: uint
  }
)

(define-map resource-reserves
  { resource-id: (string-ascii 32) }
  {
    resource-type: (string-ascii 16),
    current-amount: uint,
    baseline-amount: uint,
    consumption-rate: uint,
    replenishment-rate: uint,
    depletion-risk: uint,
    last-measured: uint
  }
)

(define-map climate-patterns
  { pattern-id: (string-ascii 32) }
  {
    pattern-type: (string-ascii 16),
    frequency: uint,
    intensity: uint,
    stability-impact: uint,
    prediction-accuracy: uint,
    last-recorded: uint
  }
)

(define-map stability-alerts
  { alert-id: (string-ascii 32) }
  {
    alert-category: (string-ascii 16),
    affected-zone: (string-ascii 32),
    severity: uint,
    parameter-value: uint,
    threshold-breached: uint,
    triggered-at: uint,
    mitigation-required: bool
  }
)

;; public functions

;; Initialize habitat monitoring system
(define-public (initialize-habitat (hab-id (string-ascii 64)) (sensor-count uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set habitat-id hab-id)
    (var-set active-sensors sensor-count)
    (var-set last-stability-check stacks-block-height)
    (ok true)
  )
)

;; Register environmental sensor
(define-public (register-sensor
  (sensor-id (string-ascii 32))
  (sensor-type (string-ascii 16))
  (baseline uint)
  (min-thresh uint)
  (max-thresh uint)
  (location (string-ascii 32))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (< min-thresh max-thresh) err-invalid-reading)
    (map-set environmental-sensors
      { sensor-id: sensor-id }
      {
        sensor-type: sensor-type,
        current-reading: baseline,
        baseline-value: baseline,
        min-threshold: min-thresh,
        max-threshold: max-thresh,
        location: location,
        last-updated: stacks-block-height,
        status: "ACTIVE"
      }
    )
    (ok true)
  )
)

;; Update sensor readings
(define-public (update-sensor-reading
  (sensor-id (string-ascii 32))
  (new-reading uint)
)
  (let (
    (sensor-data (unwrap! (map-get? environmental-sensors { sensor-id: sensor-id }) err-sensor-not-found))
    (min-threshold (get min-threshold sensor-data))
    (max-threshold (get max-threshold sensor-data))
    (sensor-type (get sensor-type sensor-data))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    ;; Update sensor reading
    (map-set environmental-sensors
      { sensor-id: sensor-id }
      (merge sensor-data {
        current-reading: new-reading,
        last-updated: stacks-block-height
      })
    )
    
    ;; Check threshold violations
    (if (or (< new-reading min-threshold) (> new-reading max-threshold))
      (unwrap! (trigger-environmental-alert sensor-id sensor-type new-reading min-threshold max-threshold) err-threshold-exceeded)
      true
    )
    
    (ok true)
  )
)

;; Update habitat zone conditions
(define-public (update-habitat-zone
  (zone-id (string-ascii 32))
  (temp uint)
  (humidity uint)
  (ph uint)
  (oxygen uint)
  (co2 uint)
  (light uint)
)
  (let (
    (quality-score (calculate-habitat-quality temp humidity ph oxygen co2 light))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    ;; Validate readings are within reasonable ranges
    (asserts! (and (>= temp u0) (<= temp u50)) err-invalid-reading)
    (asserts! (and (>= humidity u0) (<= humidity u100)) err-invalid-reading)
    (asserts! (and (>= ph u0) (<= ph u140)) err-invalid-reading)
    
    (map-set habitat-conditions
      { zone-id: zone-id }
      {
        temperature: temp,
        humidity: humidity,
        ph-level: ph,
        oxygen-level: oxygen,
        co2-level: co2,
        light-intensity: light,
        quality-score: quality-score,
        last-assessed: stacks-block-height
      }
    )
    
    ;; Check for habitat degradation
    (if (< quality-score u50)
      (unwrap! (trigger-habitat-alert zone-id quality-score) err-habitat-degraded)
      true
    )
    
    ;; Check individual parameters
    (unwrap! (check-environmental-parameters zone-id temp humidity ph oxygen co2) err-threshold-exceeded)
    
    (ok quality-score)
  )
)

;; Update resource availability
(define-public (update-resource-reserves
  (resource-id (string-ascii 32))
  (resource-type (string-ascii 16))
  (current-amount uint)
  (consumption-rate uint)
  (replenishment-rate uint)
)
  (let (
    (existing-data (map-get? resource-reserves { resource-id: resource-id }))
    (baseline (if (is-some existing-data) 
                 (get baseline-amount (unwrap! existing-data err-resource-depleted))
                 current-amount))
    (depletion-risk (calculate-depletion-risk current-amount baseline consumption-rate replenishment-rate))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    (map-set resource-reserves
      { resource-id: resource-id }
      {
        resource-type: resource-type,
        current-amount: current-amount,
        baseline-amount: baseline,
        consumption-rate: consumption-rate,
        replenishment-rate: replenishment-rate,
        depletion-risk: depletion-risk,
        last-measured: stacks-block-height
      }
    )
    
    ;; Alert if resource depletion risk is high
    (if (> depletion-risk u70)
      (unwrap! (trigger-resource-alert resource-id depletion-risk) err-resource-depleted)
      true
    )
    
    (ok depletion-risk)
  )
)

;; Record climate pattern data
(define-public (record-climate-pattern
  (pattern-id (string-ascii 32))
  (pattern-type (string-ascii 16))
  (frequency uint)
  (intensity uint)
  (stability-impact uint)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (and (> frequency u0) (<= frequency u100)) err-invalid-reading)
    (asserts! (and (> intensity u0) (<= intensity u100)) err-invalid-reading)
    (asserts! (and (> stability-impact u0) (<= stability-impact u100)) err-invalid-reading)
    
    (map-set climate-patterns
      { pattern-id: pattern-id }
      {
        pattern-type: pattern-type,
        frequency: frequency,
        intensity: intensity,
        stability-impact: stability-impact,
        prediction-accuracy: u75,
        last-recorded: stacks-block-height
      }
    )
    
    ;; Update climate stability rating
    (let (
      (current-rating (var-get climate-stability-rating))
      (impact-adjustment (if (> stability-impact u50) (- u100 stability-impact) u0))
      (new-rating (if (> impact-adjustment u0) 
                    (- current-rating impact-adjustment)
                    current-rating))
    )
      (var-set climate-stability-rating new-rating)
      
      ;; Alert if climate stability is compromised
      (if (< new-rating stability-threshold)
        (unwrap! (trigger-climate-alert pattern-id new-rating) err-threshold-exceeded)
        true
      )
    )
    
    (ok true)
  )
)

;; Perform comprehensive stability assessment
(define-public (assess-environmental-stability)
  (let (
    (stability-score (calculate-overall-stability))
  )
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set overall-stability-score stability-score)
    (var-set last-stability-check stacks-block-height)
    
    ;; Trigger alerts based on stability score
    (if (< stability-score u30)
      (unwrap! (trigger-critical-stability-alert stability-score) err-threshold-exceeded)
      (if (< stability-score u60)
        (unwrap! (trigger-moderate-stability-alert stability-score) err-threshold-exceeded)
        true
      )
    )
    
    (ok stability-score)
  )
)

;; read only functions

;; Get sensor data
(define-read-only (get-sensor-data (sensor-id (string-ascii 32)))
  (map-get? environmental-sensors { sensor-id: sensor-id })
)

;; Get habitat zone conditions
(define-read-only (get-habitat-conditions (zone-id (string-ascii 32)))
  (map-get? habitat-conditions { zone-id: zone-id })
)

;; Get resource reserve data
(define-read-only (get-resource-data (resource-id (string-ascii 32)))
  (map-get? resource-reserves { resource-id: resource-id })
)

;; Get climate pattern data
(define-read-only (get-climate-pattern (pattern-id (string-ascii 32)))
  (map-get? climate-patterns { pattern-id: pattern-id })
)

;; Get stability alert data
(define-read-only (get-stability-alert (alert-id (string-ascii 32)))
  (map-get? stability-alerts { alert-id: alert-id })
)

;; Get overall stability score
(define-read-only (get-stability-score)
  (var-get overall-stability-score)
)

;; Get habitat summary
(define-read-only (get-habitat-summary)
  {
    habitat-id: (var-get habitat-id),
    stability-score: (var-get overall-stability-score),
    climate-rating: (var-get climate-stability-rating),
    resource-score: (var-get resource-availability-score),
    active-sensors: (var-get active-sensors),
    last-check: (var-get last-stability-check)
  }
)

;; private functions

;; Calculate habitat quality score
(define-private (calculate-habitat-quality (temp uint) (humidity uint) (ph uint) (oxygen uint) (co2 uint) (light uint))
  (let (
    (temp-score (if (and (>= temp temperature-min) (<= temp temperature-max)) u20 u0))
    (humidity-score (if (and (>= humidity humidity-min) (<= humidity humidity-max)) u20 u0))
    (ph-score (if (and (>= ph ph-min) (<= ph ph-max)) u20 u0))
    (oxygen-score (if (>= oxygen oxygen-min) u20 u0))
    (co2-score (if (<= co2 co2-max) u20 u0))
  )
    (+ temp-score humidity-score ph-score oxygen-score co2-score)
  )
)

;; Calculate resource depletion risk
(define-private (calculate-depletion-risk (current uint) (baseline uint) (consumption uint) (replenishment uint))
  (let (
    (availability-ratio (if (> baseline u0) (/ (* current u100) baseline) u0))
    (net-consumption (if (> consumption replenishment) (- consumption replenishment) u0))
    (risk-factor (if (> net-consumption u0) (+ u50 (/ net-consumption u2)) u10))
  )
    (if (< availability-ratio u50)
      (+ risk-factor u30)
      risk-factor
    )
  )
)

;; Calculate overall environmental stability
(define-private (calculate-overall-stability)
  (let (
    (climate-weight u30)
    (resource-weight u30)
    (habitat-weight u40)
    (climate-score (var-get climate-stability-rating))
    (resource-score (var-get resource-availability-score))
    (habitat-score u80) ;; Simplified - would aggregate from all zones
  )
    (/ (+ (* climate-score climate-weight) 
          (* resource-score resource-weight) 
          (* habitat-score habitat-weight)) 
       u100)
  )
)

;; Check environmental parameters against thresholds
(define-private (check-environmental-parameters (zone-id (string-ascii 32)) (temp uint) (humidity uint) (ph uint) (oxygen uint) (co2 uint))
  (begin
    ;; Temperature check
    (if (or (< temp temperature-min) (> temp temperature-max))
      (unwrap! (trigger-parameter-alert zone-id "TEMPERATURE" temp) err-threshold-exceeded)
      true
    )
    
    ;; Humidity check
    (if (or (< humidity humidity-min) (> humidity humidity-max))
      (unwrap! (trigger-parameter-alert zone-id "HUMIDITY" humidity) err-threshold-exceeded)
      true
    )
    
    ;; pH check
    (if (or (< ph ph-min) (> ph ph-max))
      (unwrap! (trigger-parameter-alert zone-id "PH" ph) err-threshold-exceeded)
      true
    )
    
    ;; Oxygen check
    (if (< oxygen oxygen-min)
      (unwrap! (trigger-parameter-alert zone-id "OXYGEN" oxygen) err-threshold-exceeded)
      true
    )
    
    ;; CO2 check
    (if (> co2 co2-max)
      (unwrap! (trigger-parameter-alert zone-id "CO2" co2) err-threshold-exceeded)
      true
    )
    
    (ok true)
  )
)

;; Trigger environmental alerts
(define-private (trigger-environmental-alert (sensor-id (string-ascii 32)) (sensor-type (string-ascii 16)) (reading uint) (min-thresh uint) (max-thresh uint))
  (let (
    (alert-id "ENV-ALERT")
    (severity (if (or (< reading (/ min-thresh u2)) (> reading (* max-thresh u2))) u3 u2))
    (threshold-breached (if (< reading min-thresh) min-thresh max-thresh))
  )
    (map-set stability-alerts
      { alert-id: alert-id }
      {
        alert-category: "ENVIRONMENTAL",
        affected-zone: sensor-id,
        severity: severity,
        parameter-value: reading,
        threshold-breached: threshold-breached,
        triggered-at: stacks-block-height,
        mitigation-required: true
      }
    )
    (ok true)
  )
)

;; Trigger habitat degradation alerts
(define-private (trigger-habitat-alert (zone-id (string-ascii 32)) (quality-score uint))
  (let (
    (alert-id "HAB-ALERT")
    (severity (if (< quality-score u25) u3 u2))
  )
    (map-set stability-alerts
      { alert-id: alert-id }
      {
        alert-category: "HABITAT",
        affected-zone: zone-id,
        severity: severity,
        parameter-value: quality-score,
        threshold-breached: u50,
        triggered-at: stacks-block-height,
        mitigation-required: true
      }
    )
    (ok true)
  )
)

;; Trigger resource depletion alerts
(define-private (trigger-resource-alert (resource-id (string-ascii 32)) (risk-level uint))
  (let (
    (alert-id "RES-ALERT")
    (severity (if (> risk-level u85) u3 u2))
  )
    (map-set stability-alerts
      { alert-id: alert-id }
      {
        alert-category: "RESOURCE",
        affected-zone: resource-id,
        severity: severity,
        parameter-value: risk-level,
        threshold-breached: u70,
        triggered-at: stacks-block-height,
        mitigation-required: true
      }
    )
    (ok true)
  )
)

;; Trigger climate stability alerts
(define-private (trigger-climate-alert (pattern-id (string-ascii 32)) (stability-rating uint))
  (let (
    (alert-id "CLI-ALERT")
    (severity (if (< stability-rating u40) u3 u2))
  )
    (map-set stability-alerts
      { alert-id: alert-id }
      {
        alert-category: "CLIMATE",
        affected-zone: pattern-id,
        severity: severity,
        parameter-value: stability-rating,
        threshold-breached: stability-threshold,
        triggered-at: stacks-block-height,
        mitigation-required: true
      }
    )
    (ok true)
  )
)

;; Trigger parameter threshold alerts
(define-private (trigger-parameter-alert (zone-id (string-ascii 32)) (param-type (string-ascii 16)) (value uint))
  (let (
    (alert-id "PAR-ALERT")
  )
    (map-set stability-alerts
      { alert-id: alert-id }
      {
        alert-category: param-type,
        affected-zone: zone-id,
        severity: u2,
        parameter-value: value,
        threshold-breached: u0,
        triggered-at: stacks-block-height,
        mitigation-required: false
      }
    )
    (ok true)
  )
)

;; Trigger critical stability alerts
(define-private (trigger-critical-stability-alert (stability-score uint))
  (let (
    (alert-id "STABILITY-CRIT")
  )
    (map-set stability-alerts
      { alert-id: alert-id }
      {
        alert-category: "CRITICAL",
        affected-zone: "ECOSYSTEM",
        severity: u3,
        parameter-value: stability-score,
        threshold-breached: u30,
        triggered-at: stacks-block-height,
        mitigation-required: true
      }
    )
    (ok true)
  )
)

;; Trigger moderate stability alerts
(define-private (trigger-moderate-stability-alert (stability-score uint))
  (let (
    (alert-id "STABILITY-MOD")
  )
    (map-set stability-alerts
      { alert-id: alert-id }
      {
        alert-category: "MODERATE",
        affected-zone: "ECOSYSTEM",
        severity: u2,
        parameter-value: stability-score,
        threshold-breached: u60,
        triggered-at: stacks-block-height,
        mitigation-required: false
      }
    )
    (ok true)
  )
)


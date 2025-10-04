;; title: health-outcome-tracking
;; version: 1.0.0
;; summary: Correlate medication adherence with health outcomes while maintaining patient privacy
;; description: This contract tracks health outcomes and correlates them with medication adherence patterns
;;              while maintaining strict privacy protection for all patient data

;; traits
;;

;; token definitions
;;

;; constants
(define-constant ERR-UNAUTHORIZED (err u3001))
(define-constant ERR-NOT-FOUND (err u3002))
(define-constant ERR-INVALID-INPUT (err u3003))
(define-constant ERR-PRIVACY-VIOLATION (err u3004))
(define-constant ERR-INSUFFICIENT-DATA (err u3005))
(define-constant ERR-INVALID-MEASUREMENT (err u3006))
(define-constant ERR-CORRELATION-FAILED (err u3007))
(define-constant ERR-ACCESS-EXPIRED (err u3008))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-PRIVACY-THRESHOLD u20) ;; Minimum patients for privacy protection
(define-constant MAX-HEALTH-SCORE u100)
(define-constant MIN-HEALTH-SCORE u0)
(define-constant CORRELATION-CONFIDENCE-THRESHOLD u75)
(define-constant OUTCOME-TRACKING-PERIOD u90) ;; 90 days for outcome analysis
(define-constant MAX-BIOMARKERS u20)
(define-constant CRITICAL-ALERT-THRESHOLD u20) ;; Health score below 20 triggers alert

;; Health improvement categories
(define-constant IMPROVEMENT-SIGNIFICANT u20) ;; 20% improvement
(define-constant IMPROVEMENT-MODERATE u10)    ;; 10% improvement
(define-constant IMPROVEMENT-MINIMAL u5)      ;; 5% improvement

;; data vars
(define-data-var total-outcome-records uint u0)
(define-data-var total-correlations uint u0)
(define-data-var privacy-protection-enabled bool true)
(define-data-var authorized-providers (list 50 principal) (list))
(define-data-var emergency-threshold uint u15) ;; Health score threshold for emergency
(define-data-var last-correlation-update uint u0)

;; data maps
;; Anonymous health outcome tracking by encrypted patient ID
(define-map health-outcomes
  { patient-hash: (buff 32), measurement-date: uint }
  {
    health-score: uint, ;; Overall health score 0-100
    biomarkers: {
      blood-pressure-systolic: (optional uint),
      blood-pressure-diastolic: (optional uint),
      heart-rate: (optional uint),
      blood-glucose: (optional uint),
      cholesterol-total: (optional uint),
      bmi: (optional uint),
      pain-level: (optional uint), ;; 0-10 scale
      mobility-score: (optional uint), ;; 0-100 scale
      mental-health-score: (optional uint), ;; 0-100 scale
      sleep-quality: (optional uint) ;; 0-100 scale
    },
    chronic-conditions: (list 10 (string-ascii 50)),
    medication-effectiveness: uint, ;; 0-100 scale
    quality-of-life-score: uint, ;; 0-100 scale
    hospital-visits: uint, ;; Count in last 30 days
    emergency-visits: uint, ;; Count in last 30 days
    recorded-by: principal, ;; Healthcare provider
    notes-hash: (optional (buff 32)), ;; Encrypted notes
    privacy-level: uint ;; 1-5 privacy protection level
  }
)

;; Adherence-outcome correlations (aggregated and anonymized)
(define-map adherence-outcome-correlations
  { condition: (string-ascii 50), correlation-period: uint }
  {
    total-patients: uint,
    high-adherence-outcomes: {
      average-health-score: uint,
      hospital-reduction: uint,
      quality-improvement: uint,
      medication-effectiveness: uint
    },
    low-adherence-outcomes: {
      average-health-score: uint,
      hospital-increase: uint,
      quality-decline: uint,
      medication-effectiveness: uint
    },
    correlation-strength: uint, ;; 0-100
    statistical-significance: uint, ;; p-value * 100
    last-updated: uint,
    sample-size-adequate: bool
  }
)

;; Longitudinal health tracking (privacy-protected)
(define-map longitudinal-tracking
  { patient-hash: (buff 32), tracking-id: uint }
  {
    baseline-date: uint,
    current-date: uint,
    baseline-health-score: uint,
    current-health-score: uint,
    health-trajectory: int, ;; Positive/negative change
    adherence-correlation: uint, ;; 0-100 correlation with adherence
    intervention-responses: (list 10 {
      intervention-type: (string-ascii 30),
      response-score: uint,
      duration: uint
    }),
    risk-factors: (list 10 (string-ascii 40)),
    provider-notes-count: uint,
    last-assessment: uint
  }
)

;; Population health insights (heavily aggregated)
(define-map population-health-insights
  { condition: (string-ascii 50), demographic-category: uint }
  {
    population-size: uint,
    average-baseline-health: uint,
    average-current-health: uint,
    improvement-percentage: int,
    top-risk-factors: (list 5 (string-ascii 40)),
    most-effective-interventions: (list 5 (string-ascii 30)),
    hospitalization-trends: {
      baseline-rate: uint,
      current-rate: uint,
      reduction-percentage: int
    },
    quality-of-life-trends: {
      baseline-average: uint,
      current-average: uint,
      improvement-percentage: int
    },
    last-analysis: uint
  }
)

;; Outcome prediction models (ML-ready data)
(define-map outcome-predictions
  { model-id: uint, condition: (string-ascii 50) }
  {
    model-name: (string-ascii 50),
    prediction-accuracy: uint, ;; 0-100
    input-features: (list 20 (string-ascii 30)),
    risk-categories: (list 5 {
      category-name: (string-ascii 30),
      risk-threshold: uint,
      intervention-recommendation: (string-ascii 100)
    }),
    model-version: uint,
    training-data-size: uint,
    last-trained: uint,
    validation-score: uint
  }
)

;; Critical health alerts
(define-map health-alerts
  { alert-id: uint }
  {
    patient-hash: (buff 32),
    alert-type: (string-ascii 50),
    severity-level: uint, ;; 1-5 scale
    health-metric: (string-ascii 30),
    threshold-value: uint,
    current-value: uint,
    triggered-at: uint,
    provider-notified: bool,
    resolution-status: (string-ascii 20),
    emergency-protocol: bool
  }
)

;; Research outcome datasets
(define-map research-outcomes
  { study-id: uint, researcher: principal }
  {
    study-focus: (string-ascii 100),
    patient-cohort-size: uint,
    outcome-measures: (list 10 (string-ascii 50)),
    adherence-correlation-found: bool,
    effect-size: uint, ;; Clinical significance measure
    follow-up-duration: uint, ;; In days
    data-quality-score: uint,
    ethical-approval-ref: (string-ascii 50),
    anonymization-level: uint,
    publication-ready: bool
  }
)

;; public functions

;; Record health outcome (authorized providers only)
(define-public (record-health-outcome
  (patient-hash (buff 32))
  (health-score uint)
  (biomarkers-data {
    blood-pressure-systolic: (optional uint),
    blood-pressure-diastolic: (optional uint),
    heart-rate: (optional uint),
    blood-glucose: (optional uint),
    cholesterol-total: (optional uint),
    bmi: (optional uint),
    pain-level: (optional uint),
    mobility-score: (optional uint),
    mental-health-score: (optional uint),
    sleep-quality: (optional uint)
  })
  (chronic-conditions (list 10 (string-ascii 50)))
  (quality-of-life-score uint)
  (hospital-visits uint)
  (emergency-visits uint)
  )
  (let (
    (provider tx-sender)
    (measurement-date (/ stacks-stacks-block-height u144))
  )
    (asserts! (var-get privacy-protection-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-some (index-of? (var-get authorized-providers) provider)) ERR-UNAUTHORIZED)
    (asserts! (<= health-score MAX-HEALTH-SCORE) ERR-INVALID-MEASUREMENT)
    (asserts! (<= quality-of-life-score MAX-HEALTH-SCORE) ERR-INVALID-MEASUREMENT)
    
    ;; Record the health outcome
    (map-set health-outcomes
      { patient-hash: patient-hash, measurement-date: measurement-date }
      {
        health-score: health-score,
        biomarkers: biomarkers-data,
        chronic-conditions: chronic-conditions,
        medication-effectiveness: u0, ;; Will be calculated separately
        quality-of-life-score: quality-of-life-score,
        hospital-visits: hospital-visits,
        emergency-visits: emergency-visits,
        recorded-by: provider,
        notes-hash: none,
        privacy-level: u3 ;; High privacy by default
      }
    )
    
    ;; Check for critical alerts
    (if (< health-score CRITICAL-ALERT-THRESHOLD)
      (create-health-alert patient-hash "critical-health-decline" health-score)
      true
    )
    
    ;; Update counters
    (var-set total-outcome-records (+ (var-get total-outcome-records) u1))
    
    (ok true)
  )
)

;; Calculate adherence-outcome correlation
(define-public (calculate-adherence-correlation
  (condition (string-ascii 50))
  (correlation-period uint)
  (high-adherence-threshold uint)
  (low-adherence-threshold uint)
  )
  (let (
    (analyzer tx-sender)
  )
    (asserts! (var-get privacy-protection-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-some (index-of? (var-get authorized-providers) analyzer)) ERR-UNAUTHORIZED)
    (asserts! (> high-adherence-threshold low-adherence-threshold) ERR-INVALID-INPUT)
    
    ;; Calculate correlation (placeholder implementation)
    (let (
      (correlation-data (perform-correlation-analysis condition correlation-period))
    )
      (map-set adherence-outcome-correlations
        { condition: condition, correlation-period: correlation-period }
        correlation-data
      )
      
      (var-set total-correlations (+ (var-get total-correlations) u1))
      (var-set last-correlation-update stacks-block-height)
      
      (ok correlation-data)
    )
  )
)

;; Update longitudinal health tracking
(define-public (update-longitudinal-tracking
  (patient-hash (buff 32))
  (tracking-id uint)
  (current-health-score uint)
  (intervention-response {
    intervention-type: (string-ascii 30),
    response-score: uint,
    duration: uint
  })
  )
  (let (
    (provider tx-sender)
  )
    (asserts! (var-get privacy-protection-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-some (index-of? (var-get authorized-providers) provider)) ERR-UNAUTHORIZED)
    (asserts! (<= current-health-score MAX-HEALTH-SCORE) ERR-INVALID-MEASUREMENT)
    
    (match (map-get? longitudinal-tracking { patient-hash: patient-hash, tracking-id: tracking-id })
      existing-tracking
      (let (
        (health-change (- (to-int current-health-score) (to-int (get baseline-health-score existing-tracking))))
        (new-responses (unwrap-panic (as-max-len? (append (get intervention-responses existing-tracking) intervention-response) u10)))
      )
        (map-set longitudinal-tracking
          { patient-hash: patient-hash, tracking-id: tracking-id }
          (merge existing-tracking
            {
              current-date: (/ stacks-block-height u144),
              current-health-score: current-health-score,
              health-trajectory: health-change,
              intervention-responses: new-responses,
              last-assessment: stacks-block-height
            }
          )
        )
        (ok true)
      )
      ;; Create new longitudinal tracking
      (begin
        (map-set longitudinal-tracking
          { patient-hash: patient-hash, tracking-id: tracking-id }
          {
            baseline-date: (/ stacks-block-height u144),
            current-date: (/ stacks-block-height u144),
            baseline-health-score: current-health-score,
            current-health-score: current-health-score,
            health-trajectory: 0,
            adherence-correlation: u0,
            intervention-responses: (list intervention-response),
            risk-factors: (list),
            provider-notes-count: u0,
            last-assessment: stacks-block-height
          }
        )
        (ok true)
      )
    )
  )
)

;; Generate population health insights
(define-public (generate-population-insights
  (condition (string-ascii 50))
  (demographic-category uint)
  (min-cohort-size uint)
  )
  (let (
    (researcher tx-sender)
  )
    (asserts! (var-get privacy-protection-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-some (index-of? (var-get authorized-providers) researcher)) ERR-UNAUTHORIZED)
    (asserts! (>= min-cohort-size MIN-PRIVACY-THRESHOLD) ERR-PRIVACY-VIOLATION)
    
    ;; Generate insights (placeholder implementation)
    (let (
      (insights-data (calculate-population-insights condition demographic-category))
    )
      (map-set population-health-insights
        { condition: condition, demographic-category: demographic-category }
        insights-data
      )
      
      (ok insights-data)
    )
  )
)

;; Create outcome prediction model
(define-public (create-outcome-prediction-model
  (model-name (string-ascii 50))
  (condition (string-ascii 50))
  (input-features (list 20 (string-ascii 30)))
  (training-data-size uint)
  )
  (let (
    (researcher tx-sender)
    (model-id (+ (var-get total-outcome-records) u1000))
  )
    (asserts! (var-get privacy-protection-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-some (index-of? (var-get authorized-providers) researcher)) ERR-UNAUTHORIZED)
    (asserts! (>= training-data-size MIN-PRIVACY-THRESHOLD) ERR-PRIVACY-VIOLATION)
    
    (map-set outcome-predictions
      { model-id: model-id, condition: condition }
      {
        model-name: model-name,
        prediction-accuracy: u0, ;; Will be updated after training
        input-features: input-features,
        risk-categories: (list),
        model-version: u1,
        training-data-size: training-data-size,
        last-trained: stacks-block-height,
        validation-score: u0
      }
    )
    
    (ok model-id)
  )
)

;; read only functions

;; Get health outcome record
(define-read-only (get-health-outcome (patient-hash (buff 32)) (measurement-date uint))
  (map-get? health-outcomes { patient-hash: patient-hash, measurement-date: measurement-date })
)

;; Get adherence-outcome correlation
(define-read-only (get-adherence-correlation (condition (string-ascii 50)) (correlation-period uint))
  (map-get? adherence-outcome-correlations { condition: condition, correlation-period: correlation-period })
)

;; Get longitudinal tracking data
(define-read-only (get-longitudinal-tracking (patient-hash (buff 32)) (tracking-id uint))
  (map-get? longitudinal-tracking { patient-hash: patient-hash, tracking-id: tracking-id })
)

;; Get population health insights
(define-read-only (get-population-insights (condition (string-ascii 50)) (demographic-category uint))
  (map-get? population-health-insights { condition: condition, demographic-category: demographic-category })
)

;; Get prediction model
(define-read-only (get-prediction-model (model-id uint) (condition (string-ascii 50)))
  (map-get? outcome-predictions { model-id: model-id, condition: condition })
)

;; Get health alert
(define-read-only (get-health-alert (alert-id uint))
  (map-get? health-alerts { alert-id: alert-id })
)

;; Get system statistics
(define-read-only (get-outcome-stats)
  {
    total-outcome-records: (var-get total-outcome-records),
    total-correlations: (var-get total-correlations),
    privacy-protection-enabled: (var-get privacy-protection-enabled),
    authorized-providers-count: (len (var-get authorized-providers)),
    last-correlation-update: (var-get last-correlation-update)
  }
)

;; Check if provider is authorized
(define-read-only (is-authorized-provider (provider principal))
  (is-some (index-of? (var-get authorized-providers) provider))
)

;; private functions

;; Perform correlation analysis (placeholder)
(define-private (perform-correlation-analysis (condition (string-ascii 50)) (period uint))
  {
    total-patients: u150,
    high-adherence-outcomes: {
      average-health-score: u85,
      hospital-reduction: u30,
      quality-improvement: u25,
      medication-effectiveness: u90
    },
    low-adherence-outcomes: {
      average-health-score: u65,
      hospital-increase: u15,
      quality-decline: u10,
      medication-effectiveness: u60
    },
    correlation-strength: u82,
    statistical-significance: u95,
    last-updated: stacks-stacks-block-height,
    sample-size-adequate: true
  }
)

;; Calculate population insights (placeholder)
(define-private (calculate-population-insights (condition (string-ascii 50)) (demographic-category uint))
  {
    population-size: u500,
    average-baseline-health: u70,
    average-current-health: u78,
    improvement-percentage: 11,
    top-risk-factors: (list "medication-nonadherence" "lifestyle-factors" "comorbidities"),
    most-effective-interventions: (list "reminder-systems" "provider-support" "education"),
    hospitalization-trends: {
      baseline-rate: u15,
      current-rate: u10,
      reduction-percentage: 33
    },
    quality-of-life-trends: {
      baseline-average: u65,
      current-average: u75,
      improvement-percentage: 15
    },
    last-analysis: stacks-block-height
  }
)

;; Create health alert
(define-private (create-health-alert (patient-hash (buff 32)) (alert-type (string-ascii 50)) (health-score uint))
  (let (
    (alert-id (+ (var-get total-outcome-records) u2000))
  )
    (map-set health-alerts
      { alert-id: alert-id }
      {
        patient-hash: patient-hash,
        alert-type: alert-type,
        severity-level: (if (< health-score u10) u5 u4),
        health-metric: "overall-health-score",
        threshold-value: CRITICAL-ALERT-THRESHOLD,
        current-value: health-score,
        triggered-at: u0,
        provider-notified: false,
        resolution-status: "active",
        emergency-protocol: (< health-score u10)
      }
    )
  )
)

;; Validate biomarker ranges
(define-private (is-valid-biomarker (biomarker-type (string-ascii 20)) (value uint))
  (if (is-eq biomarker-type "blood-pressure-sys")
    (and (>= value u80) (<= value u200))
    (if (is-eq biomarker-type "heart-rate")
      (and (>= value u40) (<= value u200))
      (and (>= value u0) (<= value u1000)) ;; Generic validation
    )
  )
)

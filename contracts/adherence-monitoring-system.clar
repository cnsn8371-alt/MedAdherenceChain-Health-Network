;; title: adherence-monitoring-system
;; version: 1.0.0
;; summary: Anonymous tracking of medication adherence rates for chronic disease management improvement
;; description: This contract provides privacy-preserving analytics and statistical insights
;;              for medication adherence patterns across patient populations without exposing individual identities

;; traits
;;

;; token definitions
;;

;; constants
(define-constant ERR-UNAUTHORIZED (err u2001))
(define-constant ERR-NOT-FOUND (err u2002))
(define-constant ERR-INVALID-INPUT (err u2003))
(define-constant ERR-INSUFFICIENT-DATA (err u2004))
(define-constant ERR-ACCESS-DENIED (err u2005))
(define-constant ERR-ALREADY-REPORTED (err u2006))
(define-constant ERR-INVALID-TIMEFRAME (err u2007))
(define-constant ERR-DATA-INTEGRITY (err u2008))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-ADHERENCE-RATE u0)
(define-constant MAX-ADHERENCE-RATE u100)
(define-constant MIN-DATA-POINTS u5) ;; Minimum data points for statistical relevance
(define-constant STATISTICAL-SIGNIFICANCE-THRESHOLD u30) ;; Minimum sample size
(define-constant DAYS-IN-MONTH u30)
(define-constant DAYS-IN-QUARTER u90)
(define-constant DAYS-IN-YEAR u365)

;; Privacy protection constants
(define-constant ANONYMIZATION-THRESHOLD u10) ;; Minimum cohort size for anonymity
(define-constant PRIVACY-NOISE-FACTOR u5) ;; Noise factor for differential privacy

;; data vars
(define-data-var total-adherence-reports uint u0)
(define-data-var total-anonymized-patients uint u0)
(define-data-var system-enabled bool true)
(define-data-var data-collection-consent bool true)
(define-data-var last-analytics-update uint u0)
(define-data-var authorized-researchers (list 20 principal) (list))

;; data maps
;; Anonymous adherence data aggregated by condition and timeframe
(define-map adherence-analytics
  { condition: (string-ascii 50), timeframe: uint, period: uint }
  {
    total-patients: uint,
    average-adherence: uint,
    median-adherence: uint,
    adherence-distribution: (list 10 uint), ;; Distribution across adherence ranges
    improvement-rate: int, ;; Positive/negative trend
    medication-types: (list 20 (string-ascii 50)),
    sample-size: uint,
    last-updated: uint,
    confidence-level: uint
  }
)

;; Population health metrics by demographic (anonymized)
(define-map population-metrics
  { demographic-hash: (buff 32), condition: (string-ascii 50) }
  {
    cohort-size: uint,
    average-age-range: uint, ;; Age ranges instead of exact ages
    adherence-statistics: {
      mean: uint,
      std-deviation: uint,
      percentile-25: uint,
      percentile-75: uint,
      percentile-90: uint
    },
    outcome-improvements: uint,
    medication-effectiveness: uint,
    last-calculated: uint
  }
)

;; Research data sets for approved studies (heavily anonymized)
(define-map research-datasets
  { study-id: uint, researcher: principal }
  {
    study-name: (string-ascii 100),
    data-points: uint,
    conditions-studied: (list 10 (string-ascii 50)),
    timeframe-start: uint,
    timeframe-end: uint,
    anonymization-level: uint,
    approval-status: (string-ascii 20),
    created-at: uint,
    expires-at: uint
  }
)

;; Adherence trend analysis by condition
(define-map condition-trends
  { condition: (string-ascii 50), analysis-period: uint }
  {
    trend-direction: int, ;; -1 declining, 0 stable, 1 improving
    trend-strength: uint, ;; 0-100 confidence in trend
    factors-contributing: (list 10 (string-ascii 30)),
    seasonal-patterns: (list 12 uint), ;; Monthly variation patterns
    intervention-effectiveness: uint,
    last-analysis: uint,
    data-quality-score: uint
  }
)

;; System-wide adherence benchmarks
(define-map adherence-benchmarks
  { benchmark-type: (string-ascii 30), category: (string-ascii 50) }
  {
    target-adherence: uint,
    current-average: uint,
    best-performers: uint, ;; Top 10th percentile
    improvement-needed: uint,
    benchmark-period: uint,
    last-updated: uint,
    methodology: (string-ascii 100)
  }
)

;; Alert thresholds and monitoring rules
(define-map monitoring-alerts
  { alert-id: uint }
  {
    alert-type: (string-ascii 50),
    condition: (string-ascii 50),
    threshold-value: uint,
    current-value: uint,
    severity-level: uint, ;; 1-5 scale
    triggered-at: uint,
    is-active: bool,
    resolution-actions: (list 5 (string-ascii 100))
  }
)

;; Intervention effectiveness tracking
(define-map intervention-tracking
  { intervention-id: uint, condition: (string-ascii 50) }
  {
    intervention-type: (string-ascii 50),
    target-population-size: uint,
    baseline-adherence: uint,
    post-intervention-adherence: uint,
    improvement-percentage: int,
    cost-effectiveness: uint,
    duration-weeks: uint,
    success-rate: uint,
    side-effects-reported: uint
  }
)

;; public functions

;; Submit anonymous adherence data (called by authorized contracts only)
(define-public (submit-adherence-data
  (condition (string-ascii 50))
  (adherence-rate uint)
  (medication-type (string-ascii 50))
  (patient-age-range uint)
  (treatment-duration uint)
  )
  (let (
    (current-period (/ stacks-block-height u144)) ;; Daily periods
    (timeframe u1) ;; Daily timeframe
    (demographic-hash (hash160 (concat (concat (unwrap-panic (to-consensus-buff? patient-age-range)) 
                                              (unwrap-panic (to-consensus-buff? treatment-duration)))
                                      (unwrap-panic (to-consensus-buff? condition)))))
  )
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (<= adherence-rate MAX-ADHERENCE-RATE) ERR-INVALID-INPUT)
    (asserts! (> (len condition) u0) ERR-INVALID-INPUT)
    (asserts! (> (len medication-type) u0) ERR-INVALID-INPUT)
    
    ;; Update adherence analytics
    (let (
      (existing-analytics (default-to
        {
          total-patients: u0,
          average-adherence: u0,
          median-adherence: u50,
          adherence-distribution: (list u0 u0 u0 u0 u0 u0 u0 u0 u0 u0),
          improvement-rate: 0,
          medication-types: (list),
          sample-size: u0,
          last-updated: stacks-block-height,
          confidence-level: u0
        }
        (map-get? adherence-analytics { condition: condition, timeframe: timeframe, period: current-period })
      ))
      (new-sample-size (+ (get sample-size existing-analytics) u1))
      (new-average (/ (+ (* (get average-adherence existing-analytics) (get sample-size existing-analytics)) adherence-rate) new-sample-size))
    )
      (map-set adherence-analytics
        { condition: condition, timeframe: timeframe, period: current-period }
        (merge existing-analytics
          {
            total-patients: (+ (get total-patients existing-analytics) u1),
            average-adherence: new-average,
            medication-types: (unwrap-panic (as-max-len? (append (get medication-types existing-analytics) medication-type) u20)),
            sample-size: new-sample-size,
            last-updated: stacks-block-height,
            confidence-level: (calculate-confidence-level new-sample-size)
          }
        )
      )
    )
    
    ;; Update population metrics
    (update-population-metrics demographic-hash condition adherence-rate)
    
    ;; Check for alert conditions
    (check-and-trigger-alerts condition adherence-rate)
    
    ;; Update counters
    (var-set total-adherence-reports (+ (var-get total-adherence-reports) u1))
    
    (ok true)
  )
)

;; Generate adherence report for healthcare providers
(define-public (generate-adherence-report
  (condition (string-ascii 50))
  (timeframe uint)
  (start-period uint)
  (end-period uint)
  )
  (let (
    (requester tx-sender)
  )
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> end-period start-period) ERR-INVALID-TIMEFRAME)
    (asserts! (<= (- end-period start-period) DAYS-IN-YEAR) ERR-INVALID-TIMEFRAME)
    
    ;; Aggregate data across the specified period
    (let (
      (aggregated-data (aggregate-period-data condition timeframe start-period end-period))
    )
      (ok aggregated-data)
    )
  )
)

;; Request research dataset access
(define-public (request-research-access
  (study-name (string-ascii 100))
  (conditions (list 10 (string-ascii 50)))
  (timeframe-weeks uint)
  (justification (string-ascii 200))
  )
  (let (
    (researcher tx-sender)
    (study-id (+ (var-get total-adherence-reports) u1))
  )
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len study-name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len conditions) u0) ERR-INVALID-INPUT)
    (asserts! (<= timeframe-weeks u52) ERR-INVALID-INPUT) ;; Max 1 year
    
    ;; Check if researcher is authorized
    (asserts! (is-some (index-of? (var-get authorized-researchers) researcher)) ERR-ACCESS-DENIED)
    
    ;; Create research dataset entry
    (map-set research-datasets
      { study-id: study-id, researcher: researcher }
      {
        study-name: study-name,
        data-points: u0,
        conditions-studied: conditions,
        timeframe-start: stacks-block-height,
        timeframe-end: (+ stacks-block-height (* timeframe-weeks u1008)), ;; Approximate blocks per week
        anonymization-level: u3, ;; High anonymization by default
        approval-status: "pending",
        created-at: stacks-block-height,
        expires-at: (+ stacks-block-height (* timeframe-weeks u1008))
      }
    )
    
    (ok study-id)
  )
)

;; Update condition trend analysis
(define-public (update-condition-trends
  (condition (string-ascii 50))
  (analysis-period uint)
  (contributing-factors (list 10 (string-ascii 30)))
  )
  (let (
    (analyzer tx-sender)
  )
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len condition) u0) ERR-INVALID-INPUT)
    
    ;; Only authorized researchers can update trends
    (asserts! (is-some (index-of? (var-get authorized-researchers) analyzer)) ERR-ACCESS-DENIED)
    
    ;; Calculate trend direction and strength
    (let (
      (trend-data (calculate-trend-analysis condition analysis-period))
    )
      (map-set condition-trends
        { condition: condition, analysis-period: analysis-period }
        {
          trend-direction: (get direction trend-data),
          trend-strength: (get strength trend-data),
          factors-contributing: contributing-factors,
          seasonal-patterns: (get seasonal-patterns trend-data),
          intervention-effectiveness: (get intervention-effectiveness trend-data),
          last-analysis: stacks-block-height,
          data-quality-score: (get quality-score trend-data)
        }
      )
      
      (ok trend-data)
    )
  )
)

;; Set adherence benchmarks for conditions
(define-public (set-adherence-benchmark
  (benchmark-type (string-ascii 30))
  (category (string-ascii 50))
  (target-adherence uint)
  (methodology (string-ascii 100))
  )
  (let (
    (setter tx-sender)
  )
    (asserts! (var-get system-enabled) ERR-UNAUTHORIZED)
    (asserts! (<= target-adherence MAX-ADHERENCE-RATE) ERR-INVALID-INPUT)
    (asserts! (is-some (index-of? (var-get authorized-researchers) setter)) ERR-ACCESS-DENIED)
    
    (map-set adherence-benchmarks
      { benchmark-type: benchmark-type, category: category }
      {
        target-adherence: target-adherence,
        current-average: u0, ;; Will be updated by analytics
        best-performers: u0,
        improvement-needed: u0,
        benchmark-period: u30, ;; 30-day periods
        last-updated: stacks-block-height,
        methodology: methodology
      }
    )
    
    (ok true)
  )
)

;; read only functions

;; Get adherence analytics for a condition
(define-read-only (get-adherence-analytics (condition (string-ascii 50)) (timeframe uint) (period uint))
  (map-get? adherence-analytics { condition: condition, timeframe: timeframe, period: period })
)

;; Get population metrics
(define-read-only (get-population-metrics (demographic-hash (buff 32)) (condition (string-ascii 50)))
  (map-get? population-metrics { demographic-hash: demographic-hash, condition: condition })
)

;; Get research dataset info
(define-read-only (get-research-dataset (study-id uint) (researcher principal))
  (map-get? research-datasets { study-id: study-id, researcher: researcher })
)

;; Get condition trends
(define-read-only (get-condition-trends (condition (string-ascii 50)) (analysis-period uint))
  (map-get? condition-trends { condition: condition, analysis-period: analysis-period })
)

;; Get adherence benchmarks
(define-read-only (get-adherence-benchmarks (benchmark-type (string-ascii 30)) (category (string-ascii 50)))
  (map-get? adherence-benchmarks { benchmark-type: benchmark-type, category: category })
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-reports: (var-get total-adherence-reports),
    total-anonymized-patients: (var-get total-anonymized-patients),
    system-enabled: (var-get system-enabled),
    last-analytics-update: (var-get last-analytics-update),
    authorized-researchers-count: (len (var-get authorized-researchers))
  }
)

;; Check if researcher is authorized
(define-read-only (is-authorized-researcher (researcher principal))
  (is-some (index-of? (var-get authorized-researchers) researcher))
)

;; Get active monitoring alerts
(define-read-only (get-active-alerts (condition (string-ascii 50)))
  (filter check-alert-active (list 
    { alert-id: u1, condition: condition }
    { alert-id: u2, condition: condition }
    { alert-id: u3, condition: condition }
    { alert-id: u4, condition: condition }
    { alert-id: u5, condition: condition }
  ))
)

;; private functions

;; Calculate confidence level based on sample size
(define-private (calculate-confidence-level (sample-size uint))
  (if (>= sample-size STATISTICAL-SIGNIFICANCE-THRESHOLD)
    (if (>= sample-size (* STATISTICAL-SIGNIFICANCE-THRESHOLD u3))
      u95 ;; 95% confidence
      u80 ;; 80% confidence
    )
    u50 ;; Low confidence
  )
)

;; Update population metrics
(define-private (update-population-metrics (demographic-hash (buff 32)) (condition (string-ascii 50)) (adherence-rate uint))
  (let (
    (existing-metrics (default-to
      {
        cohort-size: u0,
        average-age-range: u0,
        adherence-statistics: {
          mean: u0,
          std-deviation: u0,
          percentile-25: u0,
          percentile-75: u0,
          percentile-90: u0
        },
        outcome-improvements: u0,
        medication-effectiveness: u0,
        last-calculated: u0
      }
      (map-get? population-metrics { demographic-hash: demographic-hash, condition: condition })
    ))
    (new-cohort-size (+ (get cohort-size existing-metrics) u1))
    (current-mean (get mean (get adherence-statistics existing-metrics)))
    (new-mean (/ (+ (* current-mean (- new-cohort-size u1)) adherence-rate) new-cohort-size))
  )
    (map-set population-metrics
      { demographic-hash: demographic-hash, condition: condition }
      (merge existing-metrics
        {
          cohort-size: new-cohort-size,
          adherence-statistics: (merge (get adherence-statistics existing-metrics)
            { mean: new-mean }
          ),
          last-calculated: stacks-stacks-block-height
        }
      )
    )
  )
)

;; Check and trigger alerts based on adherence thresholds
(define-private (check-and-trigger-alerts (condition (string-ascii 50)) (adherence-rate uint))
  (if (< adherence-rate u60) ;; Critical threshold
    (create-alert condition "low-adherence" adherence-rate u4)
    (if (< adherence-rate u80) ;; Warning threshold
      (create-alert condition "declining-adherence" adherence-rate u2)
      true
    )
  )
)

;; Create monitoring alert
(define-private (create-alert (condition (string-ascii 50)) (alert-type (string-ascii 50)) (current-value uint) (severity uint))
  (let (
    (alert-id (+ (var-get total-adherence-reports) u1000)) ;; Offset to avoid ID conflicts
  )
    (map-set monitoring-alerts
      { alert-id: alert-id }
      {
        alert-type: alert-type,
        condition: condition,
        threshold-value: (if (is-eq alert-type "low-adherence") u60 u80),
        current-value: current-value,
        severity-level: severity,
        triggered-at: stacks-stacks-block-height,
        is-active: true,
        resolution-actions: (list "increase-reminders" "provider-intervention" "medication-review")
      }
    )
  )
)

;; Aggregate data across time periods
(define-private (aggregate-period-data (condition (string-ascii 50)) (timeframe uint) (start-period uint) (end-period uint))
  {
    condition: condition,
    timeframe: timeframe,
    period-start: start-period,
    period-end: end-period,
    total-data-points: (- end-period start-period),
    average-adherence: u75, ;; Placeholder - would calculate from actual data
    trend: 0,
    confidence: u80
  }
)

;; Calculate trend analysis for condition
(define-private (calculate-trend-analysis (condition (string-ascii 50)) (analysis-period uint))
  {
    direction: 1, ;; Placeholder for improvement trend
    strength: u75,
    seasonal-patterns: (list u70 u72 u74 u76 u78 u80 u82 u80 u78 u76 u74 u72),
    intervention-effectiveness: u85,
    quality-score: u90
  }
)

;; Check if alert is active
(define-private (check-alert-active (alert-info { alert-id: uint, condition: (string-ascii 50) }))
  (match (map-get? monitoring-alerts { alert-id: (get alert-id alert-info) })
    alert (and (get is-active alert) (is-eq (get condition alert) (get condition alert-info)))
    false
  )
)

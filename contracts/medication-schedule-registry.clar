;; title: medication-schedule-registry
;; version: 1.0.0
;; summary: Private medication schedules with automated reminders and adherence tracking for patients
;; description: This contract manages medication schedules with privacy protection, 
;;              automated reminder systems, and comprehensive adherence tracking for chronic disease management

;; traits
;;

;; token definitions
;;

;; constants
(define-constant ERR-UNAUTHORIZED (err u1001))
(define-constant ERR-NOT-FOUND (err u1002))
(define-constant ERR-INVALID-INPUT (err u1003))
(define-constant ERR-ALREADY-EXISTS (err u1004))
(define-constant ERR-INSUFFICIENT-BALANCE (err u1005))
(define-constant ERR-MEDICATION-EXPIRED (err u1006))
(define-constant ERR-INVALID-TIME (err u1007))
(define-constant ERR-SCHEDULE-CONFLICT (err u1008))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-MEDICATIONS u50)
(define-constant MAX-REMINDERS-PER-DAY u24)
(define-constant SECONDS-PER-DAY u86400)
(define-constant ADHERENCE-THRESHOLD u80) ;; 80% adherence rate threshold

;; data vars
(define-data-var total-schedules uint u0)
(define-data-var total-medications uint u0)
(define-data-var contract-paused bool false)
(define-data-var emergency-contact principal tx-sender)

;; data maps
;; Patient medication schedules - indexed by patient and medication ID
(define-map medication-schedules
  { patient: principal, medication-id: uint }
  {
    medication-name: (string-ascii 100),
    dosage: (string-ascii 50),
    frequency: uint, ;; times per day
    start-date: uint, ;; block height
    end-date: uint, ;; block height
    reminder-times: (list 24 uint), ;; times in minutes from midnight
    is-active: bool,
    adherence-rate: uint, ;; percentage 0-100
    total-doses: uint,
    taken-doses: uint,
    missed-doses: uint,
    created-at: uint
  }
)

;; Daily medication tracking
(define-map daily-medication-log
  { patient: principal, medication-id: uint, date: uint }
  {
    scheduled-times: (list 24 uint),
    taken-times: (list 24 uint),
    missed-count: uint,
    taken-count: uint,
    adherence-percentage: uint,
    notes: (string-ascii 200)
  }
)

;; Patient profile information
(define-map patient-profiles
  { patient: principal }
  {
    total-medications: uint,
    overall-adherence: uint,
    streak-days: uint,
    last-activity: uint,
    privacy-settings: uint, ;; bitfield for privacy preferences
    notification-preferences: uint,
    emergency-contact: (optional principal),
    chronic-conditions: (list 10 (string-ascii 50))
  }
)

;; Medication reminders queue
(define-map medication-reminders
  { reminder-id: uint }
  {
    patient: principal,
    medication-id: uint,
    reminder-time: uint,
    is-sent: bool,
    is-acknowledged: bool,
    created-at: uint,
    reminder-type: (string-ascii 20)
  }
)

;; Healthcare provider access permissions
(define-map provider-access
  { patient: principal, provider: principal }
  {
    access-level: uint, ;; 0=none, 1=read, 2=write, 3=full
    granted-at: uint,
    expires-at: uint,
    permissions: (list 10 (string-ascii 30))
  }
)

;; Adherence statistics for analytics
(define-map adherence-statistics
  { patient: principal, period: uint }
  {
    total-medications: uint,
    average-adherence: uint,
    best-medication: uint,
    worst-medication: uint,
    improvement-trend: int, ;; positive for improvement, negative for decline
    last-calculated: uint
  }
)

;; public functions

;; Create a new medication schedule for a patient
(define-public (create-medication-schedule
  (medication-name (string-ascii 100))
  (dosage (string-ascii 50))
  (frequency uint)
  (start-date uint)
  (end-date uint)
  (reminder-times (list 24 uint))
  )
  (let (
    (patient tx-sender)
    (medication-id (+ (var-get total-medications) u1))
    (current-stacks-block-height u0)
  )
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    (asserts! (> (len medication-name) u0) ERR-INVALID-INPUT)
    (asserts! (and (>= frequency u1) (<= frequency u24)) ERR-INVALID-INPUT)
    (asserts! (> end-date start-date) ERR-INVALID-TIME)
    (asserts! (<= (len reminder-times) frequency) ERR-INVALID-INPUT)
    
    ;; Check if patient doesn't exceed max medications
    (match (map-get? patient-profiles { patient: patient })
      profile (asserts! (< (get total-medications profile) MAX-MEDICATIONS) ERR-INVALID-INPUT)
      true
    )
    
    ;; Create the medication schedule
    (map-set medication-schedules
      { patient: patient, medication-id: medication-id }
      {
        medication-name: medication-name,
        dosage: dosage,
        frequency: frequency,
        start-date: start-date,
        end-date: end-date,
        reminder-times: reminder-times,
        is-active: true,
        adherence-rate: u100, ;; Start with 100% as baseline
        total-doses: u0,
        taken-doses: u0,
        missed-doses: u0,
        created-at: current-stacks-block-height
      }
    )
    
    ;; Update patient profile
    (map-set patient-profiles
      { patient: patient }
      (merge
        (default-to
          {
            total-medications: u0,
            overall-adherence: u100,
            streak-days: u0,
            last-activity: current-stacks-block-height,
            privacy-settings: u7, ;; Default privacy settings
            notification-preferences: u15, ;; All notifications enabled
            emergency-contact: none,
            chronic-conditions: (list)
          }
          (map-get? patient-profiles { patient: patient })
        )
        { 
          total-medications: (+ (get total-medications 
            (default-to { total-medications: u0 } (map-get? patient-profiles { patient: patient }))) u1),
          last-activity: current-stacks-block-height
        }
      )
    )
    
    ;; Update counters
    (var-set total-medications medication-id)
    (var-set total-schedules (+ (var-get total-schedules) u1))
    
    (ok medication-id)
  )
)

;; Record medication taken
(define-public (record-medication-taken
  (medication-id uint)
  (taken-time uint)
  (notes (string-ascii 200))
  )
  (let (
    (patient tx-sender)
    (current-date (/ stacks-stacks-block-height u144)) ;; Approximate days since genesis
  )
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    
    (match (map-get? medication-schedules { patient: patient, medication-id: medication-id })
      schedule
      (begin
        (asserts! (get is-active schedule) ERR-NOT-FOUND)
        (asserts! (>= stacks-block-height (get start-date schedule)) ERR-INVALID-TIME)
        (asserts! (<= stacks-block-height (get end-date schedule)) ERR-MEDICATION-EXPIRED)
        
        ;; Update daily log
        (let (
          (daily-log (default-to
            {
              scheduled-times: (get reminder-times schedule),
              taken-times: (list),
              missed-count: u0,
              taken-count: u0,
              adherence-percentage: u0,
              notes: ""
            }
            (map-get? daily-medication-log { patient: patient, medication-id: medication-id, date: current-date })
          ))
        )
          (map-set daily-medication-log
            { patient: patient, medication-id: medication-id, date: current-date }
            (merge daily-log
              {
                taken-times: (unwrap-panic (as-max-len? (append (get taken-times daily-log) taken-time) u24)),
                taken-count: (+ (get taken-count daily-log) u1),
                notes: notes
              }
            )
          )
        )
        
        ;; Update medication schedule stats
        (map-set medication-schedules
          { patient: patient, medication-id: medication-id }
          (merge schedule
            {
              taken-doses: (+ (get taken-doses schedule) u1),
              total-doses: (+ (get total-doses schedule) u1),
              adherence-rate: (calculate-adherence-rate (+ (get taken-doses schedule) u1) (+ (get total-doses schedule) u1))
            }
          )
        )
        
        ;; Update patient profile last activity
        (update-patient-activity patient)
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Record missed medication
(define-public (record-missed-medication
  (medication-id uint)
  (missed-time uint)
  )
  (let (
    (patient tx-sender)
    (current-date (/ stacks-block-height u144))
  )
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    
    (match (map-get? medication-schedules { patient: patient, medication-id: medication-id })
      schedule
      (begin
        (asserts! (get is-active schedule) ERR-NOT-FOUND)
        
        ;; Update daily log
        (let (
          (daily-log (default-to
            {
              scheduled-times: (get reminder-times schedule),
              taken-times: (list),
              missed-count: u0,
              taken-count: u0,
              adherence-percentage: u0,
              notes: ""
            }
            (map-get? daily-medication-log { patient: patient, medication-id: medication-id, date: current-date })
          ))
        )
          (map-set daily-medication-log
            { patient: patient, medication-id: medication-id, date: current-date }
            (merge daily-log
              {
                missed-count: (+ (get missed-count daily-log) u1)
              }
            )
          )
        )
        
        ;; Update medication schedule stats
        (map-set medication-schedules
          { patient: patient, medication-id: medication-id }
          (merge schedule
            {
              missed-doses: (+ (get missed-doses schedule) u1),
              total-doses: (+ (get total-doses schedule) u1),
              adherence-rate: (calculate-adherence-rate (get taken-doses schedule) (+ (get total-doses schedule) u1))
            }
          )
        )
        
        (update-patient-activity patient)
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Update medication schedule
(define-public (update-medication-schedule
  (medication-id uint)
  (new-frequency uint)
  (new-reminder-times (list 24 uint))
  (new-end-date uint)
  )
  (let (
    (patient tx-sender)
  )
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    (asserts! (and (>= new-frequency u1) (<= new-frequency u24)) ERR-INVALID-INPUT)
    
    (match (map-get? medication-schedules { patient: patient, medication-id: medication-id })
      schedule
      (begin
        (asserts! (get is-active schedule) ERR-NOT-FOUND)
        (asserts! (> new-end-date stacks-block-height) ERR-INVALID-TIME)
        
        (map-set medication-schedules
          { patient: patient, medication-id: medication-id }
          (merge schedule
            {
              frequency: new-frequency,
              reminder-times: new-reminder-times,
              end-date: new-end-date
            }
          )
        )
        
        (update-patient-activity patient)
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Grant provider access
(define-public (grant-provider-access
  (provider principal)
  (access-level uint)
  (duration uint)
  (permissions (list 10 (string-ascii 30)))
  )
  (let (
    (patient tx-sender)
    (expires-at (+ stacks-block-height duration))
  )
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    (asserts! (<= access-level u3) ERR-INVALID-INPUT)
    (asserts! (> duration u0) ERR-INVALID-INPUT)
    
    (map-set provider-access
      { patient: patient, provider: provider }
      {
        access-level: access-level,
        granted-at: stacks-block-height,
        expires-at: expires-at,
        permissions: permissions
      }
    )
    
    (ok true)
  )
)

;; Deactivate medication schedule
(define-public (deactivate-medication (medication-id uint))
  (let (
    (patient tx-sender)
  )
    (asserts! (not (var-get contract-paused)) ERR-UNAUTHORIZED)
    
    (match (map-get? medication-schedules { patient: patient, medication-id: medication-id })
      schedule
      (begin
        (map-set medication-schedules
          { patient: patient, medication-id: medication-id }
          (merge schedule { is-active: false })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; read only functions

;; Get medication schedule
(define-read-only (get-medication-schedule (patient principal) (medication-id uint))
  (map-get? medication-schedules { patient: patient, medication-id: medication-id })
)

;; Get patient profile
(define-read-only (get-patient-profile (patient principal))
  (map-get? patient-profiles { patient: patient })
)

;; Get daily medication log
(define-read-only (get-daily-log (patient principal) (medication-id uint) (date uint))
  (map-get? daily-medication-log { patient: patient, medication-id: medication-id, date: date })
)

;; Get provider access level
(define-read-only (get-provider-access (patient principal) (provider principal))
  (map-get? provider-access { patient: patient, provider: provider })
)

;; Check if provider has access
(define-read-only (has-provider-access (patient principal) (provider principal) (required-level uint))
  (match (map-get? provider-access { patient: patient, provider: provider })
    access
    (and 
      (>= (get access-level access) required-level)
      (< stacks-block-height (get expires-at access))
    )
    false
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-schedules: (var-get total-schedules),
    total-medications: (var-get total-medications),
    contract-paused: (var-get contract-paused)
  }
)

;; Calculate adherence rate for a patient
(define-read-only (calculate-patient-adherence (patient principal))
  (match (map-get? patient-profiles { patient: patient })
    profile (ok (get overall-adherence profile))
    ERR-NOT-FOUND
  )
)

;; private functions

;; Calculate adherence rate percentage
(define-private (calculate-adherence-rate (taken uint) (total uint))
  (if (is-eq total u0)
    u100
    (/ (* taken u100) total)
  )
)

;; Update patient last activity
(define-private (update-patient-activity (patient principal))
  (match (map-get? patient-profiles { patient: patient })
    profile
    (map-set patient-profiles
      { patient: patient }
      (merge profile { last-activity: stacks-stacks-block-height })
    )
    true
  )
)

;; Validate reminder time format
(define-private (is-valid-time (time uint))
  (and (>= time u0) (< time u1440)) ;; 0-1439 minutes in a day
)

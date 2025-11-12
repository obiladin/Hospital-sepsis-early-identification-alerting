;; Sepsis Screening Coordinator - Hospital Patient Safety Platform
;; Screen patient data, identify sepsis indicators, trigger clinical alerts, coordinate treatment bundles, and track outcomes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-invalid-input (err u104))
(define-constant err-alert-already-acknowledged (err u105))
(define-constant err-bundle-already-initiated (err u106))

;; Risk Score Thresholds
(define-constant low-risk-threshold u2)
(define-constant moderate-risk-threshold u4)
(define-constant high-risk-threshold u6)

;; Data Variables
(define-data-var screening-counter uint u0)
(define-data-var alert-counter uint u0)
(define-data-var bundle-counter uint u0)
(define-data-var intervention-counter uint u0)
(define-data-var outcome-counter uint u0)

;; Data Maps

;; Authorized Clinical Personnel
(define-map authorized-personnel
  principal
  {
    role: (string-ascii 50), ;; "nurse", "physician", "rapid-response", "pharmacist"
    active: bool,
    department: (string-ascii 100),
    authorized-by: principal,
    authorization-date: uint
  }
)

;; Sepsis Screening Records
(define-map screening-records
  uint ;; screening-id
  {
    patient-id: (string-ascii 50), ;; de-identified
    encounter-id: (string-ascii 50),
    screening-date: uint,
    screened-by: principal,
    
    ;; SIRS Criteria (2+ indicates SIRS)
    temperature-abnormal: bool, ;; <36C or >38C
    heart-rate-elevated: bool, ;; >90 bpm
    respiratory-rate-elevated: bool, ;; >20/min
    wbc-abnormal: bool, ;; <4k or >12k
    
    ;; qSOFA Score (2+ indicates high mortality risk)
    altered-mental-status: bool,
    systolic-bp-low: bool, ;; <=100 mmHg
    respiratory-rate-high: bool, ;; >=22/min
    
    ;; Labs
    lactate-level: uint, ;; in mmol/L * 10 (e.g., 25 = 2.5 mmol/L)
    blood-cultures-ordered: bool,
    
    ;; Risk Assessment
    risk-score: uint, ;; 0-10 scale
    risk-level: (string-ascii 20), ;; "low", "moderate", "high", "severe"
    sepsis-suspected: bool,
    alert-triggered: bool,
    notes: (string-ascii 500)
  }
)

;; Clinical Alerts
(define-map alert-records
  uint ;; alert-id
  {
    screening-id: uint,
    patient-id: (string-ascii 50),
    alert-date: uint,
    alert-type: (string-ascii 50), ;; "sepsis-alert", "severe-sepsis", "septic-shock"
    severity: (string-ascii 20), ;; "moderate", "high", "critical"
    triggered-by: principal,
    
    ;; Response Tracking
    acknowledged: bool,
    acknowledged-by: (optional principal),
    acknowledgment-time: (optional uint),
    response-time-minutes: (optional uint),
    
    escalated: bool,
    escalation-notes: (string-ascii 500)
  }
)

;; Treatment Bundle Tracking
(define-map bundle-records
  uint ;; bundle-id
  {
    alert-id: uint,
    patient-id: (string-ascii 50),
    bundle-initiated: uint,
    initiated-by: principal,
    
    ;; 3-Hour Bundle
    blood-cultures-drawn: bool,
    blood-cultures-time: (optional uint),
    lactate-measured: bool,
    lactate-time: (optional uint),
    broad-spectrum-antibiotics-given: bool,
    antibiotics-time: (optional uint),
    fluid-bolus-started: bool,
    fluid-bolus-time: (optional uint),
    
    ;; 6-Hour Bundle
    vasopressors-initiated: bool,
    vasopressors-time: (optional uint),
    repeat-lactate-measured: bool,
    repeat-lactate-time: (optional uint),
    reassessment-completed: bool,
    reassessment-time: (optional uint),
    
    ;; Compliance
    three-hour-bundle-complete: bool,
    six-hour-bundle-complete: bool,
    bundle-compliance-percentage: uint,
    notes: (string-ascii 500)
  }
)

;; Interventions
(define-map intervention-records
  uint ;; intervention-id
  {
    bundle-id: uint,
    patient-id: (string-ascii 50),
    intervention-date: uint,
    intervention-type: (string-ascii 100),
    performed-by: principal,
    details: (string-ascii 500)
  }
)

;; Outcome Tracking
(define-map outcome-records
  uint ;; outcome-id
  {
    patient-id: (string-ascii 50),
    screening-id: uint,
    alert-id: uint,
    
    ;; Outcomes
    icu-admission: bool,
    icu-admission-time: (optional uint),
    mechanical-ventilation: bool,
    renal-replacement-therapy: bool,
    
    ;; Disposition
    discharged: bool,
    discharge-date: (optional uint),
    length-of-stay-hours: uint,
    mortality: bool,
    mortality-date: (optional uint),
    readmitted-30-days: bool,
    
    ;; Quality Metrics
    time-to-antibiotics-minutes: uint,
    bundle-compliance: uint, ;; percentage
    outcome-notes: (string-ascii 500)
  }
)

;; Private Functions

(define-private (is-authorized (user principal))
  (match (map-get? authorized-personnel user)
    personnel (get active personnel)
    false
  )
)

(define-private (is-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (get-current-time)
  block-height
)

(define-private (calculate-risk-score
  (temp-abnormal bool) (hr-elevated bool) (rr-elevated bool) (wbc-abnormal bool)
  (altered-mental bool) (bp-low bool) (rr-high bool) (lactate uint)
)
  (let
    (
      (sirs-score (+ (if temp-abnormal u1 u0)
                     (+ (if hr-elevated u1 u0)
                        (+ (if rr-elevated u1 u0)
                           (if wbc-abnormal u1 u0)))))
      (qsofa-score (+ (if altered-mental u1 u0)
                      (+ (if bp-low u1 u0)
                         (if rr-high u1 u0))))
      (lactate-points (if (>= lactate u20) u2 (if (>= lactate u10) u1 u0)))
    )
    (+ sirs-score (+ qsofa-score lactate-points))
  )
)

(define-private (determine-risk-level (risk-score uint))
  (if (>= risk-score high-risk-threshold)
    "high"
    (if (>= risk-score moderate-risk-threshold)
      "moderate"
      "low"
    )
  )
)

;; Public Functions

;; Authorization Management
(define-public (authorize-personnel (user principal) (role (string-ascii 50)) (department (string-ascii 100)))
  (begin
    (asserts! (is-owner) err-owner-only)
    (ok (map-set authorized-personnel user {
      role: role,
      active: true,
      department: department,
      authorized-by: tx-sender,
      authorization-date: (get-current-time)
    }))
  )
)

(define-public (revoke-authorization (user principal))
  (begin
    (asserts! (is-owner) err-owner-only)
    (match (map-get? authorized-personnel user)
      personnel (ok (map-set authorized-personnel user (merge personnel { active: false })))
      err-not-found
    )
  )
)

;; Screen Patient for Sepsis
(define-public (screen-patient
  (patient-id (string-ascii 50))
  (encounter-id (string-ascii 50))
  (temp-abnormal bool) (hr-elevated bool) (rr-elevated bool) (wbc-abnormal bool)
  (altered-mental bool) (bp-low bool) (rr-high bool)
  (lactate-level uint)
  (blood-cultures-ordered bool)
  (notes (string-ascii 500))
)
  (let
    (
      (screening-id (+ (var-get screening-counter) u1))
      (risk-score (calculate-risk-score temp-abnormal hr-elevated rr-elevated wbc-abnormal
                                       altered-mental bp-low rr-high lactate-level))
      (risk-level (determine-risk-level risk-score))
      (sepsis-suspected (>= risk-score moderate-risk-threshold))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (map-set screening-records screening-id {
      patient-id: patient-id,
      encounter-id: encounter-id,
      screening-date: (get-current-time),
      screened-by: tx-sender,
      temperature-abnormal: temp-abnormal,
      heart-rate-elevated: hr-elevated,
      respiratory-rate-elevated: rr-elevated,
      wbc-abnormal: wbc-abnormal,
      altered-mental-status: altered-mental,
      systolic-bp-low: bp-low,
      respiratory-rate-high: rr-high,
      lactate-level: lactate-level,
      blood-cultures-ordered: blood-cultures-ordered,
      risk-score: risk-score,
      risk-level: risk-level,
      sepsis-suspected: sepsis-suspected,
      alert-triggered: sepsis-suspected,
      notes: notes
    })
    
    (var-set screening-counter screening-id)
    (ok screening-id)
  )
)

;; Trigger Clinical Alert
(define-public (trigger-alert
  (screening-id uint)
  (alert-type (string-ascii 50))
  (severity (string-ascii 20))
)
  (let
    (
      (alert-id (+ (var-get alert-counter) u1))
      (screening (unwrap! (map-get? screening-records screening-id) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (get sepsis-suspected screening) err-invalid-input)
    
    (map-set alert-records alert-id {
      screening-id: screening-id,
      patient-id: (get patient-id screening),
      alert-date: (get-current-time),
      alert-type: alert-type,
      severity: severity,
      triggered-by: tx-sender,
      acknowledged: false,
      acknowledged-by: none,
      acknowledgment-time: none,
      response-time-minutes: none,
      escalated: false,
      escalation-notes: ""
    })
    
    (var-set alert-counter alert-id)
    (ok alert-id)
  )
)

;; Acknowledge Alert
(define-public (acknowledge-alert (alert-id uint))
  (let
    (
      (alert (unwrap! (map-get? alert-records alert-id) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (not (get acknowledged alert)) err-alert-already-acknowledged)
    
    (ok (map-set alert-records alert-id (merge alert {
      acknowledged: true,
      acknowledged-by: (some tx-sender),
      acknowledgment-time: (some (get-current-time))
    })))
  )
)

;; Initiate Treatment Bundle
(define-public (initiate-treatment-bundle
  (alert-id uint)
  (patient-id (string-ascii 50))
)
  (let
    (
      (bundle-id (+ (var-get bundle-counter) u1))
      (alert (unwrap! (map-get? alert-records alert-id) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (is-eq (get patient-id alert) patient-id) err-invalid-input)
    
    (map-set bundle-records bundle-id {
      alert-id: alert-id,
      patient-id: patient-id,
      bundle-initiated: (get-current-time),
      initiated-by: tx-sender,
      blood-cultures-drawn: false,
      blood-cultures-time: none,
      lactate-measured: false,
      lactate-time: none,
      broad-spectrum-antibiotics-given: false,
      antibiotics-time: none,
      fluid-bolus-started: false,
      fluid-bolus-time: none,
      vasopressors-initiated: false,
      vasopressors-time: none,
      repeat-lactate-measured: false,
      repeat-lactate-time: none,
      reassessment-completed: false,
      reassessment-time: none,
      three-hour-bundle-complete: false,
      six-hour-bundle-complete: false,
      bundle-compliance-percentage: u0,
      notes: ""
    })
    
    (var-set bundle-counter bundle-id)
    (ok bundle-id)
  )
)

;; Document Bundle Intervention
(define-public (document-bundle-intervention
  (bundle-id uint)
  (intervention-type (string-ascii 20)) ;; "blood-cultures", "lactate", "antibiotics", "fluids", "vasopressors"
)
  (let
    (
      (bundle (unwrap! (map-get? bundle-records bundle-id) err-not-found))
      (current-time (get-current-time))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (if (is-eq intervention-type "blood-cultures")
      (ok (map-set bundle-records bundle-id (merge bundle {
        blood-cultures-drawn: true,
        blood-cultures-time: (some current-time)
      })))
      (if (is-eq intervention-type "lactate")
        (ok (map-set bundle-records bundle-id (merge bundle {
          lactate-measured: true,
          lactate-time: (some current-time)
        })))
        (if (is-eq intervention-type "antibiotics")
          (ok (map-set bundle-records bundle-id (merge bundle {
            broad-spectrum-antibiotics-given: true,
            antibiotics-time: (some current-time)
          })))
          (if (is-eq intervention-type "fluids")
            (ok (map-set bundle-records bundle-id (merge bundle {
              fluid-bolus-started: true,
              fluid-bolus-time: (some current-time)
            })))
            (ok (map-set bundle-records bundle-id (merge bundle {
              vasopressors-initiated: true,
              vasopressors-time: (some current-time)
            })))
          )
        )
      )
    )
  )
)

;; Track Patient Outcome
(define-public (track-outcome
  (patient-id (string-ascii 50))
  (screening-id uint)
  (alert-id uint)
  (icu-admission bool)
  (mechanical-ventilation bool)
  (discharged bool)
  (length-of-stay-hours uint)
  (mortality bool)
  (time-to-antibiotics-minutes uint)
  (bundle-compliance uint)
  (outcome-notes (string-ascii 500))
)
  (let
    (
      (outcome-id (+ (var-get outcome-counter) u1))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (map-set outcome-records outcome-id {
      patient-id: patient-id,
      screening-id: screening-id,
      alert-id: alert-id,
      icu-admission: icu-admission,
      icu-admission-time: (if icu-admission (some (get-current-time)) none),
      mechanical-ventilation: mechanical-ventilation,
      renal-replacement-therapy: false,
      discharged: discharged,
      discharge-date: (if discharged (some (get-current-time)) none),
      length-of-stay-hours: length-of-stay-hours,
      mortality: mortality,
      mortality-date: (if mortality (some (get-current-time)) none),
      readmitted-30-days: false,
      time-to-antibiotics-minutes: time-to-antibiotics-minutes,
      bundle-compliance: bundle-compliance,
      outcome-notes: outcome-notes
    })
    
    (var-set outcome-counter outcome-id)
    (ok outcome-id)
  )
)

;; Read-only Functions

(define-read-only (get-screening-record (screening-id uint))
  (map-get? screening-records screening-id)
)

(define-read-only (get-alert-record (alert-id uint))
  (map-get? alert-records alert-id)
)

(define-read-only (get-bundle-record (bundle-id uint))
  (map-get? bundle-records bundle-id)
)

(define-read-only (get-outcome-record (outcome-id uint))
  (map-get? outcome-records outcome-id)
)

(define-read-only (get-personnel-status (user principal))
  (map-get? authorized-personnel user)
)

(define-read-only (get-screening-count)
  (var-get screening-counter)
)

(define-read-only (get-alert-count)
  (var-get alert-counter)
)

(define-read-only (get-bundle-count)
  (var-get bundle-counter)
)

(define-read-only (get-outcome-count)
  (var-get outcome-counter)
)


;; Elderly Care Coordination - Health Monitoring Contract
;; Monitor health status and coordinate medical appointments

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-not-found (err u401))
(define-constant err-already-exists (err u402))
(define-constant err-unauthorized (err u403))
(define-constant err-invalid-input (err u404))
(define-constant err-critical-alert (err u405))

;; Health monitoring limits
(define-constant max-daily-readings u24)
(define-constant critical-bp-high u180)
(define-constant critical-bp-low u60)
(define-constant critical-heart-rate-high u120)
(define-constant critical-heart-rate-low u50)

;; Data Variables
(define-data-var next-reading-id uint u1)
(define-data-var next-medication-id uint u1)
(define-data-var next-appointment-id uint u1)
(define-data-var next-alert-id uint u1)

;; Health Records
(define-map health-readings
  { reading-id: uint }
  {
    elderly-id: uint,
    caregiver-id: uint,
    reading-type: (string-ascii 30), ;; "blood-pressure", "heart-rate", "temperature", "weight", "glucose"
    value-1: uint, ;; Primary reading (systolic BP, heart rate, temp, weight, glucose)
    value-2: (optional uint), ;; Secondary reading (diastolic BP)
    unit: (string-ascii 20),
    timestamp: uint,
    notes: (optional (string-ascii 200)),
    alert-triggered: bool,
    verified: bool,
    verification-date: (optional uint)
  }
)

;; Medication Management
(define-map medications
  { medication-id: uint }
  {
    elderly-id: uint,
    medication-name: (string-ascii 100),
    dosage: (string-ascii 50),
    frequency: (string-ascii 50), ;; "daily", "twice-daily", "weekly", "as-needed"
    prescribed-by: (string-ascii 100),
    start-date: uint,
    end-date: (optional uint),
    active: bool,
    special-instructions: (optional (string-ascii 200)),
    side-effects-noted: (optional (string-ascii 200))
  }
)

;; Appointment Scheduling
(define-map appointments
  { appointment-id: uint }
  {
    elderly-id: uint,
    appointment-type: (string-ascii 30), ;; "routine", "specialist", "emergency", "follow-up"
    provider-name: (string-ascii 100),
    appointment-date: uint,
    duration-minutes: uint,
    location: (string-ascii 150),
    purpose: (string-ascii 200),
    transportation-needed: bool,
    caregiver-assigned: (optional uint),
    status: (string-ascii 20), ;; "scheduled", "completed", "cancelled", "missed"
    notes: (optional (string-ascii 300)),
    follow-up-required: bool
  }
)

;; Health Alerts
(define-map health-alerts
  { alert-id: uint }
  {
    elderly-id: uint,
    alert-type: (string-ascii 30), ;; "critical", "warning", "medication", "appointment"
    severity: (string-ascii 20), ;; "low", "medium", "high", "critical"
    message: (string-ascii 300),
    triggered-by: (string-ascii 50), ;; "reading", "medication", "appointment", "system"
    timestamp: uint,
    acknowledged: bool,
    acknowledged-by: (optional principal),
    resolved: bool,
    resolution-notes: (optional (string-ascii 200))
  }
)

;; Public Functions

;; Record health reading
(define-public (record-health-reading
    (elderly-id uint)
    (reading-type (string-ascii 30))
    (value-1 uint)
    (value-2 (optional uint))
    (unit (string-ascii 20))
    (notes (optional (string-ascii 200))))
  (let
    (
      (reading-id (var-get next-reading-id))
      (current-time u1640995200)
      (caregiver-id u1) ;; Simplified - would get from context
    )
    ;; Validate reading type
    (asserts! (or (is-eq reading-type "blood-pressure")
                  (or (is-eq reading-type "heart-rate")
                      (or (is-eq reading-type "temperature")
                          (or (is-eq reading-type "weight")
                              (is-eq reading-type "glucose"))))) err-invalid-input)
    
    ;; Check for critical values and trigger alerts
    (let
      (
        (critical-alert (check-critical-values reading-type value-1 value-2))
      )
      
      ;; Create health reading
      (map-set health-readings
        {reading-id: reading-id}
        {
          elderly-id: elderly-id,
          caregiver-id: caregiver-id,
          reading-type: reading-type,
          value-1: value-1,
          value-2: value-2,
          unit: unit,
          timestamp: current-time,
          notes: notes,
          alert-triggered: critical-alert,
          verified: false,
          verification-date: none
        }
      )
      
      ;; Trigger alert if critical
      (if critical-alert
        (begin
          (unwrap-panic (create-health-alert elderly-id "critical" "Critical health reading detected" "reading"))
          true
        )
        true
      )
      
      ;; Increment reading ID
      (var-set next-reading-id (+ reading-id u1))
      
      (ok reading-id)
    )
  )
)

;; Add medication
(define-public (add-medication
    (elderly-id uint)
    (medication-name (string-ascii 100))
    (dosage (string-ascii 50))
    (frequency (string-ascii 50))
    (prescribed-by (string-ascii 100))
    (special-instructions (optional (string-ascii 200))))
  (let
    (
      (medication-id (var-get next-medication-id))
      (current-time u1640995200)
    )
    ;; Validate frequency
    (asserts! (or (is-eq frequency "daily")
                  (or (is-eq frequency "twice-daily")
                      (or (is-eq frequency "weekly")
                          (is-eq frequency "as-needed")))) err-invalid-input)
    
    ;; Create medication record
    (map-set medications
      {medication-id: medication-id}
      {
        elderly-id: elderly-id,
        medication-name: medication-name,
        dosage: dosage,
        frequency: frequency,
        prescribed-by: prescribed-by,
        start-date: current-time,
        end-date: none,
        active: true,
        special-instructions: special-instructions,
        side-effects-noted: none
      }
    )
    
    ;; Increment medication ID
    (var-set next-medication-id (+ medication-id u1))
    
    (ok medication-id)
  )
)

;; Schedule appointment
(define-public (schedule-appointment
    (elderly-id uint)
    (appointment-type (string-ascii 30))
    (provider-name (string-ascii 100))
    (appointment-date uint)
    (duration-minutes uint)
    (location (string-ascii 150))
    (purpose (string-ascii 200))
    (transportation-needed bool))
  (let
    (
      (appointment-id (var-get next-appointment-id))
      (current-time u1640995200)
    )
    ;; Validate appointment type
    (asserts! (or (is-eq appointment-type "routine")
                  (or (is-eq appointment-type "specialist")
                      (or (is-eq appointment-type "emergency")
                          (is-eq appointment-type "follow-up")))) err-invalid-input)
    (asserts! (> appointment-date current-time) err-invalid-input)
    (asserts! (and (> duration-minutes u0) (<= duration-minutes u480)) err-invalid-input) ;; Max 8 hours
    
    ;; Create appointment
    (map-set appointments
      {appointment-id: appointment-id}
      {
        elderly-id: elderly-id,
        appointment-type: appointment-type,
        provider-name: provider-name,
        appointment-date: appointment-date,
        duration-minutes: duration-minutes,
        location: location,
        purpose: purpose,
        transportation-needed: transportation-needed,
        caregiver-assigned: none,
        status: "scheduled",
        notes: none,
        follow-up-required: false
      }
    )
    
    ;; Create reminder alert
    (unwrap-panic (create-health-alert elderly-id "appointment" "Upcoming medical appointment" "appointment"))
    
    ;; Increment appointment ID
    (var-set next-appointment-id (+ appointment-id u1))
    
    (ok appointment-id)
  )
)

;; Acknowledge alert
(define-public (acknowledge-alert (alert-id uint) (resolution-notes (optional (string-ascii 200))))
  (let
    (
      (alert (unwrap! (map-get? health-alerts {alert-id: alert-id}) err-not-found))
    )
    ;; Update alert as acknowledged
    (map-set health-alerts
      {alert-id: alert-id}
      (merge alert {
        acknowledged: true,
        acknowledged-by: (some tx-sender),
        resolved: true,
        resolution-notes: resolution-notes
      })
    )
    
    (ok true)
  )
)

;; Private Helper Functions

(define-private (check-critical-values (reading-type (string-ascii 30)) (value-1 uint) (value-2 (optional uint)))
  (if (is-eq reading-type "blood-pressure")
    (or (>= value-1 critical-bp-high) (<= value-1 critical-bp-low))
    (if (is-eq reading-type "heart-rate")
      (or (>= value-1 critical-heart-rate-high) (<= value-1 critical-heart-rate-low))
      false ;; Other readings not critical for now
    )
  )
)

(define-private (create-health-alert (elderly-id uint) (alert-type (string-ascii 30)) (message (string-ascii 300)) (triggered-by (string-ascii 50)))
  (let
    (
      (alert-id (var-get next-alert-id))
      (current-time u1640995200)
      (severity (if (is-eq alert-type "critical") "critical" "medium"))
    )
    (map-set health-alerts
      {alert-id: alert-id}
      {
        elderly-id: elderly-id,
        alert-type: alert-type,
        severity: severity,
        message: message,
        triggered-by: triggered-by,
        timestamp: current-time,
        acknowledged: false,
        acknowledged-by: none,
        resolved: false,
        resolution-notes: none
      }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (ok alert-id)
  )
)

;; Read-only Functions

(define-read-only (get-health-reading (reading-id uint))
  (map-get? health-readings {reading-id: reading-id})
)

(define-read-only (get-medication (medication-id uint))
  (map-get? medications {medication-id: medication-id})
)

(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments {appointment-id: appointment-id})
)

(define-read-only (get-health-alert (alert-id uint))
  (map-get? health-alerts {alert-id: alert-id})
)

(define-read-only (get-health-stats)
  {
    total-readings: (- (var-get next-reading-id) u1),
    total-medications: (- (var-get next-medication-id) u1),
    total-appointments: (- (var-get next-appointment-id) u1),
    total-alerts: (- (var-get next-alert-id) u1)
  }
)


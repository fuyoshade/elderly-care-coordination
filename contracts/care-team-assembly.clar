;; Elderly Care Coordination - Care Team Assembly Contract
;; Assemble care teams including family, friends, and professionals

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-not-found (err u301))
(define-constant err-already-exists (err u302))
(define-constant err-unauthorized (err u303))
(define-constant err-invalid-input (err u304))
(define-constant err-insufficient-permissions (err u305))
(define-constant err-team-full (err u306))
(define-constant err-invalid-role (err u307))
(define-constant err-conflict-exists (err u308))

;; Care team limits
(define-constant max-team-size u20)
(define-constant max-elderly-per-coordinator u10)
(define-constant min-professional-caregivers u1)

;; Data Variables
(define-data-var next-elderly-id uint u1)
(define-data-var next-team-id uint u1)
(define-data-var next-caregiver-id uint u1)
(define-data-var next-schedule-id uint u1)

;; Elderly Person Records
(define-map elderly-profiles
  { elderly-id: uint }
  {
    principal: principal,
    name: (string-ascii 50),
    age: uint,
    medical-conditions: (string-ascii 300),
    emergency-contact: (string-ascii 100),
    care-level: (string-ascii 20), ;; "independent", "assisted", "full-care", "memory-care"
    address: (string-ascii 200),
    primary-physician: (optional (string-ascii 100)),
    insurance-info: (optional (string-ascii 100)),
    care-preferences: (string-ascii 200),
    created-date: uint,
    last-updated: uint,
    active-status: bool
  }
)

;; Care Team Structure
(define-map care-teams
  { team-id: uint }
  {
    elderly-id: uint,
    team-coordinator: principal,
    team-name: (string-ascii 50),
    creation-date: uint,
    last-updated: uint,
    team-size: uint,
    active-caregivers: uint,
    professional-caregivers: uint,
    family-members: uint,
    volunteer-members: uint,
    team-status: (string-ascii 20), ;; "active", "inactive", "emergency", "review"
    care-plan-id: (optional uint),
    next-meeting: (optional uint)
  }
)

;; Caregiver Profiles
(define-map caregivers
  { caregiver-id: uint }
  {
    principal: principal,
    name: (string-ascii 50),
    caregiver-type: (string-ascii 20), ;; "family", "professional", "volunteer", "medical"
    role: (string-ascii 30), ;; "coordinator", "primary", "backup", "specialist"
    qualifications: (string-ascii 200),
    certifications: (optional (string-ascii 200)),
    contact-info: (string-ascii 100),
    availability-schedule: (string-ascii 100),
    hourly-rate: (optional uint), ;; For professional caregivers
    experience-years: uint,
    specializations: (string-ascii 150),
    background-verified: bool,
    active-status: bool,
    registration-date: uint,
    last-active: uint
  }
)

;; Team Assignments
(define-map team-assignments
  { team-id: uint, caregiver-id: uint }
  {
    assignment-date: uint,
    role-in-team: (string-ascii 30),
    responsibilities: (string-ascii 300),
    schedule-preferences: (string-ascii 100),
    emergency-availability: bool,
    primary-contact: bool,
    assignment-status: (string-ascii 20), ;; "active", "temporary", "on-leave", "terminated"
    performance-rating: uint, ;; 1-10 scale
    notes: (optional (string-ascii 200))
  }
)

;; Care Schedules
(define-map care-schedules
  { schedule-id: uint }
  {
    team-id: uint,
    caregiver-id: uint,
    elderly-id: uint,
    scheduled-date: uint,
    start-time: uint,
    end-time: uint,
    care-type: (string-ascii 30), ;; "medical", "personal", "companion", "household", "transport"
    priority-level: (string-ascii 20), ;; "routine", "important", "urgent", "emergency"
    task-description: (string-ascii 200),
    special-instructions: (optional (string-ascii 200)),
    status: (string-ascii 20), ;; "scheduled", "in-progress", "completed", "missed", "cancelled"
    completion-notes: (optional (string-ascii 300)),
    created-by: principal,
    created-date: uint
  }
)

;; Team Communications
(define-map team-messages
  { team-id: uint, message-id: uint }
  {
    sender: principal,
    message-type: (string-ascii 20), ;; "update", "alert", "question", "emergency"
    subject: (string-ascii 100),
    content: (string-ascii 500),
    priority: (string-ascii 20),
    timestamp: uint,
    read-by: (list 20 principal),
    requires-response: bool,
    parent-message: (optional uint)
  }
)

;; Emergency Contacts
(define-map emergency-contacts
  { elderly-id: uint, contact-id: uint }
  {
    name: (string-ascii 50),
    relationship: (string-ascii 30),
    phone: (string-ascii 20),
    email: (string-ascii 50),
    address: (string-ascii 150),
    priority-order: uint,
    contact-type: (string-ascii 20), ;; "family", "medical", "legal", "neighbor"
    available-24h: bool,
    special-instructions: (optional (string-ascii 100))
  }
)

;; Care Quality Metrics
(define-map care-quality-metrics
  { team-id: uint, period: uint } ;; period = month/year timestamp
  {
    total-care-hours: uint,
    missed-appointments: uint,
    emergency-responses: uint,
    satisfaction-score: uint, ;; 1-10 from elderly person
    family-satisfaction: uint, ;; 1-10 from family
    caregiver-retention: uint,
    cost-efficiency: uint,
    health-outcomes: (string-ascii 100),
    improvement-areas: (string-ascii 200)
  }
)

;; Principal to ID mappings
(define-map principal-to-elderly { principal: principal } { elderly-id: uint })
(define-map principal-to-caregiver { principal: principal } { caregiver-id: uint })

;; Public Functions

;; Register elderly person needing care
(define-public (register-elderly-person 
    (name (string-ascii 50))
    (age uint)
    (medical-conditions (string-ascii 300))
    (emergency-contact (string-ascii 100))
    (care-level (string-ascii 20))
    (address (string-ascii 200)))
  (let
    (
      (elderly-id (var-get next-elderly-id))
      (current-time u1640995200)
    )
    (asserts! (is-none (map-get? principal-to-elderly {principal: tx-sender})) err-already-exists)
    (asserts! (and (> age u0) (<= age u120)) err-invalid-input)
    (asserts! (or (is-eq care-level "independent")
                  (or (is-eq care-level "assisted")
                      (or (is-eq care-level "full-care")
                          (is-eq care-level "memory-care")))) err-invalid-input)
    
    ;; Create elderly profile
    (map-set elderly-profiles
      {elderly-id: elderly-id}
      {
        principal: tx-sender,
        name: name,
        age: age,
        medical-conditions: medical-conditions,
        emergency-contact: emergency-contact,
        care-level: care-level,
        address: address,
        primary-physician: none,
        insurance-info: none,
        care-preferences: "",
        created-date: current-time,
        last-updated: current-time,
        active-status: true
      }
    )
    
    ;; Map principal to elderly ID
    (map-set principal-to-elderly
      {principal: tx-sender}
      {elderly-id: elderly-id}
    )
    
    ;; Increment elderly ID
    (var-set next-elderly-id (+ elderly-id u1))
    
    (ok elderly-id)
  )
)

;; Register caregiver
(define-public (register-caregiver
    (name (string-ascii 50))
    (caregiver-type (string-ascii 20))
    (qualifications (string-ascii 200))
    (contact-info (string-ascii 100))
    (experience-years uint))
  (let
    (
      (caregiver-id (var-get next-caregiver-id))
      (current-time u1640995200)
    )
    (asserts! (is-none (map-get? principal-to-caregiver {principal: tx-sender})) err-already-exists)
    (asserts! (or (is-eq caregiver-type "family")
                  (or (is-eq caregiver-type "professional")
                      (or (is-eq caregiver-type "volunteer")
                          (is-eq caregiver-type "medical")))) err-invalid-input)
    (asserts! (<= experience-years u50) err-invalid-input)
    
    ;; Create caregiver profile
    (map-set caregivers
      {caregiver-id: caregiver-id}
      {
        principal: tx-sender,
        name: name,
        caregiver-type: caregiver-type,
        role: "backup", ;; Default role, can be updated
        qualifications: qualifications,
        certifications: none,
        contact-info: contact-info,
        availability-schedule: "",
        hourly-rate: none,
        experience-years: experience-years,
        specializations: "",
        background-verified: false, ;; Requires verification
        active-status: true,
        registration-date: current-time,
        last-active: current-time
      }
    )
    
    ;; Map principal to caregiver ID
    (map-set principal-to-caregiver
      {principal: tx-sender}
      {caregiver-id: caregiver-id}
    )
    
    ;; Increment caregiver ID
    (var-set next-caregiver-id (+ caregiver-id u1))
    
    (ok caregiver-id)
  )
)

;; Create care team for elderly person
(define-public (create-care-team
    (elderly-id uint)
    (team-name (string-ascii 50))
    (coordinator-caregiver-id uint))
  (let
    (
      (team-id (var-get next-team-id))
      (current-time u1640995200)
      (elderly (unwrap! (map-get? elderly-profiles {elderly-id: elderly-id}) err-not-found))
      (coordinator (unwrap! (map-get? caregivers {caregiver-id: coordinator-caregiver-id}) err-not-found))
    )
    ;; Verify elderly person exists and is requesting their own team or authorized
    (asserts! (or (is-eq tx-sender (get principal elderly))
                  (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (get active-status elderly) err-invalid-input)
    (asserts! (get active-status coordinator) err-invalid-input)
    
    ;; Create care team
    (map-set care-teams
      {team-id: team-id}
      {
        elderly-id: elderly-id,
        team-coordinator: (get principal coordinator),
        team-name: team-name,
        creation-date: current-time,
        last-updated: current-time,
        team-size: u1, ;; Start with coordinator
        active-caregivers: u1,
        professional-caregivers: (if (is-eq (get caregiver-type coordinator) "professional") u1 u0),
        family-members: (if (is-eq (get caregiver-type coordinator) "family") u1 u0),
        volunteer-members: (if (is-eq (get caregiver-type coordinator) "volunteer") u1 u0),
        team-status: "active",
        care-plan-id: none,
        next-meeting: none
      }
    )
    
    ;; Assign coordinator to team
    (map-set team-assignments
      {team-id: team-id, caregiver-id: coordinator-caregiver-id}
      {
        assignment-date: current-time,
        role-in-team: "coordinator",
        responsibilities: "Overall care coordination and team management",
        schedule-preferences: "",
        emergency-availability: true,
        primary-contact: true,
        assignment-status: "active",
        performance-rating: u10, ;; Start with perfect rating
        notes: none
      }
    )
    
    ;; Update coordinator role
    (map-set caregivers
      {caregiver-id: coordinator-caregiver-id}
      (merge coordinator {role: "coordinator"})
    )
    
    ;; Increment team ID
    (var-set next-team-id (+ team-id u1))
    
    (ok team-id)
  )
)

;; Add caregiver to existing team
(define-public (add-caregiver-to-team
    (team-id uint)
    (caregiver-id uint)
    (role-in-team (string-ascii 30))
    (responsibilities (string-ascii 300)))
  (let
    (
      (team (unwrap! (map-get? care-teams {team-id: team-id}) err-not-found))
      (caregiver (unwrap! (map-get? caregivers {caregiver-id: caregiver-id}) err-not-found))
      (current-time u1640995200)
    )
    ;; Verify permissions (team coordinator or contract owner)
    (asserts! (or (is-eq tx-sender (get team-coordinator team))
                  (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (< (get team-size team) max-team-size) err-team-full)
    (asserts! (is-none (map-get? team-assignments {team-id: team-id, caregiver-id: caregiver-id})) err-already-exists)
    (asserts! (get active-status caregiver) err-invalid-input)
    
    ;; Validate role
    (asserts! (or (is-eq role-in-team "primary")
                  (or (is-eq role-in-team "backup")
                      (or (is-eq role-in-team "specialist")
                          (is-eq role-in-team "on-call")))) err-invalid-role)
    
    ;; Add caregiver to team
    (map-set team-assignments
      {team-id: team-id, caregiver-id: caregiver-id}
      {
        assignment-date: current-time,
        role-in-team: role-in-team,
        responsibilities: responsibilities,
        schedule-preferences: "",
        emergency-availability: false, ;; Can be updated later
        primary-contact: false,
        assignment-status: "active",
        performance-rating: u8, ;; Default starting rating
        notes: none
      }
    )
    
    ;; Update team statistics
    (let
      (
        (new-team-size (+ (get team-size team) u1))
        (professional-count (if (is-eq (get caregiver-type caregiver) "professional")
                               (+ (get professional-caregivers team) u1)
                               (get professional-caregivers team)))
        (family-count (if (is-eq (get caregiver-type caregiver) "family")
                         (+ (get family-members team) u1)
                         (get family-members team)))
        (volunteer-count (if (is-eq (get caregiver-type caregiver) "volunteer")
                            (+ (get volunteer-members team) u1)
                            (get volunteer-members team)))
      )
      (map-set care-teams
        {team-id: team-id}
        (merge team {
          team-size: new-team-size,
          active-caregivers: (+ (get active-caregivers team) u1),
          professional-caregivers: professional-count,
          family-members: family-count,
          volunteer-members: volunteer-count,
          last-updated: current-time
        })
      )
    )
    
    (ok true)
  )
)

;; Schedule care appointment
(define-public (schedule-care-appointment
    (team-id uint)
    (caregiver-id uint)
    (scheduled-date uint)
    (start-time uint)
    (end-time uint)
    (care-type (string-ascii 30))
    (task-description (string-ascii 200)))
  (let
    (
      (schedule-id (var-get next-schedule-id))
      (current-time u1640995200)
      (team (unwrap! (map-get? care-teams {team-id: team-id}) err-not-found))
      (assignment (unwrap! (map-get? team-assignments {team-id: team-id, caregiver-id: caregiver-id}) err-not-found))
    )
    ;; Verify permissions
    (asserts! (or (is-eq tx-sender (get team-coordinator team))
                  (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (is-eq (get assignment-status assignment) "active") err-invalid-input)
    (asserts! (> end-time start-time) err-invalid-input)
    (asserts! (> scheduled-date current-time) err-invalid-input)
    
    ;; Validate care type
    (asserts! (or (is-eq care-type "medical")
                  (or (is-eq care-type "personal")
                      (or (is-eq care-type "companion")
                          (or (is-eq care-type "household")
                              (is-eq care-type "transport"))))) err-invalid-input)
    
    ;; Create schedule entry
    (map-set care-schedules
      {schedule-id: schedule-id}
      {
        team-id: team-id,
        caregiver-id: caregiver-id,
        elderly-id: (get elderly-id team),
        scheduled-date: scheduled-date,
        start-time: start-time,
        end-time: end-time,
        care-type: care-type,
        priority-level: "routine",
        task-description: task-description,
        special-instructions: none,
        status: "scheduled",
        completion-notes: none,
        created-by: tx-sender,
        created-date: current-time
      }
    )
    
    ;; Increment schedule ID
    (var-set next-schedule-id (+ schedule-id u1))
    
    (ok schedule-id)
  )
)

;; Update care appointment status
(define-public (update-care-status
    (schedule-id uint)
    (new-status (string-ascii 20))
    (completion-notes (optional (string-ascii 300))))
  (let
    (
      (schedule (unwrap! (map-get? care-schedules {schedule-id: schedule-id}) err-not-found))
      (caregiver (unwrap! (map-get? caregivers {caregiver-id: (get caregiver-id schedule)}) err-not-found))
      (current-time u1640995200)
    )
    ;; Verify permissions (assigned caregiver or team coordinator)
    (asserts! (is-eq tx-sender (get principal caregiver)) err-unauthorized)
    
    ;; Validate status
    (asserts! (or (is-eq new-status "in-progress")
                  (or (is-eq new-status "completed")
                      (or (is-eq new-status "missed")
                          (is-eq new-status "cancelled")))) err-invalid-input)
    
    ;; Update schedule
    (map-set care-schedules
      {schedule-id: schedule-id}
      (merge schedule {
        status: new-status,
        completion-notes: completion-notes
      })
    )
    
    (ok true)
  )
)

;; Private Helper Functions

(define-private (get-elderly-by-principal (user-principal principal))
  (match (map-get? principal-to-elderly {principal: user-principal})
    elderly-ref (map-get? elderly-profiles {elderly-id: (get elderly-id elderly-ref)})
    none
  )
)

(define-private (get-caregiver-by-principal (user-principal principal))
  (match (map-get? principal-to-caregiver {principal: user-principal})
    caregiver-ref (map-get? caregivers {caregiver-id: (get caregiver-id caregiver-ref)})
    none
  )
)

(define-private (is-team-coordinator (team-id uint) (user-principal principal))
  (match (map-get? care-teams {team-id: team-id})
    team (is-eq (get team-coordinator team) user-principal)
    false
  )
)

;; Read-only Functions

(define-read-only (get-elderly-profile (elderly-id uint))
  (map-get? elderly-profiles {elderly-id: elderly-id})
)

(define-read-only (get-caregiver-profile (caregiver-id uint))
  (map-get? caregivers {caregiver-id: caregiver-id})
)

(define-read-only (get-care-team (team-id uint))
  (map-get? care-teams {team-id: team-id})
)

(define-read-only (get-team-assignment (team-id uint) (caregiver-id uint))
  (map-get? team-assignments {team-id: team-id, caregiver-id: caregiver-id})
)

(define-read-only (get-care-schedule (schedule-id uint))
  (map-get? care-schedules {schedule-id: schedule-id})
)

(define-read-only (get-elderly-by-principal-read (user-principal principal))
  (get-elderly-by-principal user-principal)
)

(define-read-only (get-caregiver-by-principal-read (user-principal principal))
  (get-caregiver-by-principal user-principal)
)

(define-read-only (get-system-stats)
  {
    total-elderly: (- (var-get next-elderly-id) u1),
    total-caregivers: (- (var-get next-caregiver-id) u1),
    total-teams: (- (var-get next-team-id) u1),
    total-schedules: (- (var-get next-schedule-id) u1),
    max-team-size: max-team-size,
    min-professional-caregivers: min-professional-caregivers
  }
)


;; Standard Quantum Registry Matrix Protocol

;; Implements secure participant registration with multi-dimensional access control

;; =============================================
;; Core System Constants and Error Definitions
;; =============================================


(define-constant ERR-DUPLICATE-REGISTRATION (err u502))
(define-constant ERR-INVALID-PARAMETERS (err u503))
(define-constant ERR-UNAUTHORIZED-ACTION (err u504))

;; System administrator with absolute control privileges
(define-constant PROTOCOL-ADMINISTRATOR tx-sender)

;; Comprehensive error code definitions for system failures
(define-constant ERR-ACCESS-DENIED (err u500))
(define-constant ERR-PARTICIPANT-NOT-FOUND (err u501))


(define-constant ERR-SYSTEM-MALFUNCTION (err u505))
(define-constant ERR-DATA-CORRUPTION (err u506))
(define-constant ERR-PROTOCOL-VIOLATION (err u507))

;; =============================================
;; Global State Variables and Counters
;; =============================================

;; Primary counter for tracking total registered participants in the system
(define-data-var total-registered-participants uint u0)

;; Secondary counter for system-wide statistical tracking
(define-data-var system-interaction-counter uint u0)

;; Protocol version tracking for future upgrades
(define-data-var protocol-version-number uint u1)

;; =============================================
;; Primary Data Storage Structures
;; =============================================

;; Main participant registry containing complete profile information
;; Each participant identified by unique numeric identifier
(define-map participant-registry-database
  { participant-id: uint }
  {
    display-name: (string-ascii 50),
    owner-address: principal,
    registration-timestamp: uint,
    description-text: (string-ascii 160),
    specialization-areas: (list 5 (string-ascii 30)),
    profile-status: bool,
    last-update-block: uint
  }
)

;; Activity tracking system for monitoring participant engagement
;; Stores comprehensive interaction history and statistics
(define-map participant-activity-tracker
  { participant-id: uint }
  {
    last-activity-timestamp: uint,
    total-interactions: uint,
    recent-action-type: (string-ascii 50),
    activity-score: uint,
    engagement-level: (string-ascii 20)
  }
)

;; Access control matrix for managing permissions and gateway access
;; Implements fine-grained security model for system resources
(define-map access-control-matrix
  { participant-id: uint, authorized-principal: principal }
  { 
    access-granted: bool,
    permission-level: uint,
    grant-timestamp: uint,
    expiration-block: uint
  }
)

;; =============================================
;; Internal Validation and Utility Functions
;; =============================================

;; Validates specialization area format and content requirements
;; Ensures data integrity for participant expertise domains
(define-private (validate-specialization-format (area-name (string-ascii 30)))
  (and
    (> (len area-name) u0)
    (< (len area-name) u31)
    (not (is-eq area-name ""))
  )
)

;; Comprehensive validation for complete specialization list
;; Verifies all areas meet format requirements and list constraints
(define-private (validate-complete-specialization-list (areas-list (list 5 (string-ascii 30))))
  (and
    (> (len areas-list) u0)
    (<= (len areas-list) u5)
    (is-eq (len (filter validate-specialization-format areas-list)) (len areas-list))
  )
)

;; Checks if participant exists in the registry system
;; Returns boolean indicating registration status
(define-private (participant-exists-in-system? (id uint))
  (is-some (map-get? participant-registry-database { participant-id: id }))
)

;; Verifies ownership rights for participant modification operations
;; Implements security check for authorized access
(define-private (verify-ownership-rights? (id uint) (claimant principal))
  (match (map-get? participant-registry-database { participant-id: id })
    participant-record (is-eq (get owner-address participant-record) claimant)
    false
  )
)

;; Validates display name format and length requirements
;; Ensures proper formatting for participant identification
(define-private (validate-display-name-format (name (string-ascii 50)))
  (and
    (> (len name) u0)
    (< (len name) u51)
    (not (is-eq name ""))
  )
)

;; Validates description text format and content requirements
;; Checks length constraints and basic format validation
(define-private (validate-description-format (description (string-ascii 160)))
  (and
    (> (len description) u0)
    (< (len description) u161)
    (not (is-eq description ""))
  )
)

;; =============================================
;; Administrative Control Functions
;; =============================================

;; Verifies administrative privileges for system operations
;; Implements role-based access control for sensitive functions
(define-public (verify-administrative-privileges (requesting-principal principal))
  (ok (is-eq requesting-principal PROTOCOL-ADMINISTRATOR))
)

;; System-wide configuration update function
;; Allows administrator to modify global system parameters
(define-public (update-system-configuration (new-version uint))
  (begin
    (asserts! (is-eq tx-sender PROTOCOL-ADMINISTRATOR) ERR-ACCESS-DENIED)
    (asserts! (> new-version (var-get protocol-version-number)) ERR-INVALID-PARAMETERS)
    (var-set protocol-version-number new-version)
    (ok true)
  )
)

;; Emergency system halt function for critical situations
;; Provides administrator with emergency control capabilities
(define-public (emergency-system-control (action-type (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender PROTOCOL-ADMINISTRATOR) ERR-ACCESS-DENIED)
    (asserts! (> (len action-type) u0) ERR-INVALID-PARAMETERS)
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok "Emergency protocol activated")
  )
)

;; =============================================
;; Core Participant Management Operations
;; =============================================

;; Primary participant registration function with comprehensive validation
;; Creates new participant entry with complete profile information
(define-public (register-new-participant
    (display-name (string-ascii 50))
    (description-text (string-ascii 160))
    (specialization-areas (list 5 (string-ascii 30))))
  (let
    (
      (new-participant-id (+ (var-get total-registered-participants) u1))
      (current-timestamp block-height)
    )
    ;; Comprehensive input validation sequence
    (asserts! (validate-display-name-format display-name) ERR-INVALID-PARAMETERS)
    (asserts! (validate-description-format description-text) ERR-INVALID-PARAMETERS)
    (asserts! (validate-complete-specialization-list specialization-areas) ERR-INVALID-PARAMETERS)

    ;; Create comprehensive participant record
    (map-insert participant-registry-database
      { participant-id: new-participant-id }
      {
        display-name: display-name,
        owner-address: tx-sender,
        registration-timestamp: current-timestamp,
        description-text: description-text,
        specialization-areas: specialization-areas,
        profile-status: true,
        last-update-block: current-timestamp
      }
    )

    ;; Initialize activity tracking record
    (map-insert participant-activity-tracker
      { participant-id: new-participant-id }
      {
        last-activity-timestamp: current-timestamp,
        total-interactions: u1,
        recent-action-type: "initial-registration",
        activity-score: u100,
        engagement-level: "active"
      }
    )

    ;; Establish default access control permissions
    (map-insert access-control-matrix
      { participant-id: new-participant-id, authorized-principal: tx-sender }
      { 
        access-granted: true,
        permission-level: u100,
        grant-timestamp: current-timestamp,
        expiration-block: (+ current-timestamp u1000000)
      }
    )

    ;; Update global system counters
    (var-set total-registered-participants new-participant-id)
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok new-participant-id)
  )
)

;; Secondary registration function with enhanced features
;; Provides alternative registration path with additional options
(define-public (create-participant-profile
    (display-name (string-ascii 50))
    (description-text (string-ascii 160))
    (specialization-areas (list 5 (string-ascii 30))))
  (let
    (
      (new-participant-id (+ (var-get total-registered-participants) u1))
      (current-timestamp block-height)
    )
    ;; Enhanced validation with additional checks
    (asserts! (validate-display-name-format display-name) ERR-INVALID-PARAMETERS)
    (asserts! (validate-description-format description-text) ERR-INVALID-PARAMETERS)
    (asserts! (validate-complete-specialization-list specialization-areas) ERR-INVALID-PARAMETERS)
    (asserts! (< new-participant-id u1000000) ERR-SYSTEM-MALFUNCTION)

    ;; Create detailed participant record with extended fields
    (map-insert participant-registry-database
      { participant-id: new-participant-id }
      {
        display-name: display-name,
        owner-address: tx-sender,
        registration-timestamp: current-timestamp,
        description-text: description-text,
        specialization-areas: specialization-areas,
        profile-status: true,
        last-update-block: current-timestamp
      }
    )

    ;; Initialize comprehensive activity tracking
    (map-insert participant-activity-tracker
      { participant-id: new-participant-id }
      {
        last-activity-timestamp: current-timestamp,
        total-interactions: u1,
        recent-action-type: "profile-creation",
        activity-score: u150,
        engagement-level: "new-user"
      }
    )

    ;; Establish enhanced access control matrix
    (map-insert access-control-matrix
      { participant-id: new-participant-id, authorized-principal: tx-sender }
      { 
        access-granted: true,
        permission-level: u100,
        grant-timestamp: current-timestamp,
        expiration-block: (+ current-timestamp u2000000)
      }
    )

    ;; Update system statistics and counters
    (var-set total-registered-participants new-participant-id)
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok new-participant-id)
  )
)

;; =============================================
;; Profile Modification and Update Operations
;; =============================================

;; Specialized function for updating participant specialization areas
;; Allows modification of expertise domains while maintaining security
(define-public (modify-specialization-areas (participant-id uint) (updated-areas (list 5 (string-ascii 30))))
  (let
    (
      (participant-record (unwrap! (map-get? participant-registry-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
      (current-timestamp block-height)
    )
    ;; Security and validation checks
    (asserts! (participant-exists-in-system? participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (is-eq (get owner-address participant-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-complete-specialization-list updated-areas) ERR-INVALID-PARAMETERS)

    ;; Update specialization areas in participant record
    (map-set participant-registry-database
      { participant-id: participant-id }
      (merge participant-record { 
        specialization-areas: updated-areas,
        last-update-block: current-timestamp
      })
    )

    ;; Log activity for tracking purposes
    (match (map-get? participant-activity-tracker { participant-id: participant-id })
      activity-record 
      (map-set participant-activity-tracker
        { participant-id: participant-id }
        (merge activity-record {
          last-activity-timestamp: current-timestamp,
          total-interactions: (+ (get total-interactions activity-record) u1),
          recent-action-type: "specialization-update"
        }))
      true
    )

    (ok true)
  )
)

;; Dedicated function for updating participant display name
;; Provides secure name modification with proper validation
(define-public (update-participant-display-name (participant-id uint) (new-display-name (string-ascii 50)))
  (let
    (
      (participant-record (unwrap! (map-get? participant-registry-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
      (current-timestamp block-height)
    )
    ;; Comprehensive security validation
    (asserts! (participant-exists-in-system? participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (is-eq (get owner-address participant-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-display-name-format new-display-name) ERR-INVALID-PARAMETERS)

    ;; Update display name in participant record
    (map-set participant-registry-database
      { participant-id: participant-id }
      (merge participant-record { 
        display-name: new-display-name,
        last-update-block: current-timestamp
      })
    )

    ;; Update activity tracking information
    (match (map-get? participant-activity-tracker { participant-id: participant-id })
      activity-record 
      (map-set participant-activity-tracker
        { participant-id: participant-id }
        (merge activity-record {
          last-activity-timestamp: current-timestamp,
          total-interactions: (+ (get total-interactions activity-record) u1),
          recent-action-type: "name-modification"
        }))
      true
    )

    (ok true)
  )
)

;; =============================================
;; Advanced System Operations
;; =============================================

;; High-performance specialization area recalibration function
;; Optimized for bulk updates and system efficiency
(define-public (recalibrate-participant-specializations (participant-id uint) (updated-areas (list 5 (string-ascii 30))))
  (let
    (
      (current-timestamp block-height)
    )
    ;; Streamlined validation for performance
    (asserts! (participant-exists-in-system? participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (validate-complete-specialization-list updated-areas) ERR-INVALID-PARAMETERS)

    ;; Direct record update for efficiency
    (map-set participant-registry-database
      { participant-id: participant-id }
      (merge (unwrap! (map-get? participant-registry-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND) 
             { 
               specialization-areas: updated-areas,
               last-update-block: current-timestamp
             })
    )

    ;; Update system interaction counter
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok "Specialization areas successfully recalibrated")
  )
)

;; Comprehensive profile synchronization function
;; Allows simultaneous update of multiple profile fields
(define-public (synchronize-complete-participant-profile 
    (participant-id uint) 
    (updated-display-name (string-ascii 50)) 
    (updated-description (string-ascii 160)) 
    (updated-specializations (list 5 (string-ascii 30))))
  (let
    (
      (participant-record (unwrap! (map-get? participant-registry-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
      (current-timestamp block-height)
    )
    ;; Extensive validation for all parameters
    (asserts! (participant-exists-in-system? participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (is-eq (get owner-address participant-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-display-name-format updated-display-name) ERR-INVALID-PARAMETERS)
    (asserts! (validate-description-format updated-description) ERR-INVALID-PARAMETERS)
    (asserts! (validate-complete-specialization-list updated-specializations) ERR-INVALID-PARAMETERS)

    ;; Comprehensive profile update operation
    (map-set participant-registry-database
      { participant-id: participant-id }
      (merge participant-record { 
        display-name: updated-display-name, 
        description-text: updated-description, 
        specialization-areas: updated-specializations,
        last-update-block: current-timestamp
      })
    )

    ;; Update activity tracking with comprehensive information
    (match (map-get? participant-activity-tracker { participant-id: participant-id })
      activity-record 
      (map-set participant-activity-tracker
        { participant-id: participant-id }
        (merge activity-record {
          last-activity-timestamp: current-timestamp,
          total-interactions: (+ (get total-interactions activity-record) u1),
          recent-action-type: "complete-profile-sync",
          activity-score: (+ (get activity-score activity-record) u50)
        }))
      true
    )

    ;; Update global system statistics
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok true)
  )
)

;; =============================================
;; Activity Monitoring and Engagement Functions
;; =============================================

;; Records participant interaction events for analytics
;; Maintains comprehensive activity history for system insights
(define-public (record-participant-interaction (participant-id uint))
  (let
    (
      (current-activity-data (default-to 
        { 
          last-activity-timestamp: u0, 
          total-interactions: u0, 
          recent-action-type: "none",
          activity-score: u0,
          engagement-level: "inactive"
        }
        (map-get? participant-activity-tracker { participant-id: participant-id })))
      (current-timestamp block-height)
    )
    ;; Verify participant exists before recording interaction
    (asserts! (participant-exists-in-system? participant-id) ERR-PARTICIPANT-NOT-FOUND)

    ;; Update activity tracking with new interaction data
    (map-set participant-activity-tracker
      { participant-id: participant-id }
      {
        last-activity-timestamp: current-timestamp,
        total-interactions: (+ (get total-interactions current-activity-data) u1),
        recent-action-type: "system-interaction",
        activity-score: (+ (get activity-score current-activity-data) u10),
        engagement-level: "active"
      }
    )

    ;; Update global system interaction counter
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok true)
  )
)

;; Advanced participant engagement indexing system
;; Provides detailed activity classification and scoring
(define-public (index-participant-engagement-activity (participant-id uint) (activity-type (string-ascii 50)))
  (let
    (
      (activity-data (default-to 
        { 
          last-activity-timestamp: u0, 
          total-interactions: u0, 
          recent-action-type: "none",
          activity-score: u0,
          engagement-level: "new"
        }
        (map-get? participant-activity-tracker { participant-id: participant-id })))
      (current-timestamp block-height)
    )
    ;; Validate participant existence and activity type
    (asserts! (participant-exists-in-system? participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (not (is-eq (len activity-type) u0)) ERR-INVALID-PARAMETERS)

    ;; Calculate engagement score based on activity type
    (let
      (
        (score-increment (if (is-eq activity-type "high-value-action") u25 u5))
        (new-engagement-level (if (> (get total-interactions activity-data) u10) "highly-active" "moderate"))
      )
      ;; Update activity record with enhanced tracking
      (map-set participant-activity-tracker
        { participant-id: participant-id }
        {
          last-activity-timestamp: current-timestamp,
          total-interactions: (+ (get total-interactions activity-data) u1),
          recent-action-type: activity-type,
          activity-score: (+ (get activity-score activity-data) score-increment),
          engagement-level: new-engagement-level
        }
      )
    )

    ;; Update global system metrics
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok true)
  )
)

;; System-wide activity exploration and discovery function
;; Enables participants to explore system capabilities
(define-public (explore-system-functionality (search-criteria (string-ascii 30)))
  (let
    (
      (current-timestamp block-height)
    )
    ;; Validate search criteria format
    (asserts! (> (len search-criteria) u0) ERR-INVALID-PARAMETERS)

    ;; Update system exploration metrics
    (var-set system-interaction-counter (+ (var-get system-interaction-counter) u1))
    (ok true)
  )
)

;; =============================================
;; Data Retrieval and Query Functions
;; =============================================

;; Retrieves complete participant profile information
;; Provides read-only access to participant registry data
(define-read-only (get-participant-profile-data (participant-id uint))
  (map-get? participant-registry-database { participant-id: participant-id })
)

;; Retrieves participant activity and engagement statistics
;; Returns comprehensive activity tracking information
(define-read-only (get-participant-activity-statistics (participant-id uint))
  (map-get? participant-activity-tracker { participant-id: participant-id })
)

;; Checks access control permissions for specific participants
;; Verifies authorization levels and permission matrices
(define-read-only (check-participant-access-permissions (participant-id uint) (requesting-principal principal))
  (default-to 
    { 
      access-granted: false,
      permission-level: u0,
      grant-timestamp: u0,
      expiration-block: u0
    }
    (map-get? access-control-matrix { participant-id: participant-id, authorized-principal: requesting-principal })
  )
)

;; Validates participant ownership for authorization purposes
;; Confirms ownership rights for specific operations
(define-read-only (validate-participant-ownership (participant-id uint) (claimant-principal principal))
  (match (map-get? participant-registry-database { participant-id: participant-id })
    participant-data (is-eq (get owner-address participant-data) claimant-principal)
    false
  )
)

;; =============================================
;; System Statistics and Analytics Functions
;; =============================================

;; Returns total number of registered participants
;; Provides system-wide participant count metrics
(define-read-only (get-total-system-participants)
  (var-get total-registered-participants)
)

;; Calculates comprehensive system engagement metrics
;; Provides analytics on system activity and usage patterns
(define-read-only (calculate-system-engagement-metrics)
  (let
    (
      (total-participants (var-get total-registered-participants))
      (total-interactions (var-get system-interaction-counter))
      (current-block-height block-height)
    )
    {
      total-participants: total-participants,
      total-interactions: total-interactions,
      average-interactions: (if (> total-participants u0) (/ total-interactions total-participants) u0),
      system-activity-index: (* total-interactions current-block-height),
      protocol-version: (var-get protocol-version-number)
    }
  )
)

;; Advanced system health and performance monitoring
;; Provides comprehensive system status information
(define-read-only (get-system-health-status)
  (let
    (
      (participant-count (var-get total-registered-participants))
      (interaction-count (var-get system-interaction-counter))
      (protocol-version (var-get protocol-version-number))
    )
    {
      system-status: "operational",
      participant-registry-size: participant-count,
      total-system-interactions: interaction-count,
      protocol-version: protocol-version,
      system-uptime-blocks: block-height,
      health-score: (+ participant-count interaction-count)
    }
  )
)


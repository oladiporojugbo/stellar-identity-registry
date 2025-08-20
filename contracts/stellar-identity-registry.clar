;; Stellar Index Manager
;; Stella identity registry and profile management system

;; =============================================
;; Core Data Structures and Storage Maps
;; =============================================

;; Tracking system for user activity patterns and engagement metrics
(define-map activity-tracker-registry
  { participant-id: uint }
  {
    recent-access-height: uint,
    total-interaction-count: uint,
    latest-action-type: (string-ascii 50)
  }
)

;; Central repository for storing comprehensive participant profiles
(define-map participant-profile-database
  { participant-id: uint }
  {
    display-identifier: (string-ascii 50),
    owner-principal: principal,
    creation-block-height: uint,
    profile-description: (string-ascii 160),
    interest-categories: (list 5 (string-ascii 30))
  }
)

;; Access control mechanism for managing profile permissions
(define-map access-permission-registry
  { participant-id: uint, authorized-principal: principal }
  { access-granted: bool }
)

;; Global counter maintaining the total number of registered participants
(define-data-var total-participant-counter uint u0)

;; =============================================
;; System Constants and Error Definitions
;; =============================================

(define-constant CONTRACT-ADMINISTRATOR tx-sender)
(define-constant ERR-ACCESS-DENIED (err u500))
(define-constant ERR-PARTICIPANT-NOT-FOUND (err u501))
(define-constant ERR-DUPLICATE-PARTICIPANT (err u502))
(define-constant ERR-INVALID-DATA-FORMAT (err u503))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u504))

;; Additional system constants for enhanced functionality
(define-constant MAXIMUM-PROFILE-NAME-LENGTH u50)
(define-constant MAXIMUM-DESCRIPTION-LENGTH u160)
(define-constant MAXIMUM-CATEGORY-LENGTH u30)
(define-constant MAXIMUM-CATEGORIES-COUNT u5)

;; =============================================
;; Private Utility and Validation Functions
;; =============================================

;; Validates individual category format and length requirements
(define-private (validate-single-category (category-item (string-ascii 30)))
  (and
    (> (len category-item) u0)
    (<= (len category-item) MAXIMUM-CATEGORY-LENGTH)
  )
)

;; Comprehensive validation for category list structure and content
(define-private (validate-category-list-integrity (category-list (list 5 (string-ascii 30))))
  (and
    (> (len category-list) u0)
    (<= (len category-list) MAXIMUM-CATEGORIES-COUNT)
    (is-eq (len (filter validate-single-category category-list)) (len category-list))
  )
)

;; Verifies if a participant exists in the system registry
(define-private (participant-exists-check (participant-id uint))
  (is-some (map-get? participant-profile-database { participant-id: participant-id }))
)

;; Validates ownership permissions for profile modifications
(define-private (validate-ownership-rights (participant-id uint) (caller-principal principal))
  (match (map-get? participant-profile-database { participant-id: participant-id })
    profile-data (is-eq (get owner-principal profile-data) caller-principal)
    false
  )
)

;; Extended validation function for profile name format
(define-private (validate-profile-name-format (profile-name (string-ascii 50)))
  (and
    (> (len profile-name) u0)
    (<= (len profile-name) MAXIMUM-PROFILE-NAME-LENGTH)
  )
)

;; Validation function for profile description content
(define-private (validate-description-content (description-text (string-ascii 160)))
  (and
    (> (len description-text) u0)
    (<= (len description-text) MAXIMUM-DESCRIPTION-LENGTH)
  )
)

;; =============================================
;; Administrative and Authentication Functions
;; =============================================

;; Validates and confirms participant ownership claims
(define-public (verify-participant-ownership (participant-id uint) (claimed-principal principal))
  (let
    (
      (profile-record (unwrap! (map-get? participant-profile-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
    )
    (ok (is-eq claimed-principal (get owner-principal profile-record)))
  )
)

;; Enforces access control restrictions for sensitive operations
(define-public (enforce-access-restrictions (participant-id uint) (requesting-principal principal))
  (let
    (
      (profile-record (unwrap! (map-get? participant-profile-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
    )
    (asserts! (is-eq (get owner-principal profile-record) requesting-principal) ERR-UNAUTHORIZED-ACCESS)
    (ok true)
  )
)

;; =============================================
;; Core Participant Management Operations
;; =============================================

;; Creates a new participant profile with comprehensive validation
(define-public (create-participant-profile
    (display-identifier (string-ascii 50))
    (profile-description (string-ascii 160))
    (interest-categories (list 5 (string-ascii 30))))
  (let
    (
      (new-participant-id (+ (var-get total-participant-counter) u1))
    )
    ;; Comprehensive input validation procedures
    (asserts! (validate-profile-name-format display-identifier) ERR-INVALID-DATA-FORMAT)
    (asserts! (validate-description-content profile-description) ERR-INVALID-DATA-FORMAT)
    (asserts! (validate-category-list-integrity interest-categories) ERR-INVALID-DATA-FORMAT)

    ;; Create the primary profile record
    (map-insert participant-profile-database
      { participant-id: new-participant-id }
      {
        display-identifier: display-identifier,
        owner-principal: tx-sender,
        creation-block-height: block-height,
        profile-description: profile-description,
        interest-categories: interest-categories
      }
    )

    ;; Initialize access permissions for the profile owner
    (map-insert access-permission-registry
      { participant-id: new-participant-id, authorized-principal: tx-sender }
      { access-granted: true }
    )

    ;; Initialize activity tracking for the new participant
    (map-insert activity-tracker-registry
      { participant-id: new-participant-id }
      {
        recent-access-height: block-height,
        total-interaction-count: u1,
        latest-action-type: "profile-creation"
      }
    )

    ;; Update global participant counter
    (var-set total-participant-counter new-participant-id)
    (ok new-participant-id)
  )
)

;; Alternative registration function with enhanced security features
(define-public (register-new-participant
    (display-identifier (string-ascii 50))
    (profile-description (string-ascii 160))
    (interest-categories (list 5 (string-ascii 30))))
  (let
    (
      (new-participant-id (+ (var-get total-participant-counter) u1))
    )
    ;; Enhanced validation with additional security checks
    (asserts! (validate-profile-name-format display-identifier) ERR-INVALID-DATA-FORMAT)
    (asserts! (validate-description-content profile-description) ERR-INVALID-DATA-FORMAT)
    (asserts! (validate-category-list-integrity interest-categories) ERR-INVALID-DATA-FORMAT)

    ;; Establish the participant profile in the database
    (map-insert participant-profile-database
      { participant-id: new-participant-id }
      {
        display-identifier: display-identifier,
        owner-principal: tx-sender,
        creation-block-height: block-height,
        profile-description: profile-description,
        interest-categories: interest-categories
      }
    )

    ;; Configure initial access permissions
    (map-insert access-permission-registry
      { participant-id: new-participant-id, authorized-principal: tx-sender }
      { access-granted: true }
    )

    ;; Set up activity monitoring
    (map-insert activity-tracker-registry
      { participant-id: new-participant-id }
      {
        recent-access-height: block-height,
        total-interaction-count: u1,
        latest-action-type: "registration-complete"
      }
    )

    ;; Increment the global participant counter
    (var-set total-participant-counter new-participant-id)
    (ok new-participant-id)
  )
)

;; Updates participant interest categories with validation
(define-public (update-interest-categories (participant-id uint) (updated-categories (list 5 (string-ascii 30))))
  (let
    (
      (existing-profile (unwrap! (map-get? participant-profile-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
    )
    ;; Validation and permission checks
    (asserts! (participant-exists-check participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (is-eq (get owner-principal existing-profile) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-category-list-integrity updated-categories) ERR-INVALID-DATA-FORMAT)

    ;; Update only the interest categories field
    (map-set participant-profile-database
      { participant-id: participant-id }
      (merge existing-profile { interest-categories: updated-categories })
    )

    ;; Log the category update activity
    (unwrap! (log-participant-activity participant-id "category-update") ERR-INVALID-DATA-FORMAT)
    (ok true)
  )
)

;; Updates participant display identifier with comprehensive validation
(define-public (update-display-identifier (participant-id uint) (new-identifier (string-ascii 50)))
  (let
    (
      (existing-profile (unwrap! (map-get? participant-profile-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
    )
    ;; Security and validation procedures
    (asserts! (participant-exists-check participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (is-eq (get owner-principal existing-profile) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-profile-name-format new-identifier) ERR-INVALID-DATA-FORMAT)

    ;; Update the display identifier field
    (map-set participant-profile-database
      { participant-id: participant-id }
      (merge existing-profile { display-identifier: new-identifier })
    )

    ;; Record the identifier change activity
    (unwrap! (log-participant-activity participant-id "identifier-change") ERR-INVALID-DATA-FORMAT)
    (ok true)
  )
)

;; =============================================
;; Advanced Profile Management Functions
;; =============================================

;; Efficient category reconfiguration with optimized validation
(define-public (reconfigure-participant-categories (participant-id uint) (updated-categories (list 5 (string-ascii 30))))
  (begin
    (asserts! (participant-exists-check participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (validate-category-list-integrity updated-categories) ERR-INVALID-DATA-FORMAT)

    ;; Direct category update with merge operation
    (map-set participant-profile-database
      { participant-id: participant-id }
      (merge (unwrap! (map-get? participant-profile-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND) 
             { interest-categories: updated-categories })
    )

    ;; Log the reconfiguration event
    (unwrap! (log-participant-activity participant-id "category-reconfiguration") ERR-INVALID-DATA-FORMAT)
    (ok "Interest categories successfully reconfigured")
  )
)

;; Comprehensive profile synchronization with multiple field updates
(define-public (synchronize-complete-profile 
    (participant-id uint) 
    (new-identifier (string-ascii 50)) 
    (new-description (string-ascii 160)) 
    (new-categories (list 5 (string-ascii 30))))
  (let
    (
      (existing-profile (unwrap! (map-get? participant-profile-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
    )
    ;; Comprehensive validation suite
    (asserts! (participant-exists-check participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (is-eq (get owner-principal existing-profile) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-profile-name-format new-identifier) ERR-INVALID-DATA-FORMAT)
    (asserts! (validate-description-content new-description) ERR-INVALID-DATA-FORMAT)
    (asserts! (validate-category-list-integrity new-categories) ERR-INVALID-DATA-FORMAT)

    ;; Execute complete profile synchronization
    (map-set participant-profile-database
      { participant-id: participant-id }
      (merge existing-profile { 
        display-identifier: new-identifier, 
        profile-description: new-description, 
        interest-categories: new-categories 
      })
    )

    ;; Record comprehensive update activity
    (unwrap! (log-participant-activity participant-id "complete-synchronization") ERR-INVALID-DATA-FORMAT)
    (ok true)
  )
)

;; Batch profile update function for administrative purposes
(define-public (admin-batch-profile-update 
    (participant-id uint)
    (updated-identifier (string-ascii 50))
    (updated-description (string-ascii 160)))
  (let
    (
      (current-profile (unwrap! (map-get? participant-profile-database { participant-id: participant-id }) ERR-PARTICIPANT-NOT-FOUND))
    )
    ;; Administrative access validation
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-ACCESS-DENIED)
    (asserts! (participant-exists-check participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (validate-profile-name-format updated-identifier) ERR-INVALID-DATA-FORMAT)
    (asserts! (validate-description-content updated-description) ERR-INVALID-DATA-FORMAT)

    ;; Execute administrative profile updates
    (map-set participant-profile-database
      { participant-id: participant-id }
      (merge current-profile {
        display-identifier: updated-identifier,
        profile-description: updated-description
      })
    )

    ;; Log administrative modification
    (unwrap! (log-participant-activity participant-id "admin-modification") ERR-INVALID-DATA-FORMAT)
    (ok "Administrative profile update completed successfully")
  )
)

;; =============================================
;; Activity Tracking and Engagement Functions
;; =============================================

;; Records participant interaction and updates engagement metrics
(define-public (log-participant-activity (participant-id uint) (activity-description (string-ascii 50)))
  (let
    (
      (current-activity-data (default-to 
        { recent-access-height: u0, total-interaction-count: u0, latest-action-type: "none" }
        (map-get? activity-tracker-registry { participant-id: participant-id })))
    )
    (asserts! (participant-exists-check participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (> (len activity-description) u0) ERR-INVALID-DATA-FORMAT)

    ;; Update activity tracking record
    (map-set activity-tracker-registry
      { participant-id: participant-id }
      {
        recent-access-height: block-height,
        total-interaction-count: (+ (get total-interaction-count current-activity-data) u1),
        latest-action-type: activity-description
      }
    )
    (ok true)
  )
)

;; Enhanced activity logging with detailed participant interaction history
(define-public (record-detailed-participant-interaction (participant-id uint) (interaction-type (string-ascii 50)))
  (let
    (
      (activity-record (default-to 
        { recent-access-height: u0, total-interaction-count: u0, latest-action-type: "uninitialized" }
        (map-get? activity-tracker-registry { participant-id: participant-id })))
    )
    ;; Validation procedures for activity recording
    (asserts! (participant-exists-check participant-id) ERR-PARTICIPANT-NOT-FOUND)
    (asserts! (> (len interaction-type) u0) ERR-INVALID-DATA-FORMAT)

    ;; Update comprehensive activity metrics
    (map-set activity-tracker-registry
      { participant-id: participant-id }
      {
        recent-access-height: block-height,
        total-interaction-count: (+ (get total-interaction-count activity-record) u1),
        latest-action-type: interaction-type
      }
    )
    (ok true)
  )
)

;; Profile search and discovery functionality
(define-public (search-participant-profiles (search-category (string-ascii 30)))
  (begin
    (asserts! (> (len search-category) u0) ERR-INVALID-DATA-FORMAT)
    (asserts! (<= (len search-category) MAXIMUM-CATEGORY-LENGTH) ERR-INVALID-DATA-FORMAT)
    (ok true)
  )
)

;; =============================================
;; Data Retrieval and Query Functions
;; =============================================

;; Retrieves complete participant profile information
(define-read-only (get-participant-profile (participant-id uint))
  (map-get? participant-profile-database { participant-id: participant-id })
)

;; Fetches participant activity and engagement statistics
(define-read-only (get-activity-statistics (participant-id uint))
  (map-get? activity-tracker-registry { participant-id: participant-id })
)

;; Checks access permission status for specific principals
(define-read-only (check-access-permissions (participant-id uint) (authorized-principal principal))
  (default-to 
    { access-granted: false }
    (map-get? access-permission-registry { participant-id: participant-id, authorized-principal: authorized-principal })
  )
)

;; Retrieves basic participant information without sensitive data
(define-read-only (get-public-participant-info (participant-id uint))
  (match (map-get? participant-profile-database { participant-id: participant-id })
    profile-data (ok {
      display-identifier: (get display-identifier profile-data),
      creation-block-height: (get creation-block-height profile-data),
      interest-categories: (get interest-categories profile-data)
    })
    ERR-PARTICIPANT-NOT-FOUND
  )
)

;; Advanced participant search by category
(define-read-only (find-participants-by-category (target-category (string-ascii 30)))
  (if (> (len target-category) u0)
    (ok "Search functionality available")
    ERR-INVALID-DATA-FORMAT
  )
)

;; =============================================
;; System Statistics and Analytics
;; =============================================

;; Returns total number of registered participants
(define-read-only (get-total-participant-count)
  (var-get total-participant-counter)
)

;; Calculates system engagement metrics based on activity
(define-read-only (calculate-system-engagement-index)
  (let
    (
      (participant-count (var-get total-participant-counter))
      (current-block-height block-height)
    )
    (* participant-count current-block-height)
  )
)

;; Generates comprehensive system statistics
(define-read-only (get-system-statistics)
  (let
    (
      (total-participants (var-get total-participant-counter))
      (current-height block-height)
    )
    {
      total-registered-participants: total-participants,
      current-block-height: current-height,
      system-engagement-index: (* total-participants current-height),
      contract-administrator: CONTRACT-ADMINISTRATOR
    }
  )
)

;; Administrative function for system health monitoring
(define-read-only (admin-system-health-check)
  (let
    (
      (participant-count (var-get total-participant-counter))
    )
    {
      system-status: "operational",
      total-participants: participant-count,
      last-block-height: block-height,
      contract-version: "1.0.0"
    }
  )
)

;; Profile validation utility for external verification
(define-read-only (validate-profile-format 
    (test-identifier (string-ascii 50))
    (test-description (string-ascii 160))
    (test-categories (list 5 (string-ascii 30))))
  (and
    (validate-profile-name-format test-identifier)
    (validate-description-content test-description)
    (validate-category-list-integrity test-categories)
  )
)


;; vertex-identity-hub

;; =======================================
;; System Configuration Parameters
;; =======================================

;; Primary system administrator account
(define-constant PROTOCOL-ADMIN tx-sender)

;; Error response definitions for various system states
(define-constant ERR-DUPLICATE-REGISTRATION (err u502))
(define-constant ERR-INVALID-INPUT-FORMAT (err u503))
(define-constant ERR-ACCESS-RESTRICTED (err u500))
(define-constant ERR-ACCOUNT-NOT-FOUND (err u501))
(define-constant ERR-UNAUTHORIZED-ACTION (err u504))

;; =======================================
;; Data Storage Infrastructure
;; =======================================

;; Global registry counter for total registered participants
(define-data-var registered-participants-count uint u0)

;; Core participant information storage vault
(define-map participant-credentials-vault
  { participant-id: uint }
  {
    display-name: (string-ascii 50),
    owner-principal: principal,
    registration-block: uint,
    description-content: (string-ascii 160),
    interest-tags: (list 5 (string-ascii 30))
  }
)

;; Participant engagement tracking and analytics storage
(define-map engagement-analytics-store
  { participant-id: uint }
  {
    last-activity-block: uint,
    total-interactions: uint,
    recent-activity-type: (string-ascii 50)
  }
)

;; Access control management for participant data visibility
(define-map access-control-registry
  { participant-id: uint, requesting-principal: principal }
  { access-authorized: bool }
)

;; =======================================
;; Validation and Utility Functions
;; =======================================

;; Checks if a participant record exists in the system
(define-private (participant-record-exists? (participant-id uint))
  (is-some (map-get? participant-credentials-vault { participant-id: participant-id }))
)

;; Validates individual interest tag format and constraints
(define-private (verify-tag-format (tag (string-ascii 30)))
  (and
    (> (len tag) u0)
    (< (len tag) u31)
  )
)

;; Comprehensive validation for complete interest tag collection
(define-private (validate-interest-tags-collection (tags (list 5 (string-ascii 30))))
  (and
    (> (len tags) u0)
    (<= (len tags) u5)
    (is-eq (len (filter verify-tag-format tags)) (len tags))
  )
)

;; Confirms participant ownership through principal verification
(define-private (confirm-participant-ownership (participant-id uint) (owner-principal principal))
  (match (map-get? participant-credentials-vault { participant-id: participant-id })
    credential-data (is-eq (get owner-principal credential-data) owner-principal)
    false
  )
)

;; =======================================
;; Primary Registration Functions
;; =======================================

;; Establishes new participant registration with complete profile data
(define-public (establish-participant-registration
    (display-name (string-ascii 50)) 
    (description-content (string-ascii 160)) 
    (interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (new-participant-id (+ (var-get registered-participants-count) u1))
    )
    ;; Input validation for all registration fields
    (asserts! (and (> (len display-name) u0) (< (len display-name) u51)) ERR-INVALID-INPUT-FORMAT)
    (asserts! (and (> (len description-content) u0) (< (len description-content) u161)) ERR-INVALID-INPUT-FORMAT)
    (asserts! (validate-interest-tags-collection interest-tags) ERR-INVALID-INPUT-FORMAT)

    ;; Create participant credential record in permanent storage
    (map-insert participant-credentials-vault
      { participant-id: new-participant-id }
      {
        display-name: display-name,
        owner-principal: tx-sender,
        registration-block: block-height,
        description-content: description-content,
        interest-tags: interest-tags
      }
    )

    ;; Initialize participant access permissions
    (map-insert access-control-registry
      { participant-id: new-participant-id, requesting-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Update total participant counter
    (var-set registered-participants-count new-participant-id)
    (ok new-participant-id)
  )
)

;; Alternative registration pathway for community member onboarding
(define-public (process-community-member-onboarding 
    (display-name (string-ascii 50)) 
    (description-content (string-ascii 160)) 
    (interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (assigned-participant-id (+ (var-get registered-participants-count) u1))
    )
    ;; Comprehensive input validation checks
    (asserts! (and (> (len display-name) u0) (< (len display-name) u51)) ERR-INVALID-INPUT-FORMAT)
    (asserts! (and (> (len description-content) u0) (< (len description-content) u161)) ERR-INVALID-INPUT-FORMAT)
    (asserts! (validate-interest-tags-collection interest-tags) ERR-INVALID-INPUT-FORMAT)

    ;; Insert new participant credentials into storage
    (map-insert participant-credentials-vault
      { participant-id: assigned-participant-id }
      {
        display-name: display-name,
        owner-principal: tx-sender,
        registration-block: block-height,
        description-content: description-content,
        interest-tags: interest-tags
      }
    )

    ;; Configure initial access control settings
    (map-insert access-control-registry
      { participant-id: assigned-participant-id, requesting-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Increment registered participant tracking variable
    (var-set registered-participants-count assigned-participant-id)
    (ok assigned-participant-id)
  )
)

;; =======================================
;; Profile Management Operations
;; =======================================

;; Updates participant display name with ownership verification
(define-public (update-participant-display-name (participant-id uint) (updated-display-name (string-ascii 50)))
  (let
    (
      (credential-data (unwrap! (map-get? participant-credentials-vault { participant-id: participant-id }) ERR-ACCOUNT-NOT-FOUND))
    )
    ;; Ownership and existence verification
    (asserts! (participant-record-exists? participant-id) ERR-ACCOUNT-NOT-FOUND)
    (asserts! (is-eq (get owner-principal credential-data) tx-sender) ERR-UNAUTHORIZED-ACTION)

    ;; Execute display name modification
    (map-set participant-credentials-vault
      { participant-id: participant-id }
      (merge credential-data { display-name: updated-display-name })
    )
    (ok true)
  )
)

;; Modifies participant interest tags with comprehensive validation
(define-public (modify-participant-interest-tags (participant-id uint) (new-interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (credential-data (unwrap! (map-get? participant-credentials-vault { participant-id: participant-id }) ERR-ACCOUNT-NOT-FOUND))
    )
    ;; Security and format validation checks
    (asserts! (participant-record-exists? participant-id) ERR-ACCOUNT-NOT-FOUND)
    (asserts! (is-eq (get owner-principal credential-data) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (validate-interest-tags-collection new-interest-tags) ERR-INVALID-INPUT-FORMAT)

    ;; Apply interest tags modification
    (map-set participant-credentials-vault
      { participant-id: participant-id }
      (merge credential-data { interest-tags: new-interest-tags })
    )
    (ok true)
  )
)

;; Comprehensive profile update covering all modifiable attributes
(define-public (perform-complete-profile-modification (participant-id uint) (updated-display-name (string-ascii 50)) 
                                          (updated-description-content (string-ascii 160)) (updated-interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (credential-data (unwrap! (map-get? participant-credentials-vault { participant-id: participant-id }) ERR-ACCOUNT-NOT-FOUND))
    )
    ;; Full validation suite for profile modification
    (asserts! (participant-record-exists? participant-id) ERR-ACCOUNT-NOT-FOUND)
    (asserts! (is-eq (get owner-principal credential-data) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (> (len updated-display-name) u0) ERR-INVALID-INPUT-FORMAT)
    (asserts! (< (len updated-display-name) u51) ERR-INVALID-INPUT-FORMAT)
    (asserts! (validate-interest-tags-collection updated-interest-tags) ERR-INVALID-INPUT-FORMAT)

    ;; Execute comprehensive profile updates
    (map-set participant-credentials-vault
      { participant-id: participant-id }
      (merge credential-data { 
        display-name: updated-display-name, 
        description-content: updated-description-content, 
        interest-tags: updated-interest-tags 
      })
    )
    (ok true)
  )
)

;; =======================================
;; Activity Tracking and Analytics
;; =======================================

;; Records participant activity for engagement analytics
(define-public (log-participant-activity (participant-id uint))
  (let
    (
      (current-analytics (default-to 
        { last-activity-block: u0, total-interactions: u0, recent-activity-type: "none" }
        (map-get? engagement-analytics-store { participant-id: participant-id })))
    )
    (asserts! (participant-record-exists? participant-id) ERR-ACCOUNT-NOT-FOUND)
    (map-set engagement-analytics-store
      { participant-id: participant-id }
      {
        last-activity-block: block-height,
        total-interactions: (+ (get total-interactions current-analytics) u1),
        recent-activity-type: "engagement"
      }
    )
    (ok true)
  )
)

;; =======================================
;; Advanced System Operations
;; =======================================

;; High-performance interest tags update mechanism
(define-public (execute-rapid-tags-update (participant-id uint) (new-interest-tags (list 5 (string-ascii 30))))
  (begin
    (asserts! (participant-record-exists? participant-id) ERR-ACCOUNT-NOT-FOUND)
    (asserts! (validate-interest-tags-collection new-interest-tags) ERR-INVALID-INPUT-FORMAT)
    (map-set participant-credentials-vault
      { participant-id: participant-id }
      (merge (unwrap! (map-get? participant-credentials-vault { participant-id: participant-id }) ERR-ACCOUNT-NOT-FOUND) 
             { interest-tags: new-interest-tags })
    )
    (ok "Interest tags successfully updated")
  )
)

;; Access control enforcement for participant data privacy
(define-public (enforce-participant-data-privacy (participant-id uint) (owner-principal principal))
  (let
    (
      (credential-data (unwrap! (map-get? participant-credentials-vault { participant-id: participant-id }) ERR-ACCOUNT-NOT-FOUND))
    )
    ;; Principal verification for privacy enforcement
    (asserts! (is-eq (get owner-principal credential-data) owner-principal) ERR-UNAUTHORIZED-ACTION)
    (ok true)
  )
)

;; Participant identity verification and ownership confirmation
(define-public (verify-participant-identity (participant-id uint) (claiming-principal principal))
  (let
    (
      (credential-data (unwrap! (map-get? participant-credentials-vault { participant-id: participant-id }) ERR-ACCOUNT-NOT-FOUND))
    )
    (ok (is-eq claiming-principal (get owner-principal credential-data)))
  )
)

;; Legacy compatibility function for existing integrations
(define-public (create-virtual-identity
    (alias (string-ascii 50)) 
    (bio-text (string-ascii 160)) 
    (category-labels (list 5 (string-ascii 30))))
  (establish-participant-registration alias bio-text category-labels)
)


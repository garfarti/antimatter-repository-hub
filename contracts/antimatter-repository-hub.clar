;; antimatter-repository-hub

;; ========================================
;; ERROR CONSTANTS
;; ========================================

(define-constant ERR_ARTIFACT_NOT_FOUND (err u401))
(define-constant ERR_DUPLICATE_ARTIFACT (err u402))
(define-constant ERR_INVALID_IDENTIFIER (err u403))
(define-constant ERR_MASS_OUT_OF_RANGE (err u404))
(define-constant ERR_ACCESS_DENIED (err u405))
(define-constant ERR_ORIGIN_INVALID (err u406))
(define-constant ERR_NOT_AUTHORIZED (err u407))
(define-constant ERR_VIEW_RESTRICTED (err u408))
(define-constant ERR_TOKEN_MISMATCH (err u409))
(define-constant ERR_PRINCIPAL_INVALID (err u410))
(define-constant ERR_ALREADY_BOOKMARKED (err u411))
(define-constant ERR_BOOKMARK_NOT_FOUND (err u412))

;; ========================================
;; ADMIN AUTHORITY
;; ========================================

(define-constant REGISTRY_ADMINISTRATOR tx-sender)

;; ========================================
;; COUNTER VARIABLES
;; ========================================

(define-data-var registry-artifact-count uint u0)

;; ========================================
;; CORE DATA STRUCTURES
;; ========================================

(define-map quantum-artifacts
  { artifact-id: uint }
  {
    artifact-title: (string-ascii 64),
    guardian: principal,
    weight-in-grams: uint,
    genesis-block: uint,
    origin-coordinates: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    taxonomy-tags: (list 10 (string-ascii 32))
  }
)

(define-map guardian-bookmarks
  { guardian: principal, artifact: uint }
  {
    bookmark-created-block: uint,
    bookmark-modified-block: uint
  }
)

(define-map visibility-grants
  { artifact: uint, observer: principal }
  {
    visibility-enabled: bool,
    authorized-by: principal,
    authorization-block: uint
  }
)

;; ========================================
;; PRIVATE HELPER FUNCTIONS
;; ========================================

(define-private (artifact-exists-check (artifact-id uint))
  (is-some (map-get? quantum-artifacts { artifact-id: artifact-id }))
)

(define-private (verify-guardian-status (artifact-id uint) (account principal))
  (match (map-get? quantum-artifacts { artifact-id: artifact-id })
    artifact-data (is-eq (get guardian artifact-data) account)
    false
  )
)

(define-private (principal-validation-check (account principal))
  (not (is-eq account 'ST000000000000000000002AMW42H))
)

(define-private (observer-has-visibility (artifact-id uint) (account principal))
  (match (map-get? visibility-grants { artifact: artifact-id, observer: account })
    grant-record (get visibility-enabled grant-record)
    false
  )
)

(define-private (bookmark-status-check (artifact-id uint) (account principal))
  (is-some (map-get? guardian-bookmarks { guardian: account, artifact: artifact-id }))
)

(define-private (fetch-artifact-weight (artifact-id uint))
  (default-to u0 
    (get weight-in-grams 
      (map-get? quantum-artifacts { artifact-id: artifact-id })
    )
  )
)

;; ========================================
;; TAG VALIDATION LOGIC
;; ========================================

(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

;; ========================================
;; ARTIFACT REGISTRATION
;; ========================================

(define-public (register-quantum-artifact (title (string-ascii 64)) (weight uint) (origin (string-ascii 32)) 
                                          (notes (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get registry-artifact-count) u1))
    )
    (asserts! (> (len title) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len title) u65) ERR_INVALID_IDENTIFIER)
    (asserts! (> weight u0) ERR_MASS_OUT_OF_RANGE)
    (asserts! (< weight u1000000000) ERR_MASS_OUT_OF_RANGE)
    (asserts! (> (len origin) u0) ERR_ORIGIN_INVALID)
    (asserts! (< (len origin) u33) ERR_ORIGIN_INVALID)
    (asserts! (> (len notes) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len notes) u129) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-tag-collection tags) ERR_INVALID_IDENTIFIER)

    (map-insert quantum-artifacts
      { artifact-id: next-artifact-id }
      {
        artifact-title: title,
        guardian: tx-sender,
        weight-in-grams: weight,
        genesis-block: block-height,
        origin-coordinates: origin,
        metadata-notes: notes,
        taxonomy-tags: tags
      }
    )

    (map-insert visibility-grants
      { artifact: next-artifact-id, observer: tx-sender }
      { 
        visibility-enabled: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )

    (var-set registry-artifact-count next-artifact-id)
    (ok next-artifact-id)
  )
)

;; ========================================
;; ARTIFACT UPDATES
;; ========================================

(define-public (modify-artifact-metadata (artifact-id uint) (updated-title (string-ascii 64)) (updated-weight uint) 
                                          (updated-origin (string-ascii 32)) (updated-notes (string-ascii 128)) 
                                          (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (current-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (is-eq (get guardian current-artifact) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len updated-title) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len updated-title) u65) ERR_INVALID_IDENTIFIER)
    (asserts! (> updated-weight u0) ERR_MASS_OUT_OF_RANGE)
    (asserts! (< updated-weight u1000000000) ERR_MASS_OUT_OF_RANGE)
    (asserts! (> (len updated-origin) u0) ERR_ORIGIN_INVALID)
    (asserts! (< (len updated-origin) u33) ERR_ORIGIN_INVALID)
    (asserts! (> (len updated-notes) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len updated-notes) u129) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-tag-collection updated-tags) ERR_INVALID_IDENTIFIER)

    (map-set quantum-artifacts
      { artifact-id: artifact-id }
      (merge current-artifact { 
        artifact-title: updated-title, 
        weight-in-grams: updated-weight, 
        origin-coordinates: updated-origin, 
        metadata-notes: updated-notes, 
        taxonomy-tags: updated-tags 
      })
    )
    (ok true)
  )
)

(define-public (remove-artifact-entry (artifact-id uint))
  (let
    (
      (target-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (is-eq (get guardian target-artifact) tx-sender) ERR_ACCESS_DENIED)

    (map-delete quantum-artifacts { artifact-id: artifact-id })
    (ok true)
  )
)

;; ========================================
;; GUARDIAN TRANSFER
;; ========================================

(define-public (reassign-guardian-role (artifact-id uint) (successor-guardian principal))
  (let
    (
      (current-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (verify-guardian-status artifact-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq successor-guardian tx-sender)) ERR_TOKEN_MISMATCH)
    (asserts! (principal-validation-check successor-guardian) ERR_PRINCIPAL_INVALID)

    (map-set quantum-artifacts
      { artifact-id: artifact-id }
      (merge current-artifact { guardian: successor-guardian })
    )

    (map-set visibility-grants
      { artifact: artifact-id, observer: successor-guardian }
      {
        visibility-enabled: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; BOOKMARK OPERATIONS
;; ========================================

(define-public (create-artifact-bookmark (artifact-id uint))
  (let
    (
      (referenced-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (observer-has-visibility artifact-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (not (bookmark-status-check artifact-id tx-sender)) ERR_ALREADY_BOOKMARKED)

    (map-insert guardian-bookmarks
      { guardian: tx-sender, artifact: artifact-id }
      {
        bookmark-created-block: block-height,
        bookmark-modified-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (delete-artifact-bookmark (artifact-id uint))
  (let
    (
      (referenced-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (bookmark-status-check artifact-id tx-sender) ERR_BOOKMARK_NOT_FOUND)

    (map-delete guardian-bookmarks { guardian: tx-sender, artifact: artifact-id })
    (ok true)
  )
)

;; ========================================
;; VISIBILITY MANAGEMENT
;; ========================================

(define-public (authorize-observer-access (artifact-id uint) (target-observer principal))
  (let
    (
      (referenced-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (verify-guardian-status artifact-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq target-observer tx-sender)) ERR_TOKEN_MISMATCH)

    (map-set visibility-grants
      { artifact: artifact-id, observer: target-observer }
      { 
        visibility-enabled: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-observer-access (artifact-id uint) (target-observer principal))
  (let
    (
      (referenced-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
      (existing-grant (unwrap! (map-get? visibility-grants { artifact: artifact-id, observer: target-observer }) ERR_ACCESS_DENIED))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (verify-guardian-status artifact-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq target-observer tx-sender)) ERR_TOKEN_MISMATCH)

    (map-delete visibility-grants { artifact: artifact-id, observer: target-observer })

    (if (bookmark-status-check artifact-id target-observer)
      (map-delete guardian-bookmarks { guardian: target-observer, artifact: artifact-id })
      true
    )
    (ok true)
  )
)

(define-public (reset-all-visibility-grants (artifact-id uint))
  (let
    (
      (referenced-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (verify-guardian-status artifact-id tx-sender) ERR_ACCESS_DENIED)

    (map-set visibility-grants
      { artifact: artifact-id, observer: tx-sender }
      { 
        visibility-enabled: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; INTEGRITY VERIFICATION
;; ========================================

(define-public (run-artifact-integrity-scan (artifact-id uint))
  (let
    (
      (scanned-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
      (guardian-grant (map-get? visibility-grants { artifact: artifact-id, observer: (get guardian scanned-artifact) }))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (verify-guardian-status artifact-id tx-sender) ERR_ACCESS_DENIED)

    (asserts! (is-some guardian-grant) ERR_VIEW_RESTRICTED)
    (asserts! (and (> (len (get artifact-title scanned-artifact)) u0) (< (len (get artifact-title scanned-artifact)) u65)) ERR_INVALID_IDENTIFIER)
    (asserts! (and (> (get weight-in-grams scanned-artifact) u0) (< (get weight-in-grams scanned-artifact) u1000000000)) ERR_MASS_OUT_OF_RANGE)
    (asserts! (and (> (len (get origin-coordinates scanned-artifact)) u0) (< (len (get origin-coordinates scanned-artifact)) u33)) ERR_ORIGIN_INVALID)
    (asserts! (and (> (len (get metadata-notes scanned-artifact)) u0) (< (len (get metadata-notes scanned-artifact)) u129)) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-tag-collection (get taxonomy-tags scanned-artifact)) ERR_INVALID_IDENTIFIER)

    (ok true)
  )
)

;; ========================================
;; SECURITY VALIDATION
;; ========================================

(define-public (execute-security-validation (artifact-id uint) (challenge-code uint) (operation-label (string-ascii 32)))
  (let
    (
      (validated-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
      (grant-info (unwrap! (map-get? visibility-grants { artifact: artifact-id, observer: tx-sender }) ERR_VIEW_RESTRICTED))
      (hash-result (+ artifact-id block-height (get weight-in-grams validated-artifact)))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (observer-has-visibility artifact-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (> (len operation-label) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len operation-label) u33) ERR_INVALID_IDENTIFIER)
    (asserts! (> challenge-code u0) ERR_TOKEN_MISMATCH)

    (asserts! (is-eq (mod hash-result u1000) (mod challenge-code u1000)) ERR_TOKEN_MISMATCH)

    (map-set visibility-grants
      { artifact: artifact-id, observer: tx-sender }
      (merge grant-info { authorization-block: block-height })
    )

    (ok hash-result)
  )
)

;; ========================================
;; AUDIT TRAIL LOGGING
;; ========================================

(define-public (log-audit-event (artifact-id uint) (event-category (string-ascii 32)) (event-summary (string-ascii 96)))
  (let
    (
      (audited-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (observer-has-visibility artifact-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (> (len event-category) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len event-category) u33) ERR_INVALID_IDENTIFIER)
    (asserts! (> (len event-summary) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len event-summary) u97) ERR_INVALID_IDENTIFIER)

    (map-set visibility-grants
      { artifact: artifact-id, observer: tx-sender }
      { 
        visibility-enabled: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )

    (ok block-height)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE
;; ========================================

(define-public (override-guardian-assignment (artifact-id uint) (override-guardian principal) (justification (string-ascii 64)))
  (let
    (
      (override-artifact (unwrap! (map-get? quantum-artifacts { artifact-id: artifact-id }) ERR_ARTIFACT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender REGISTRY_ADMINISTRATOR) ERR_ACCESS_DENIED)
    (asserts! (artifact-exists-check artifact-id) ERR_ARTIFACT_NOT_FOUND)
    (asserts! (principal-validation-check override-guardian) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len justification) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len justification) u65) ERR_INVALID_IDENTIFIER)
    (asserts! (not (is-eq override-guardian (get guardian override-artifact))) ERR_TOKEN_MISMATCH)

    (map-set quantum-artifacts
      { artifact-id: artifact-id }
      (merge override-artifact { guardian: override-guardian })
    )

    (map-set visibility-grants
      { artifact: artifact-id, observer: override-guardian }
      {
        visibility-enabled: true,
        authorized-by: REGISTRY_ADMINISTRATOR,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)


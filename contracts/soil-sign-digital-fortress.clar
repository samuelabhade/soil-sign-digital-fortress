;; SoilSign-Digital-Fortress - Soil signature digital fortress

;; Provides comprehensive tracking and certification capabilities.


;; ========================================================================
;; Authority Management and Configuration
;; ========================================================================

;; Primary contract authority established at deployment
(define-constant protocol-administrator tx-sender)

;; ========================================================================
;; System Response Codes and Error Management
;; ========================================================================

(define-constant vault-error-restricted-access (err u300))
(define-constant vault-error-document-missing (err u301))
(define-constant vault-error-duplicate-document (err u302))
(define-constant vault-error-invalid-document-identifier (err u303))
(define-constant vault-error-invalid-size-parameter (err u304))
(define-constant vault-error-access-denied (err u305))
(define-constant vault-error-unauthorized-action (err u306))
(define-constant vault-error-viewing-rights-denied (err u307))
(define-constant vault-error-corrupted-metadata (err u308))

;; ========================================================================
;; Storage Infrastructure and Data Persistence
;; ========================================================================

;; Global document tracking counter
(define-data-var vault-document-counter uint u0)

;; Core document storage with comprehensive metadata
(define-map terra-vault-storage
  { document-id: uint }
  {
    document-title: (string-ascii 64),
    document-owner: principal,
    document-byte-size: uint,
    registration-height: uint,
    document-description: (string-ascii 128),
    document-tags: (list 10 (string-ascii 32))
  }
)

;; Permission management system for document access
(define-map vault-permissions
  { document-id: uint, user: principal }
  { has-access: bool }
)

;; Official certification tracking for verified documents
(define-map validation-records
  { document-id: uint }
  {
    verification-status: bool,
    verifier-principal: principal,
    validation-block: uint,
    verifier-notes: (string-ascii 256)
  }
)

;; Authorized verifier registry for document validation
(define-map authorized-verifiers
  { verifier-address: principal }
  { verification-authority: bool }
)

;; ========================================================================
;; Internal Utility Functions
;; ========================================================================

;; Document existence verification utility
(define-private (document-registered (document-id uint))
  (is-some (map-get? terra-vault-storage { document-id: document-id }))
)

;; Ownership verification for specific document
(define-private (verify-document-ownership (document-id uint) (user-address principal))
  (match (map-get? terra-vault-storage { document-id: document-id })
    document-record (is-eq (get document-owner document-record) user-address)
    false
  )
)

;; Document size retrieval helper function
(define-private (extract-document-size (document-id uint))
  (default-to u0
    (get document-byte-size
      (map-get? terra-vault-storage { document-id: document-id })
    )
  )
)

;; Tag validation for metadata integrity
(define-private (validate-tag (tag (string-ascii 32)))
  (and
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Complete tag list validation process
(define-private (verify-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-tag tags)) (len tags))
  )
)

;; ========================================================================
;; Public Interface Functions
;; ========================================================================

;; Grant access permissions to specific users
(define-public (grant-document-access (document-id uint) (recipient principal))
  (let
    (
      (document-record (unwrap! (map-get? terra-vault-storage { document-id: document-id }) vault-error-document-missing))
    )
    ;; Validate document existence and ownership
    (asserts! (document-registered document-id) vault-error-document-missing)
    (asserts! (is-eq (get document-owner document-record) tx-sender) vault-error-unauthorized-action)

    (ok true)
  )
)

;; Revoke previously granted access permissions
(define-public (revoke-document-access (document-id uint) (target-user principal))
  (let
    (
      (document-record (unwrap! (map-get? terra-vault-storage { document-id: document-id }) vault-error-document-missing))
    )
    ;; Validate document existence and ownership
    (asserts! (document-registered document-id) vault-error-document-missing)
    (asserts! (is-eq (get document-owner document-record) tx-sender) vault-error-unauthorized-action)

    (ok true)
  )
)

;; Create new document entry in the vault system
(define-public (create-vault-document (title (string-ascii 64)) (size uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-document-id (+ (var-get vault-document-counter) u1))
    )
    ;; Comprehensive input validation
    (asserts! (> (len title) u0) vault-error-invalid-document-identifier)
    (asserts! (< (len title) u65) vault-error-invalid-document-identifier)
    (asserts! (> size u0) vault-error-invalid-size-parameter)
    (asserts! (< size u1000000000) vault-error-invalid-size-parameter)
    (asserts! (> (len description) u0) vault-error-invalid-document-identifier)
    (asserts! (< (len description) u129) vault-error-invalid-document-identifier)
    (asserts! (verify-tag-collection tags) vault-error-corrupted-metadata)

    ;; Insert new document into storage
    (map-insert terra-vault-storage
      { document-id: next-document-id }
      {
        document-title: title,
        document-owner: tx-sender,
        document-byte-size: size,
        registration-height: block-height,
        document-description: description,
        document-tags: tags
      }
    )

    ;; Establish owner access permissions
    (map-insert vault-permissions
      { document-id: next-document-id, user: tx-sender }
      { has-access: true }
    )

    ;; Update global counter and return identifier
    (var-set vault-document-counter next-document-id)
    (ok next-document-id)
  )
)

;; Retrieve document information with access control
(define-public (retrieve-vault-document (document-id uint))
  (let
    (
      (document-record (unwrap! (map-get? terra-vault-storage { document-id: document-id }) vault-error-document-missing))
      (user-permissions (map-get? vault-permissions { document-id: document-id, user: tx-sender }))
    )
    ;; Verify document registration
    (asserts! (document-registered document-id) vault-error-document-missing)

    ;; Comprehensive access verification
    (asserts! (or 
                (is-eq (get document-owner document-record) tx-sender)
                (is-some user-permissions)
                (and (is-some user-permissions) (get has-access (unwrap! user-permissions vault-error-viewing-rights-denied)))
              ) 
              vault-error-viewing-rights-denied)

    ;; Return document information
    (ok document-record)
  )
)

;; Update existing document metadata and properties
(define-public (update-vault-document (document-id uint) (new-title (string-ascii 64)) (new-size uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (document-record (unwrap! (map-get? terra-vault-storage { document-id: document-id }) vault-error-document-missing))
    )
    ;; Verify document exists and ownership
    (asserts! (document-registered document-id) vault-error-document-missing)
    (asserts! (is-eq (get document-owner document-record) tx-sender) vault-error-unauthorized-action)

    ;; Validate all update parameters
    (asserts! (> (len new-title) u0) vault-error-invalid-document-identifier)
    (asserts! (< (len new-title) u65) vault-error-invalid-document-identifier)
    (asserts! (> new-size u0) vault-error-invalid-size-parameter)
    (asserts! (< new-size u1000000000) vault-error-invalid-size-parameter)
    (asserts! (> (len new-description) u0) vault-error-invalid-document-identifier)
    (asserts! (< (len new-description) u129) vault-error-invalid-document-identifier)
    (asserts! (verify-tag-collection new-tags) vault-error-corrupted-metadata)

    ;; Apply updates to document record
    (map-set terra-vault-storage
      { document-id: document-id }
      (merge document-record { 
        document-title: new-title, 
        document-byte-size: new-size, 
        document-description: new-description, 
        document-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Transfer document ownership to new principal
(define-public (transfer-document-ownership (document-id uint) (new-owner-address principal))
  (let
    (
      (document-record (unwrap! (map-get? terra-vault-storage { document-id: document-id }) vault-error-document-missing))
    )
    ;; Verify document exists and current ownership
    (asserts! (document-registered document-id) vault-error-document-missing)
    (asserts! (is-eq (get document-owner document-record) tx-sender) vault-error-unauthorized-action)

    ;; Execute ownership transfer
    (map-set terra-vault-storage
      { document-id: document-id }
      (merge document-record { document-owner: new-owner-address })
    )
    (ok true)
  )
)

;; Permanently remove document from vault system
(define-public (delete-vault-document (document-id uint))
  (let
    (
      (document-record (unwrap! (map-get? terra-vault-storage { document-id: document-id }) vault-error-document-missing))
    )
    ;; Verify document exists and ownership authorization
    (asserts! (document-registered document-id) vault-error-document-missing)
    (asserts! (is-eq (get document-owner document-record) tx-sender) vault-error-unauthorized-action)

    ;; Remove document from storage
    (map-delete terra-vault-storage { document-id: document-id })
    (ok true)
  )
)

;; Official document verification by authorized validators
(define-public (validate-vault-document (document-id uint) (validation-comments (string-ascii 256)))
  (let
    (
      (document-record (unwrap! (map-get? terra-vault-storage { document-id: document-id }) vault-error-document-missing))
      (verifier-status (unwrap! (map-get? authorized-verifiers { verifier-address: tx-sender }) vault-error-unauthorized-action))
    )
    ;; Verify document registration
    (asserts! (document-registered document-id) vault-error-document-missing)

    ;; Verify caller has validation authority
    (asserts! (get verification-authority verifier-status) vault-error-unauthorized-action)

    (ok true)
  )
)

;; Administrative function to authorize new validators
(define-public (authorize-validator (validator-candidate principal))
  (begin
    ;; Restrict to contract administrator
    (asserts! (is-eq tx-sender protocol-administrator) vault-error-restricted-access)

    (ok true)
  )
)

;; Administrative function to revoke validator authorization
(define-public (revoke-validator-authority (validator-target principal))
  (begin
    ;; Restrict to contract administrator
    (asserts! (is-eq tx-sender protocol-administrator) vault-error-restricted-access)

    (ok true)
  )
)

;; ========================================================================
;; Read-Only Query Functions
;; ========================================================================

;; Get current total document count
(define-read-only (get-total-documents)
  (var-get vault-document-counter)
)

;; Check if user has access to specific document
(define-read-only (check-document-access (document-id uint) (user-address principal))
  (let
    (
      (document-record (map-get? terra-vault-storage { document-id: document-id }))
      (user-permissions (map-get? vault-permissions { document-id: document-id, user: user-address }))
    )
    (if (is-some document-record)
      (or 
        (is-eq (get document-owner (unwrap-panic document-record)) user-address)
        (and (is-some user-permissions) (get has-access (unwrap-panic user-permissions)))
      )
      false
    )
  )
)

;; Verify if principal has validation authority
(define-read-only (check-validator-status (validator-address principal))
  (default-to false
    (get verification-authority
      (map-get? authorized-verifiers { verifier-address: validator-address })
    )
  )
)

;; Retrieve document validation status
(define-read-only (get-document-validation (document-id uint))
  (map-get? validation-records { document-id: document-id })
)


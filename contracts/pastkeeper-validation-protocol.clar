;; PastKeeper-Validation-Network -   blockchain-based solution for documenting, verifying, and managing
;; historical objects and their provenance through decentralized custody tracking
;; Built with robust authentication mechanisms and granular access control

;; =========================================================
;; Section 1: System Constants and Response Codes
;; =========================================================

;; Response codes for system operations and error handling
(define-constant response-item-missing (err u410))
(define-constant response-record-conflict (err u411))
(define-constant response-invalid-name (err u412))
(define-constant response-admin-required (err u413))
(define-constant response-permission-denied (err u414))
(define-constant response-malformed-metadata (err u415))
(define-constant response-inadequate-dimensions (err u416))
(define-constant response-forbidden-operation (err u417))
(define-constant response-corrupted-input (err u418))

;; =========================================================
;; Section 2: Administrative Control Variables
;; =========================================================

;; System administrator with full protocol privileges
(define-constant system-administrator tx-sender)

;; Global counter for tracking total registered heritage items
(define-data-var heritage-item-sequence uint u0)

;; =========================================================
;; Section 3: Core Data Architecture
;; =========================================================

;; Master registry for heritage item documentation
(define-map legacy-item-registry
  { item-sequence-id: uint }
  {
    item-designation: (string-ascii 64),
    designated-guardian: principal,
    physical-dimensions: uint,
    registration-height: uint,
    comprehensive-details: (string-ascii 128),
    category-labels: (list 10 (string-ascii 32))
  }
)

;; Registry of certified heritage authentication specialists
(define-map certified-validation-experts
  { validation-specialist: principal }
  { certification-status: bool }
)

;; Historical record of item authenticity verifications
(define-map provenance-validation-log
  { item-sequence-id: uint }
  {
    authenticity-confirmed: bool,
    validating-expert: principal,
    validation-block-height: uint,
    expert-commentary: (string-ascii 256)
  }
)

;; Access control matrix for heritage item viewing privileges
(define-map item-access-authorization
  { item-sequence-id: uint, authorized-party: principal }
  { access-granted: bool }
)

;; =========================================================
;; Section 4: Internal Helper Functions
;; =========================================================

;; Extracts physical dimensions from heritage item record
(define-private (extract-item-dimensions (item-sequence-id uint))
  (default-to u0
    (get physical-dimensions
      (map-get? legacy-item-registry { item-sequence-id: item-sequence-id })
    )
  )
)

;; Validates category label format and constraints
(define-private (validate-category-label (label (string-ascii 32)))
  (and
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Comprehensive validation of complete category label collection
(define-private (verify-label-collection (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter validate-category-label labels)) (len labels))
  )
)

;; Confirms heritage item registration status
(define-private (confirm-item-registration (item-sequence-id uint))
  (is-some (map-get? legacy-item-registry { item-sequence-id: item-sequence-id }))
)

;; Verifies guardian authority for specified heritage item
(define-private (verify-guardian-authority (item-sequence-id uint) (guardian-account principal))
  (match (map-get? legacy-item-registry { item-sequence-id: item-sequence-id })
    item-record (is-eq (get designated-guardian item-record) guardian-account)
    false
  )
)

;; =========================================================
;; Section 5: Heritage Item Registration Functions
;; =========================================================

;; Registers new heritage item with comprehensive documentation
(define-public (register-heritage-item 
                (designation (string-ascii 64)) 
                (dimensions uint) 
                (details (string-ascii 128)) 
                (labels (list 10 (string-ascii 32))))
  (let
    (
      (next-item-id (+ (var-get heritage-item-sequence) u1))
    )
    ;; Input validation for all parameters
    (asserts! (> (len designation) u0) response-invalid-name)
    (asserts! (< (len designation) u65) response-invalid-name)
    (asserts! (> dimensions u0) response-inadequate-dimensions)
    (asserts! (< dimensions u1000000000) response-inadequate-dimensions)
    (asserts! (> (len details) u0) response-invalid-name)
    (asserts! (< (len details) u129) response-invalid-name)
    (asserts! (verify-label-collection labels) response-malformed-metadata)

    ;; Create comprehensive heritage item record
    (map-insert legacy-item-registry
      { item-sequence-id: next-item-id }
      {
        item-designation: designation,
        designated-guardian: tx-sender,
        physical-dimensions: dimensions,
        registration-height: block-height,
        comprehensive-details: details,
        category-labels: labels
      }
    )

    ;; Grant automatic access rights to registrant
    (map-insert item-access-authorization
      { item-sequence-id: next-item-id, authorized-party: tx-sender }
      { access-granted: true }
    )

    ;; Update global sequence counter
    (var-set heritage-item-sequence next-item-id)

    ;; Return newly assigned identifier
    (ok next-item-id)
  )
)

;; Modifies existing heritage item documentation parameters
(define-public (modify-item-documentation 
                (item-sequence-id uint) 
                (updated-designation (string-ascii 64)) 
                (updated-dimensions uint) 
                (updated-details (string-ascii 128)) 
                (updated-labels (list 10 (string-ascii 32))))
  (let
    (
      (current-record (unwrap! (map-get? legacy-item-registry { item-sequence-id: item-sequence-id }) response-item-missing))
    )
    ;; Verify item existence and guardian authorization
    (asserts! (confirm-item-registration item-sequence-id) response-item-missing)
    (asserts! (is-eq (get designated-guardian current-record) tx-sender) response-forbidden-operation)

    ;; Validate all modification parameters
    (asserts! (> (len updated-designation) u0) response-invalid-name)
    (asserts! (< (len updated-designation) u65) response-invalid-name)
    (asserts! (> updated-dimensions u0) response-inadequate-dimensions)
    (asserts! (< updated-dimensions u1000000000) response-inadequate-dimensions)
    (asserts! (> (len updated-details) u0) response-invalid-name)
    (asserts! (< (len updated-details) u129) response-invalid-name)
    (asserts! (verify-label-collection updated-labels) response-malformed-metadata)

    ;; Apply comprehensive record modifications
    (map-set legacy-item-registry
      { item-sequence-id: item-sequence-id }
      (merge current-record { 
        item-designation: updated-designation, 
        physical-dimensions: updated-dimensions, 
        comprehensive-details: updated-details, 
        category-labels: updated-labels 
      })
    )

    (ok true)
  )
)

;; Transfers guardianship responsibilities to designated successor
(define-public (transfer-guardianship-rights (item-sequence-id uint) (successor-guardian principal))
  (let
    (
      (item-record (unwrap! (map-get? legacy-item-registry { item-sequence-id: item-sequence-id }) response-item-missing))
    )
    ;; Verify item registration and current guardian authority
    (asserts! (confirm-item-registration item-sequence-id) response-item-missing)
    (asserts! (is-eq (get designated-guardian item-record) tx-sender) response-forbidden-operation)

    ;; Execute guardianship transfer with record update
    (map-set legacy-item-registry
      { item-sequence-id: item-sequence-id }
      (merge item-record { designated-guardian: successor-guardian })
    )

    (ok true)
  )
)

;; Permanently removes heritage item from registry system
(define-public (deregister-heritage-item (item-sequence-id uint))
  (let
    (
      (item-record (unwrap! (map-get? legacy-item-registry { item-sequence-id: item-sequence-id }) response-item-missing))
    )
    ;; Confirm item existence and guardian authorization
    (asserts! (confirm-item-registration item-sequence-id) response-item-missing)
    (asserts! (is-eq (get designated-guardian item-record) tx-sender) response-forbidden-operation)

    ;; Execute permanent registry removal
    (map-delete legacy-item-registry { item-sequence-id: item-sequence-id })

    (ok true)
  )
)

;; =========================================================
;; Section 6: Access Permission Management System
;; =========================================================

;; Removes viewing privileges from specified party
(define-public (withdraw-access-privileges (item-sequence-id uint) (restricted-party principal))
  (let
    (
      (item-record (unwrap! (map-get? legacy-item-registry { item-sequence-id: item-sequence-id }) response-item-missing))
    )
    ;; Validate item registration and guardian authority
    (asserts! (confirm-item-registration item-sequence-id) response-item-missing)
    (asserts! (is-eq (get designated-guardian item-record) tx-sender) response-forbidden-operation)
    (asserts! (not (is-eq restricted-party tx-sender)) response-invalid-name)

    ;; Execute access privilege removal
    (map-delete item-access-authorization { item-sequence-id: item-sequence-id, authorized-party: restricted-party })

    (ok true)
  )
)

;; Processes access request for heritage item documentation
(define-public (access-heritage-documentation (item-sequence-id uint))
  (let
    (
      (item-record (unwrap! (map-get? legacy-item-registry { item-sequence-id: item-sequence-id }) response-item-missing))
      (authorization-status (map-get? item-access-authorization { item-sequence-id: item-sequence-id, authorized-party: tx-sender }))
    )
    ;; Verify item registration status
    (asserts! (confirm-item-registration item-sequence-id) response-item-missing)

    ;; Comprehensive authorization verification process
    (asserts! (or 
                (is-eq (get designated-guardian item-record) tx-sender)
                (is-some authorization-status)
                (and (is-some authorization-status) (get access-granted (unwrap! authorization-status response-permission-denied)))
              ) 
              response-permission-denied)

    ;; Return complete item documentation upon authorization
    (ok item-record)
  )
)

;; =========================================================
;; Section 7: Provenance Authentication Infrastructure
;; =========================================================

;; Executes professional authentication of heritage item provenance
(define-public (certify-item-authenticity (item-sequence-id uint) (professional-assessment (string-ascii 256)))
  (let
    (
      (item-record (unwrap! (map-get? legacy-item-registry { item-sequence-id: item-sequence-id }) response-item-missing))
      (expert-credentials (unwrap! (map-get? certified-validation-experts { validation-specialist: tx-sender }) response-forbidden-operation))
    )
    ;; Confirm item registration in system
    (asserts! (confirm-item-registration item-sequence-id) response-item-missing)

    ;; Verify expert certification status
    (asserts! (get certification-status expert-credentials) response-forbidden-operation)

    (ok true)
  )
)


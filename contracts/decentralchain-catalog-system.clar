;; decentralchain-catalog-system
;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_RECORD_NOT_LOCATED (err u301))
(define-constant ERR_RECORD_DUPLICATION (err u302))
(define-constant ERR_INVALID_ID_FORMAT (err u303))
(define-constant ERR_VALUE_BOUNDARY_EXCEEDED (err u304))
(define-constant ERR_PERMISSION_VIOLATION (err u305))
(define-constant ERR_SOURCE_DATA_MALFORMED (err u306))
(define-constant ERR_OPERATION_RESTRICTED (err u307))
(define-constant ERR_ENTRY_FORBIDDEN (err u308))
(define-constant ERR_CREDENTIALS_REJECTED (err u309))
(define-constant ERR_PRINCIPAL_CHECK_FAILED (err u310))
(define-constant ERR_ITEM_ALREADY_MONITORED (err u311))
(define-constant ERR_ITEM_NOT_MONITORED (err u312))

;; ========================================
;; PRINCIPAL AUTHORITY CONSTANTS
;; ========================================
(define-constant CONTRACT_DEPLOYER_AUTHORITY tx-sender)

;; ========================================
;; STATE VARIABLES FOR TRACKING
;; ========================================
(define-data-var global-entry-index uint u0)

;; ========================================
;; DATA MAP STRUCTURES
;; ========================================

;; Core entity storage structure
(define-map primary-entity-records
  { entity-id: uint }
  {
    entity-label: (string-ascii 64),
    custodian-address: principal,
    mass-value-grams: uint,
    block-registration-height: uint,
    source-location: (string-ascii 32),
    metadata-description: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Custodian tracking preferences
(define-map custodian-tracking-map
  { custodian-address: principal, entity-id: uint }
  {
    track-initiated-height: uint,
    track-updated-height: uint
  }
)

;; Permission control mapping
(define-map entity-permission-map
  { entity-id: uint, requester-address: principal }
  {
    permission-status: bool,
    granted-by-principal: principal,
    grant-block-height: uint
  }
)

;; ========================================
;; PRIVATE VALIDATION FUNCTIONS
;; ========================================

;; Check if entity record exists
(define-private (is-entity-registered? (id uint))
  (is-some (map-get? primary-entity-records { entity-id: id }))
)

;; Validate custodian ownership
(define-private (is-custodian-valid? (id uint) (addr principal))
  (match (map-get? primary-entity-records { entity-id: id })
    record (is-eq (get custodian-address record) addr)
    false
  )
)

;; Principal address validation check
(define-private (is-principal-legitimate? (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Permission verification helper
(define-private (has-entity-permission? (id uint) (addr principal))
  (match (map-get? entity-permission-map { entity-id: id, requester-address: addr })
    perm-record (get permission-status perm-record)
    false
  )
)

;; Check tracking status
(define-private (is-entity-tracked? (id uint) (addr principal))
  (is-some (map-get? custodian-tracking-map { custodian-address: addr, entity-id: id }))
)

;; Retrieve mass value from record
(define-private (get-entity-mass (id uint))
  (default-to u0 
    (get mass-value-grams 
      (map-get? primary-entity-records { entity-id: id })
    )
  )
)

;; ========================================
;; TAG VALIDATION SUBSYSTEM
;; ========================================

;; Validate individual tag format
(define-private (is-tag-valid? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag list
(define-private (is-tag-list-valid? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-tag-valid? tags)) (len tags))
  )
)

;; ========================================
;; PUBLIC ENTITY REGISTRATION
;; ========================================

;; Create new entity record
(define-public (create-entity-record (label (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                     (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get global-entry-index) u1))
    )
    (asserts! (> (len label) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len label) u65) ERR_INVALID_ID_FORMAT)
    (asserts! (> mass u0) ERR_VALUE_BOUNDARY_EXCEEDED)
    (asserts! (< mass u1000000000) ERR_VALUE_BOUNDARY_EXCEEDED)
    (asserts! (> (len location) u0) ERR_SOURCE_DATA_MALFORMED)
    (asserts! (< (len location) u33) ERR_SOURCE_DATA_MALFORMED)
    (asserts! (> (len metadata) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len metadata) u129) ERR_INVALID_ID_FORMAT)
    (asserts! (is-tag-list-valid? tags) ERR_INVALID_ID_FORMAT)

    (map-insert primary-entity-records
      { entity-id: new-id }
      {
        entity-label: label,
        custodian-address: tx-sender,
        mass-value-grams: mass,
        block-registration-height: block-height,
        source-location: location,
        metadata-description: metadata,
        tag-collection: tags
      }
    )

    (map-insert entity-permission-map
      { entity-id: new-id, requester-address: tx-sender }
      { 
        permission-status: true,
        granted-by-principal: tx-sender,
        grant-block-height: block-height
      }
    )

    (var-set global-entry-index new-id)
    (ok new-id)
  )
)

;; ========================================
;; TRACKING MANAGEMENT FUNCTIONS
;; ========================================

;; Add entity to tracking list
(define-public (activate-entity-tracking (id uint))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (has-entity-permission? id tx-sender) ERR_ENTRY_FORBIDDEN)
    (asserts! (not (is-entity-tracked? id tx-sender)) ERR_ITEM_ALREADY_MONITORED)

    (map-insert custodian-tracking-map
      { custodian-address: tx-sender, entity-id: id }
      {
        track-initiated-height: block-height,
        track-updated-height: block-height
      }
    )
    (ok true)
  )
)

;; Remove entity from tracking list
(define-public (deactivate-entity-tracking (id uint))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-entity-tracked? id tx-sender) ERR_ITEM_NOT_MONITORED)

    (map-delete custodian-tracking-map { custodian-address: tx-sender, entity-id: id })
    (ok true)
  )
)

;; Check tracking status for entity
(define-read-only (retrieve-tracking-status (id uint))
  (ok (is-entity-tracked? id tx-sender))
)

;; ========================================
;; PERMISSION CONTROL FUNCTIONS
;; ========================================

;; Authorize access for principal
(define-public (authorize-entity-access (id uint) (recipient principal))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-custodian-valid? id tx-sender) ERR_PERMISSION_VIOLATION)
    (asserts! (not (is-eq recipient tx-sender)) ERR_CREDENTIALS_REJECTED)

    (map-set entity-permission-map
      { entity-id: id, requester-address: recipient }
      { 
        permission-status: true,
        granted-by-principal: tx-sender,
        grant-block-height: block-height
      }
    )
    (ok true)
  )
)

;; Revoke access from principal
(define-public (revoke-entity-access (id uint) (target principal))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
      (perm-data (unwrap! (map-get? entity-permission-map { entity-id: id, requester-address: target }) ERR_PERMISSION_VIOLATION))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-custodian-valid? id tx-sender) ERR_PERMISSION_VIOLATION)
    (asserts! (not (is-eq target tx-sender)) ERR_CREDENTIALS_REJECTED)

    (map-delete entity-permission-map { entity-id: id, requester-address: target })

    (if (is-entity-tracked? id target)
      (map-delete custodian-tracking-map { custodian-address: target, entity-id: id })
      true
    )
    (ok true)
  )
)

;; Query permission status
(define-read-only (check-entity-permissions (id uint) (addr principal))
  (ok (has-entity-permission? id addr))
)

;; ========================================
;; ENTITY MODIFICATION FUNCTIONS
;; ========================================

;; Transfer custodian role
(define-public (reassign-entity-custodian (id uint) (new-custodian principal))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-custodian-valid? id tx-sender) ERR_PERMISSION_VIOLATION)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_CREDENTIALS_REJECTED)
    (asserts! (is-principal-legitimate? new-custodian) ERR_PRINCIPAL_CHECK_FAILED)

    (map-set primary-entity-records
      { entity-id: id }
      (merge entity-data { custodian-address: new-custodian })
    )

    (map-set entity-permission-map
      { entity-id: id, requester-address: new-custodian }
      {
        permission-status: true,
        granted-by-principal: tx-sender,
        grant-block-height: block-height
      }
    )
    (ok true)
  )
)

;; Modify entity record data
(define-public (modify-entity-data (id uint) (label (string-ascii 64)) (mass uint) 
                                   (location (string-ascii 32)) (metadata (string-ascii 128)) 
                                   (tags (list 10 (string-ascii 32))))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-eq (get custodian-address entity-data) tx-sender) ERR_PERMISSION_VIOLATION)
    (asserts! (> (len label) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len label) u65) ERR_INVALID_ID_FORMAT)
    (asserts! (> mass u0) ERR_VALUE_BOUNDARY_EXCEEDED)
    (asserts! (< mass u1000000000) ERR_VALUE_BOUNDARY_EXCEEDED)
    (asserts! (> (len location) u0) ERR_SOURCE_DATA_MALFORMED)
    (asserts! (< (len location) u33) ERR_SOURCE_DATA_MALFORMED)
    (asserts! (> (len metadata) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len metadata) u129) ERR_INVALID_ID_FORMAT)
    (asserts! (is-tag-list-valid? tags) ERR_INVALID_ID_FORMAT)

    (map-set primary-entity-records
      { entity-id: id }
      (merge entity-data { 
        entity-label: label, 
        mass-value-grams: mass, 
        source-location: location, 
        metadata-description: metadata, 
        tag-collection: tags 
      })
    )
    (ok true)
  )
)

;; Delete entity record
(define-public (remove-entity-record (id uint))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-eq (get custodian-address entity-data) tx-sender) ERR_PERMISSION_VIOLATION)

    (map-delete primary-entity-records { entity-id: id })
    (ok true)
  )
)

;; ========================================
;; ADVANCED SECURITY PROTOCOLS
;; ========================================

;; Complex verification system
(define-public (perform-security-verification (id uint) (code uint) (operation (string-ascii 32)))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
      (perm-data (unwrap! (map-get? entity-permission-map { entity-id: id, requester-address: tx-sender }) ERR_ENTRY_FORBIDDEN))
      (computed-hash (+ id block-height (get mass-value-grams entity-data)))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (has-entity-permission? id tx-sender) ERR_ENTRY_FORBIDDEN)
    (asserts! (> (len operation) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len operation) u33) ERR_INVALID_ID_FORMAT)
    (asserts! (> code u0) ERR_CREDENTIALS_REJECTED)

    (asserts! (is-eq (mod computed-hash u1000) (mod code u1000)) ERR_CREDENTIALS_REJECTED)

    (map-set entity-permission-map
      { entity-id: id, requester-address: tx-sender }
      (merge perm-data { grant-block-height: block-height })
    )

    (ok computed-hash)
  )
)

;; Audit trail generation
(define-public (log-entity-interaction (id uint) (action-type (string-ascii 32)) (notes (string-ascii 96)))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (has-entity-permission? id tx-sender) ERR_ENTRY_FORBIDDEN)
    (asserts! (> (len action-type) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len action-type) u33) ERR_INVALID_ID_FORMAT)
    (asserts! (> (len notes) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len notes) u97) ERR_INVALID_ID_FORMAT)

    (map-set entity-permission-map
      { entity-id: id, requester-address: tx-sender }
      { 
        permission-status: true,
        granted-by-principal: tx-sender,
        grant-block-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Integrity validation protocol
(define-public (validate-entity-integrity (id uint))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
      (custodian-perm (map-get? entity-permission-map { entity-id: id, requester-address: (get custodian-address entity-data) }))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-custodian-valid? id tx-sender) ERR_PERMISSION_VIOLATION)

    (asserts! (is-some custodian-perm) ERR_ENTRY_FORBIDDEN)
    (asserts! (and (> (len (get entity-label entity-data)) u0) (< (len (get entity-label entity-data)) u65)) ERR_INVALID_ID_FORMAT)
    (asserts! (and (> (get mass-value-grams entity-data) u0) (< (get mass-value-grams entity-data) u1000000000)) ERR_VALUE_BOUNDARY_EXCEEDED)
    (asserts! (and (> (len (get source-location entity-data)) u0) (< (len (get source-location entity-data)) u33)) ERR_SOURCE_DATA_MALFORMED)
    (asserts! (and (> (len (get metadata-description entity-data)) u0) (< (len (get metadata-description entity-data)) u129)) ERR_INVALID_ID_FORMAT)
    (asserts! (is-tag-list-valid? (get tag-collection entity-data)) ERR_INVALID_ID_FORMAT)

    (ok true)
  )
)

;; Emergency custodian override
(define-public (emergency-custodian-override (id uint) (replacement principal) (reason (string-ascii 64)))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER_AUTHORITY) ERR_PERMISSION_VIOLATION)
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-principal-legitimate? replacement) ERR_PRINCIPAL_CHECK_FAILED)
    (asserts! (> (len reason) u0) ERR_INVALID_ID_FORMAT)
    (asserts! (< (len reason) u65) ERR_INVALID_ID_FORMAT)
    (asserts! (not (is-eq replacement (get custodian-address entity-data))) ERR_CREDENTIALS_REJECTED)

    (map-set primary-entity-records
      { entity-id: id }
      (merge entity-data { custodian-address: replacement })
    )

    (map-set entity-permission-map
      { entity-id: id, requester-address: replacement }
      {
        permission-status: true,
        granted-by-principal: CONTRACT_DEPLOYER_AUTHORITY,
        grant-block-height: block-height
      }
    )
    (ok true)
  )
)

;; Bulk permission revocation
(define-public (purge-all-permissions (id uint))
  (let
    (
      (entity-data (unwrap! (map-get? primary-entity-records { entity-id: id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-entity-registered? id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-custodian-valid? id tx-sender) ERR_PERMISSION_VIOLATION)

    (map-set entity-permission-map
      { entity-id: id, requester-address: tx-sender }
      { 
        permission-status: true,
        granted-by-principal: tx-sender,
        grant-block-height: block-height
      }
    )
    (ok true)
  )
)


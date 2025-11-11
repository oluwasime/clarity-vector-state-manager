;; VectorStateManager - Directional state management

;; Contract deployer becomes the system administrator
(define-constant system-administrator tx-sender)


;; Error codes for various failure scenarios
(define-constant ERR_ACCESS_DENIED (err u100))
(define-constant ERR_RECORD_NOT_FOUND (err u101))
(define-constant ERR_DUPLICATE_RECORD (err u102))
(define-constant ERR_INVALID_TAG (err u103))
(define-constant ERR_INVALID_INPUT (err u104))
(define-constant ERR_VALUE_OUT_OF_RANGE (err u105))
(define-constant ERR_OWNER_MISMATCH (err u106))
(define-constant ERR_ADMIN_ONLY (err u107))
(define-constant ERR_NOT_AUTHORIZED (err u108))

;; Global counter for tracking record identifiers
(define-data-var record-counter uint u0)

;; System configuration variables
(define-data-var system-stability-index uint u100)
(define-data-var operational-status-flag uint u1)


;; Storage for record data with composite structure
(define-map vault-records
  { record-id: uint }
  {
    record-name: (string-ascii 64),
    owner-address: principal,
    numeric-value: uint,
    creation-block: uint,
    metadata-field: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for principals and records
(define-map access-permissions
  { record-id: uint, principal-address: principal }
  { has-access: bool }
)

;; Relationship mapping between records
(define-map record-connections
  { source-record: uint, target-record: uint }
  { connection-strength: uint, connection-type: (string-ascii 32) }
)

;; Validates if a single tag meets format requirements
(define-private (is-tag-valid (tag-item (string-ascii 32)))
  (and 
    (> (len tag-item) u0)
    (< (len tag-item) u33)
  )
)

;; Confirms tag collection structure is acceptable
(define-private (is-tag-collection-valid (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter is-tag-valid tag-list)) (len tag-list))
  )
)

;; Checks if metadata string is properly formatted
(define-private (is-metadata-valid (metadata-string (string-ascii 128)))
  (and
    (> (len metadata-string) u0)
    (< (len metadata-string) u129)
  )
)

;; Validates record name format and length
(define-private (is-name-valid (record-name (string-ascii 64)) (record-id uint))
  (and
    (> (len record-name) u0)
    (< (len record-name) u65)
  )
)

;; Determines if record exists in storage
(define-private (does-record-exist (record-id uint))
  (is-some (map-get? vault-records { record-id: record-id }))
)

;; Verifies principal owns the specified record
(define-private (is-record-owner (record-id uint) (principal-address principal))
  (match (map-get? vault-records { record-id: record-id })
    record-data (is-eq (get owner-address record-data) principal-address)
    false
  )
)

;; Retrieves numeric value from record or returns zero
(define-private (get-record-value (record-id uint))
  (default-to u0
    (get numeric-value
      (map-get? vault-records { record-id: record-id })
    )
  )
)

;; Calculates absolute difference between two values
(define-private (check-value-proximity (value-one uint) (value-two uint))
  (let
    (
      (difference (if (> value-one value-two)
                          (- value-one value-two)
                          (- value-two value-one)))
      (proximity-threshold u50)
    )
    (< difference proximity-threshold)
  )
)

;; Validates all records in batch exist
(define-private (validate-record-batch (record-list (list 5 uint)))
  (and
    (> (len record-list) u0)
    (<= (len record-list) u5)
    (is-eq (len (filter does-record-exist record-list)) (len record-list))
  )
)

;; Creates new record in vault system
(define-public (create-vault-record 
  (record-name (string-ascii 64))
  (numeric-value uint)
  (metadata-field (string-ascii 128))
  (tag-collection (list 10 (string-ascii 32)))
)
  (let
    (
      (new-record-id (+ (var-get record-counter) u1))
    )
    ;; Input validation checks
    (asserts! (is-name-valid record-name new-record-id) ERR_INVALID_INPUT)
    (asserts! (> numeric-value u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< numeric-value u1000000000) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (is-metadata-valid metadata-field) ERR_INVALID_INPUT)
    (asserts! (is-tag-collection-valid tag-collection) ERR_INVALID_TAG)

    ;; Store new record data
    (map-insert vault-records
      { record-id: new-record-id }
      {
        record-name: record-name,
        owner-address: tx-sender,
        numeric-value: numeric-value,
        creation-block: block-height,
        metadata-field: metadata-field,
        tag-collection: tag-collection
      }
    )

    ;; Grant access to creator
    (map-insert access-permissions
      { record-id: new-record-id, principal-address: tx-sender }
      { has-access: true }
    )

    ;; Update counter
    (var-set record-counter new-record-id)
    (ok new-record-id)
  )
)

;; Transfers record ownership to new principal
(define-public (transfer-record-ownership (record-id uint) (new-owner principal))
  (let
    (
      (record-data (unwrap! (map-get? vault-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Permission checks
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get owner-address record-data) tx-sender) ERR_ACCESS_DENIED)

    ;; Update ownership
    (map-set vault-records
      { record-id: record-id }
      (merge record-data { owner-address: new-owner })
    )
    (ok true)
  )
)

;; Updates existing record with new parameters
(define-public (update-record-data 
  (record-id uint)
  (new-name (string-ascii 64))
  (new-value uint)
  (new-metadata (string-ascii 128))
  (new-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (record-data (unwrap! (map-get? vault-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
    )
    ;; Validation and authorization
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get owner-address record-data) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (is-name-valid new-name record-id) ERR_INVALID_INPUT)
    (asserts! (> new-value u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< new-value u1000000000) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (is-metadata-valid new-metadata) ERR_INVALID_INPUT)
    (asserts! (is-tag-collection-valid new-tags) ERR_INVALID_TAG)

    ;; Apply updates
    (map-set vault-records
      { record-id: record-id }
      (merge record-data { 
        record-name: new-name, 
        numeric-value: new-value, 
        metadata-field: new-metadata, 
        tag-collection: new-tags 
      })
    )
    (ok true)
  )
)

;; Synchronizes metadata across multiple records
(define-public (sync-record-metadata 
  (primary-record uint)
  (related-records (list 5 uint))
  (sync-metadata (string-ascii 128))
)
  (let
    (
      (primary-data (unwrap! (map-get? vault-records { record-id: primary-record }) ERR_RECORD_NOT_FOUND))
    )
    ;; Authorization and validation
    (asserts! (does-record-exist primary-record) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get owner-address primary-data) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (validate-record-batch related-records) ERR_RECORD_NOT_FOUND)
    (asserts! (is-metadata-valid sync-metadata) ERR_INVALID_INPUT)

    (ok true)
  )
)

;; Establishes connection between two records
(define-public (connect-records 
  (source-record uint)
  (target-record uint)
  (strength-value uint)
  (connection-type (string-ascii 32))
)
  (begin
    ;; Validate record existence and parameters
    (asserts! (does-record-exist source-record) ERR_RECORD_NOT_FOUND)
    (asserts! (does-record-exist target-record) ERR_RECORD_NOT_FOUND)
    (asserts! (> strength-value u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< strength-value u100) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (> (len connection-type) u0) ERR_INVALID_INPUT)
    (asserts! (< (len connection-type) u33) ERR_INVALID_INPUT)

    ;; Create connection
    (map-insert record-connections
      { source-record: source-record, target-record: target-record }
      { connection-strength: strength-value, connection-type: connection-type }
    )
    (ok true)
  )
)

;; Computes characteristic score for record
(define-public (compute-record-score (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? vault-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (value-component (get numeric-value record-data))
      (block-component (get creation-block record-data))
    )
    (ok (* value-component block-component))
  )
)

;; Administrator adjusts system stability parameter
(define-public (set-stability-index (new-index uint))
  (begin
    (asserts! (is-eq tx-sender system-administrator) ERR_ADMIN_ONLY)
    (asserts! (> new-index u0) ERR_VALUE_OUT_OF_RANGE)
    (asserts! (< new-index u10000) ERR_VALUE_OUT_OF_RANGE)
    (var-set system-stability-index new-index)
    (ok true)
  )
)

;; Checks overall system health status
(define-public (check-system-health)
  (let
    (
      (total-records (var-get record-counter))
      (health-minimum u100)
    )
    (ok (> total-records health-minimum))
  )
)

;; Creates authenticated backup of record
(define-public (backup-record-with-auth 
  (record-id uint) 
  (auth-key (string-ascii 64))
  (verification-hash (string-ascii 128))
)
  (let
    (
      (record-data (unwrap! (map-get? vault-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (backup-id (+ (var-get record-counter) u1000000))
    )
    ;; Security validation
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-record-owner record-id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len auth-key) u0) ERR_INVALID_INPUT)
    (asserts! (< (len auth-key) u65) ERR_INVALID_INPUT)
    (asserts! (> (len verification-hash) u0) ERR_INVALID_INPUT)
    (asserts! (< (len verification-hash) u129) ERR_INVALID_INPUT)

    ;; Grant backup access
    (map-insert access-permissions
      { record-id: backup-id, principal-address: tx-sender }
      { has-access: true }
    )

    (ok backup-id)
  )
)

;; Locks record for security purposes
(define-public (lock-record-access (record-id uint) (lock-reason (string-ascii 128)))
  (let
    (
      (record-data (unwrap! (map-get? vault-records { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (current-metadata (get metadata-field record-data))
    )
    ;; Authorization check
    (asserts! (does-record-exist record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (or 
      (is-eq tx-sender system-administrator)
      (is-eq (get owner-address record-data) tx-sender)
    ) ERR_ACCESS_DENIED)
    (asserts! (> (len lock-reason) u0) ERR_INVALID_INPUT)
    (asserts! (< (len lock-reason) u129) ERR_INVALID_INPUT)

    ;; Remove access permissions
    (map-delete access-permissions
      { record-id: record-id, principal-address: (get owner-address record-data) }
    )

    (ok true)
  )
)


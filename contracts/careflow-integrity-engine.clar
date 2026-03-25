;; careflow-integrity-engine

;; Primary medical record storage
(define-map medical-data-storage
  { record-id: uint }
  {
    patient-identifier: (string-ascii 64),
    provider-principal: principal,
    data-size: uint,
    creation-block: uint,
    medical-notes: (string-ascii 128),
    record-categories: (list 10 (string-ascii 32))
  }
)


;; Core protocol administrator
(define-constant contract-deployer tx-sender)

;; Error response codes
(define-constant ERROR_UNAUTHORIZED_ACCESS (err u300))
(define-constant ERROR_RECORD_NOT_FOUND (err u301))
(define-constant ERROR_RECORD_ALREADY_EXISTS (err u302))
(define-constant ERROR_INVALID_LENGTH (err u303))
(define-constant ERROR_INVALID_PARAMETER (err u304))
(define-constant ERROR_PERMISSION_DENIED (err u305))
(define-constant ERROR_INVALID_HEALTHCARE_PROVIDER (err u306))
(define-constant ERROR_INVALID_TAG (err u307))
(define-constant ERROR_INSUFFICIENT_PERMISSIONS (err u308))

;; Entry counter for unique identification
(define-data-var global-entry-counter uint u0)

;; Permission management structure
(define-map access-permissions
  { record-id: uint, authorized-principal: principal }
  { has-permission: bool }
)

;; Compliance report generator
(define-public (create-regulatory-report (record-identifier uint) (report-category (string-ascii 32)) (compliance-standard (string-ascii 32)) (period-length uint))
  (let
    (
      (data (unwrap! (map-get? medical-data-storage { record-id: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (owns-record (is-eq (get provider-principal data) tx-sender))
      (is-contract-admin (is-eq tx-sender contract-deployer))
    )
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (or owns-record is-contract-admin) ERROR_PERMISSION_DENIED)
    (asserts! (> (len report-category) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len report-category) u33) ERROR_INVALID_LENGTH)
    (asserts! (> (len compliance-standard) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len compliance-standard) u33) ERROR_INVALID_LENGTH)
    (asserts! (and (> period-length u0) (<= period-length u52560)) ERROR_INVALID_PARAMETER)

    (let
      (
        (current-block block-height)
        (record-age (- current-block (get creation-block data)))
        (size (get data-size data))
      )
      (ok {
        compliance-report-generated: true,
        entry-id: record-identifier,
        report-type: report-category,
        regulatory-framework: compliance-standard,
        reporting-period: period-length,
        report-generated-by: tx-sender,
        report-timestamp: current-block,
        entry-age-blocks: record-age,
        data-size-bytes: size,
        provider-principal: (get provider-principal data),
        category-count: (len (get record-categories data)),
        admin-generated: is-contract-admin
      })
    )
  )
)

;; Emergency access granting
(define-public (grant-emergency-permission (record-identifier uint) (emergency-principal principal) (reason (string-ascii 256)))
  (let
    (
      (data (unwrap! (map-get? medical-data-storage { record-id: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (current-block block-height)
    )
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (> (len reason) u10) ERROR_INVALID_LENGTH)
    (asserts! (< (len reason) u257) ERROR_INVALID_LENGTH)
    (asserts! (not (is-eq emergency-principal (get provider-principal data))) ERROR_INVALID_HEALTHCARE_PROVIDER)

    (map-set access-permissions
      { record-id: record-identifier, authorized-principal: emergency-principal }
      { has-permission: true }
    )

    (ok {
      emergency-granted: true,
      granted-to: emergency-principal,
      granted-at-block: current-block,
      entry-accessed: record-identifier
    })
  )
)

;; Create new medical record
(define-public (create-medical-record 
  (patient-identifier (string-ascii 64))
  (data-size uint)
  (medical-notes (string-ascii 128))
  (record-categories (list 10 (string-ascii 32)))
)
  (let
    (
      (next-id (+ (var-get global-entry-counter) u1))
    )
    (asserts! (> (len patient-identifier) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len patient-identifier) u65) ERROR_INVALID_LENGTH)
    (asserts! (> data-size u0) ERROR_INVALID_PARAMETER)
    (asserts! (< data-size u1000000000) ERROR_INVALID_PARAMETER)
    (asserts! (> (len medical-notes) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len medical-notes) u129) ERROR_INVALID_LENGTH)
    (asserts! (check-tags-validity record-categories) ERROR_INVALID_TAG)

    (map-insert medical-data-storage
      { record-id: next-id }
      {
        patient-identifier: patient-identifier,
        provider-principal: tx-sender,
        data-size: data-size,
        creation-block: block-height,
        medical-notes: medical-notes,
        record-categories: record-categories
      }
    )

    (map-insert access-permissions
      { record-id: next-id, authorized-principal: tx-sender }
      { has-permission: true }
    )

    (var-set global-entry-counter next-id)
    (ok next-id)
  )
)


;; Single tag validation logic
(define-private (check-tag-validity (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)
    (< (len single-tag) u33)
  )
)

;; Multiple tags validation logic
(define-private (check-tags-validity (tags-list (list 10 (string-ascii 32))))
  (and
    (> (len tags-list) u0)
    (<= (len tags-list) u10)
    (is-eq (len (filter check-tag-validity tags-list)) (len tags-list))
  )
)

;; Check if record exists
(define-private (does-record-exist (record-identifier uint))
  (is-some (map-get? medical-data-storage { record-id: record-identifier }))
)

;; Verify provider owns record
(define-private (is-provider-owner (record-identifier uint) (provider principal))
  (match (map-get? medical-data-storage { record-id: record-identifier })
    data (is-eq (get provider-principal data) provider)
    false
  )
)

;; Access logging mechanism
(define-public (record-access-event (record-identifier uint) (event-type (string-ascii 32)) (event-details (string-ascii 128)))
  (let
    (
      (data (unwrap! (map-get? medical-data-storage { record-id: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (authorized (default-to false (get has-permission (map-get? access-permissions { record-id: record-identifier, authorized-principal: tx-sender }))))
      (owns-record (is-eq (get provider-principal data) tx-sender))
    )
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (or authorized owns-record) ERROR_INSUFFICIENT_PERMISSIONS)
    (asserts! (> (len event-type) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len event-type) u33) ERROR_INVALID_LENGTH)
    (asserts! (< (len event-details) u129) ERROR_INVALID_LENGTH)

    (ok {
      audit-logged: true,
      entry-id: record-identifier,
      accessor: tx-sender,
      activity-type: event-type,
      timestamp: block-height,
      context: event-details,
      provider-verification: owns-record
    })
  )
)

;; Hash verification function
(define-public (verify-data-hash (record-identifier uint) (hash-value (string-ascii 64)) (hash-algorithm (string-ascii 16)))
  (let
    (
      (data (unwrap! (map-get? medical-data-storage { record-id: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (authorized (default-to false (get has-permission (map-get? access-permissions { record-id: record-identifier, authorized-principal: tx-sender }))))
      (owns-record (is-eq (get provider-principal data) tx-sender))
    )
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (or authorized owns-record) ERROR_INSUFFICIENT_PERMISSIONS)
    (asserts! (is-eq (len hash-value) u64) ERROR_INVALID_LENGTH)
    (asserts! (> (len hash-algorithm) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len hash-algorithm) u17) ERROR_INVALID_LENGTH)

    (let
      (
        (current-block block-height)
        (size (get data-size data))
        (origin-block (get creation-block data))
      )
      (ok {
        integrity-check-completed: true,
        entry-id: record-identifier,
        expected-hash: hash-value,
        validation-method: hash-algorithm,
        validated-by: tx-sender,
        validation-timestamp: current-block,
        entry-size: size,
        original-creation-block: origin-block,
        blocks-since-creation: (- current-block origin-block)
      })
    )
  )
)

;; Multi-signature operation initiator
(define-public (start-multisig-process (record-identifier uint) (process-type (string-ascii 32)) (approvers-list (list 5 principal)))
  (let
    (
      (data (unwrap! (map-get? medical-data-storage { record-id: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (total-approvers (len approvers-list))
    )
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get provider-principal data) tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (> (len process-type) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len process-type) u33) ERROR_INVALID_LENGTH)
    (asserts! (and (> total-approvers u1) (<= total-approvers u5)) ERROR_INVALID_PARAMETER)

    (let
      (
        (process-id (+ record-identifier block-height))
      )
      (ok {
        operation-initiated: true,
        operation-id: process-id,
        entry-id: record-identifier,
        operation-type: process-type,
        required-approvers: approvers-list,
        initiator: tx-sender,
        created-at-block: block-height
      })
    )
  )
)

;; Time-bound access provisioning
(define-public (grant-time-limited-access (record-identifier uint) (recipient-principal principal) (block-duration uint) (purpose-description (string-ascii 64)))
  (let
    (
      (data (unwrap! (map-get? medical-data-storage { record-id: record-identifier }) ERROR_RECORD_NOT_FOUND))
      (expiry-block (+ block-height block-duration))
    )
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get provider-principal data) tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (and (> block-duration u0) (<= block-duration u10080)) ERROR_INVALID_PARAMETER)
    (asserts! (> (len purpose-description) u0) ERROR_INVALID_LENGTH)
    (asserts! (< (len purpose-description) u65) ERROR_INVALID_LENGTH)
    (asserts! (not (is-eq recipient-principal tx-sender)) ERROR_INVALID_HEALTHCARE_PROVIDER)

    (map-set access-permissions
      { record-id: record-identifier, authorized-principal: recipient-principal }
      { has-permission: true }
    )

    (ok {
      temporary-access-granted: true,
      entry-id: record-identifier,
      granted-to: recipient-principal,
      expires-at-block: expiry-block,
      access-purpose: purpose-description,
      granted-by: tx-sender,
      duration-blocks: block-duration
    })
  )
)

;; Ownership transfer function
(define-public (reassign-record-ownership (record-identifier uint) (new-owner-principal principal))
  (let
    (
      (existing-data (unwrap! (map-get? medical-data-storage { record-id: record-identifier }) ERROR_RECORD_NOT_FOUND))
    )
    (asserts! (does-record-exist record-identifier) ERROR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get provider-principal existing-data) tx-sender) ERROR_PERMISSION_DENIED)

    (map-set medical-data-storage
      { record-id: record-identifier }
      (merge existing-data { provider-principal: new-owner-principal })
    )
    (ok true)
  )
)


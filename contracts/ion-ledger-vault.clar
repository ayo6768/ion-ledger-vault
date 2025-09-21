;; ion-ledger-memory-chamber
;;

;; System Response Codes for Protocol Operations
(define-constant VAULT_ACCESS_DENIED (err u300))          ;; Custodial privilege required
(define-constant RECORD_NOT_FOUND (err u301))             ;; Chronicle retrieval failure  
(define-constant RECORD_ALREADY_EXISTS (err u302))        ;; Chronicle identifier conflict
(define-constant INVALID_SIZE_PARAMETER (err u303))       ;; String parameter violation
(define-constant INVALID_NUMERIC_VALUE (err u304))        ;; Quantitative parameter invalid
(define-constant UNAUTHORIZED_ACCESS (err u305))          ;; Nexus gatekeeper restriction
(define-constant IDENTITY_VERIFICATION_FAILED (err u306)) ;; Originator verification failed
(define-constant MALFORMED_METADATA (err u307))           ;; Tag structure validation error
(define-constant FORBIDDEN_OPERATION (err u308))          ;; Access control violation

;; Protocol Administrator Identity
(define-constant vault-administrator tx-sender) ;; Entity with supreme oversight capabilities

;; Global Record Counter for Unique Identification
(define-data-var total-records-stored uint u0) ;; Tracks chronicle proliferation within the nexus

;; Permission Matrix for Record Access Control
(define-map viewer-permissions
  { record-id: uint, viewer-address: principal }
  { has-access: bool } ;; Determines observation privileges for specific chronicle
)

;; Primary Data Vault for Record Storage
(define-map data-vault
  { record-id: uint }
  {
    title: (string-ascii 64),                    ;; Primary identifier for chronicle
    owner: principal,                            ;; Cryptographic identity of chronicle originator
    size: uint,                                  ;; Dimensional measurement of chronicle data
    created-at: uint,                            ;; Temporal marker of chronicle creation
    description: (string-ascii 128),             ;; Supplementary chronicle metadata
    labels: (list 10 (string-ascii 32))         ;; Categorical classification system
  }
)

;; Internal Helper Functions for Data Validation

;; Check if a record exists in the vault
(define-private (does-record-exist (record-id uint))
  (is-some (map-get? data-vault { record-id: record-id }))
)

;; Verify ownership of a specific record
(define-private (is-record-owner (record-id uint) (potential-owner principal))
  (match (map-get? data-vault { record-id: record-id })
    record-info (is-eq (get owner record-info) potential-owner)
    false
  )
)

;; Get the size value of a specific record
(define-private (get-record-size-value (record-id uint))
  (default-to u0
    (get size
      (map-get? data-vault { record-id: record-id })
    )
  )
)

;; Validate individual label format and constraints
(define-private (is-label-valid (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Validate the complete label collection
(define-private (are-labels-valid (label-list (list 10 (string-ascii 32))))
  (and
    (> (len label-list) u0)  ;; Minimum cardinality requirement
    (<= (len label-list) u10) ;; Maximum cardinality threshold
    (is-eq (len (filter is-label-valid label-list)) (len label-list)) ;; Comprehensive validation
  )
)

;; Public Interface Functions

;; Store a new record in the quantum vault
(define-public (store-new-record 
  (title (string-ascii 64))                     ;; Primary chronicle identifier
  (size uint)                                   ;; Data volume measurement
  (description (string-ascii 128))              ;; Supplementary information
  (labels (list 10 (string-ascii 32)))          ;; Categorical system
)
  (let
    (
      (record-id (+ (var-get total-records-stored) u1))  ;; Generate unique sequence identifier
    )
    ;; Input validation checks
    (asserts! (> (len title) u0) INVALID_SIZE_PARAMETER)  ;; Essence label existence check
    (asserts! (< (len title) u65) INVALID_SIZE_PARAMETER) ;; Essence label dimensional constraint
    (asserts! (> size u0) INVALID_NUMERIC_VALUE)   ;; Quantum magnitude positivity check
    (asserts! (< size u1000000000) INVALID_NUMERIC_VALUE) ;; Quantum magnitude upper threshold
    (asserts! (> (len description) u0) INVALID_SIZE_PARAMETER)      ;; Contextual notes requirement
    (asserts! (< (len description) u129) INVALID_SIZE_PARAMETER)    ;; Contextual notes dimension limit
    (asserts! (are-labels-valid labels) MALFORMED_METADATA) ;; Tag validation

    ;; Insert record into main data vault
    (map-insert data-vault
      { record-id: record-id }
      {
        title: title,
        owner: tx-sender,  ;; Current transaction initiator becomes originator
        size: size,
        created-at: block-height,  ;; Current block height as temporal marker
        description: description,
        labels: labels
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert viewer-permissions
      { record-id: record-id, viewer-address: tx-sender }
      { has-access: true }
    )

    ;; Update global counter
    (var-set total-records-stored record-id)
    (ok record-id)  ;; Return sequence identifier
  )
)

;; Update existing record parameters
(define-public (update-record-data 
  (record-id uint)                               ;; Target chronicle identifier
  (new-title (string-ascii 64))                 ;; Updated primary identifier
  (new-size uint)                               ;; Updated data volume
  (new-description (string-ascii 128))          ;; Updated supplementary information
  (new-labels (list 10 (string-ascii 32)))      ;; Updated categorical system
)
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve current data
    )
    ;; Authorization and validation checks
    (asserts! (does-record-exist record-id) RECORD_NOT_FOUND)  ;; Chronicle existence verification
    (asserts! (is-eq (get owner current-record) tx-sender) UNAUTHORIZED_ACCESS)  ;; Originator authentication
    (asserts! (> (len new-title) u0) INVALID_SIZE_PARAMETER)   ;; Essence label presence check
    (asserts! (< (len new-title) u65) INVALID_SIZE_PARAMETER)  ;; Essence label dimension check
    (asserts! (> new-size u0) INVALID_NUMERIC_VALUE)    ;; Quantum magnitude positivity
    (asserts! (< new-size u1000000000) INVALID_NUMERIC_VALUE) ;; Quantum magnitude upper limit
    (asserts! (> (len new-description) u0) INVALID_SIZE_PARAMETER)      ;; Contextual notes requirement
    (asserts! (< (len new-description) u129) INVALID_SIZE_PARAMETER)    ;; Contextual notes dimension
    (asserts! (are-labels-valid new-labels) MALFORMED_METADATA) ;; Tag validation

    ;; Apply updates to record in vault
    (map-set data-vault
      { record-id: record-id }
      (merge current-record { 
        title: new-title, 
        size: new-size, 
        description: new-description, 
        labels: new-labels 
      })
    )
    (ok true)  ;; Confirm successful recalibration
  )
)

;; Transfer record ownership to new address
(define-public (transfer-ownership (record-id uint) (new-owner principal))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Security and existence verification
    (asserts! (does-record-exist record-id) RECORD_NOT_FOUND)  ;; Confirm chronicle existence
    (asserts! (is-eq (get owner current-record) tx-sender) UNAUTHORIZED_ACCESS) ;; Verify current originator

    ;; Update ownership in data vault
    (map-set data-vault
      { record-id: record-id }
      (merge current-record { owner: new-owner })
    )
    (ok true)  ;; Confirm successful transition
  )
)

;; Grant viewing access to specified address
(define-public (grant-access (record-id uint) (new-viewer principal))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Ownership verification for access granting
    (asserts! (does-record-exist record-id) RECORD_NOT_FOUND)  ;; Confirm chronicle existence
    (asserts! (is-eq (get owner current-record) tx-sender) UNAUTHORIZED_ACCESS) ;; Verify originator authority
    (ok true)  ;; Confirm successful privilege grant
  )
)

;; Revoke viewing access from specified address
(define-public (revoke-access (record-id uint) (target-viewer principal))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Security verification for access revocation
    (asserts! (does-record-exist record-id) RECORD_NOT_FOUND)  ;; Confirm chronicle existence
    (asserts! (is-eq (get owner current-record) tx-sender) UNAUTHORIZED_ACCESS) ;; Verify originator authority
    (asserts! (not (is-eq target-viewer (get owner current-record))) FORBIDDEN_OPERATION) ;; Prevent originator self-revocation

    ;; Update permission status in access matrix
    (map-set viewer-permissions
      { record-id: record-id, viewer-address: target-viewer }
      { has-access: false }
    )
    (ok true)  ;; Confirm successful privilege revocation
  )
)

;; Data Retrieval Functions

;; Get record labels by ID
(define-public (get-record-labels (record-id uint))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Return label collection
    (ok (get labels current-record))
  )
)

;; Get record owner by ID  
(define-public (get-record-owner (record-id uint))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Return owner address
    (ok (get owner current-record))
  )
)

;; Get record creation timestamp
(define-public (get-record-timestamp (record-id uint))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Return creation timestamp
    (ok (get created-at current-record))
  )
)

;; Get record size value
(define-public (get-record-size (record-id uint))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Return size measurement
    (ok (get size current-record))
  )
)

;; Get record description
(define-public (get-record-description (record-id uint))
  (let
    (
      (current-record (unwrap! (map-get? data-vault { record-id: record-id }) RECORD_NOT_FOUND)) ;; Retrieve chronicle data
    )
    ;; Return description text
    (ok (get description current-record))
  )
)

;; Get total number of stored records
(define-public (get-total-records)
  ;; Return global counter value
  (ok (var-get total-records-stored))
)

;; Check if address has viewing permission for record
(define-public (check-access-permission (record-id uint) (viewer-address principal))
  (let
    (
      (permission-data (unwrap! (map-get? viewer-permissions { record-id: record-id, viewer-address: viewer-address }) FORBIDDEN_OPERATION)) ;; Retrieve clearance data
    )
    ;; Return access permission status
    (ok (get has-access permission-data))
  )
)


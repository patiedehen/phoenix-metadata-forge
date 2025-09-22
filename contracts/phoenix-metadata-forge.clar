;; Phoenix Metadata Forge Smart Contract

;; ========================================
;; SYSTEM INITIALIZATION & CONSTANTS
;; ========================================

;; Contract deployer becomes the supreme overseer
(define-constant SUPREME-OVERSEER tx-sender)

;; System response codes for various operational states
(define-constant FAILURE-UNAUTHORIZED-ACCESS (err u305)) 
(define-constant FAILURE-INVALID-BENEFICIARY (err u306))  
(define-constant FAILURE-ITEM-NOT-FOUND (err u301))
(define-constant FAILURE-DUPLICATE-ENTRY (err u302))  
(define-constant FAILURE-TEXT-VALIDATION (err u303)) 
(define-constant FAILURE-SIZE-CONSTRAINTS (err u304)) 
(define-constant FAILURE-ADMIN-ONLY (err u307))    
(define-constant FAILURE-ACCESS-DENIED (err u308))

;; ========================================
;; BLOCKCHAIN STATE STORAGE
;; ========================================

;; Access control matrix for item-specific permissions
(define-map access-control-ledger
  { artifact-sequence: uint, requestor: principal }
  { granted: bool }
)

;; Historical modification tracking system
(define-map modification-history-log
  { artifact-sequence: uint, event-index: uint }
  {
    operation-category: (string-ascii 32),
    executing-party: principal,
    execution-height: uint,
    former-state: (string-ascii 128),
    updated-state: (string-ascii 128)
  }
)

;; Event sequence tracking for audit purposes
(define-data-var event-sequence-generator uint u0)

;; Sequential identifier for tracking total registered items
(define-data-var item-sequence-tracker uint u0)

;; Digital item registry containing comprehensive metadata
(define-map digital-artifact-database
  { artifact-sequence: uint }
  {
    title: (string-ascii 64),                    ;; Primary identifier string
    custodian: principal,                        ;; Current ownership address
    magnitude: uint,                             ;; Size measurement value
    genesis-height: uint,                        ;; Creation block timestamp
    descriptive-text: (string-ascii 128),       ;; Extended information field
    classification-tags: (list 10 (string-ascii 32)) ;; Category assignment list
  }
)


;; ========================================
;; INTERNAL VALIDATION MECHANISMS
;; ========================================


;; Extracts magnitude value from registered item
(define-private (retrieve-magnitude-value (artifact-sequence uint))
  (default-to u0 
    (get magnitude 
      (map-get? digital-artifact-database { artifact-sequence: artifact-sequence })
    )
  )
)

;; Increments sequence counter and returns previous value
(define-private (increment-sequence-counter)
  (let ((current-value (var-get item-sequence-tracker)))
    (var-set item-sequence-tracker (+ current-value u1))
    (ok current-value)
  )
)


;; Validates the structure and content of classification tags
(define-private (verify-tag-structure (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)                                    ;; Requires minimum one tag
    (<= (len tag-collection) u10)                                  ;; Maximum ten tags allowed
    (is-eq (len (filter check-individual-tag tag-collection)) (len tag-collection))
  )
)

;; Confirms individual tag meets formatting requirements
(define-private (check-individual-tag (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)      ;; Tag cannot be empty
    (< (len single-tag) u33)     ;; Tag length limit enforcement
  )
)

;; Verifies item existence in the registry
(define-private (confirm-item-existence (artifact-sequence uint))
  (is-some (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }))
)

;; Validates custodian ownership of specific item
(define-private (confirm-ownership-status (artifact-sequence uint) (potential-custodian principal))
  (match (map-get? digital-artifact-database { artifact-sequence: artifact-sequence })
    item-data (is-eq (get custodian item-data) potential-custodian)
    false
  )
)

;; Text boundary validation utility function
(define-private (check-text-limits (input-text (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len input-text) minimum-length)
    (<= (len input-text) maximum-length)
  )
)
;; ========================================
;; AUDIT TRAIL MANAGEMENT FUNCTIONS
;; ========================================

;; ========================================
;; CORE REGISTRY OPERATIONS
;; ========================================

;; Establishes new digital artifact entry in registry
(define-public (establish-digital-artifact (title (string-ascii 64)) (magnitude uint) (descriptive-text (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get item-sequence-tracker) u1))
    )
    ;; Input validation suite
    (asserts! (and (> (len title) u0) (< (len title) u65)) FAILURE-TEXT-VALIDATION)
    (asserts! (and (> magnitude u0) (< magnitude u1000000000)) FAILURE-SIZE-CONSTRAINTS)
    (asserts! (and (> (len descriptive-text) u0) (< (len descriptive-text) u129)) FAILURE-TEXT-VALIDATION)
    (asserts! (verify-tag-structure classification-tags) FAILURE-TEXT-VALIDATION)

    ;; Registry entry creation
    (map-insert digital-artifact-database
      { artifact-sequence: next-artifact-id }
      {
        title: title,
        custodian: tx-sender,
        magnitude: magnitude,
        genesis-height: block-height,
        descriptive-text: descriptive-text,
        classification-tags: classification-tags
      }
    )

    ;; Initialize custodian access rights
    (map-insert access-control-ledger
      { artifact-sequence: next-artifact-id, requestor: tx-sender }
      { granted: true }
    )

    ;; Update sequence tracker and return identifier
    (var-set item-sequence-tracker next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Updates comprehensive artifact metadata and attributes
(define-public (revise-artifact-properties (artifact-sequence uint) (revised-title (string-ascii 64)) (revised-magnitude uint) (revised-description (string-ascii 128)) (revised-tags (list 10 (string-ascii 32))))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
    )
    ;; Comprehensive validation suite
    (asserts! (confirm-item-existence artifact-sequence) FAILURE-ITEM-NOT-FOUND)
    (asserts! (is-eq (get custodian item-data) tx-sender) FAILURE-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len revised-title) u0) (< (len revised-title) u65)) FAILURE-TEXT-VALIDATION)
    (asserts! (and (> revised-magnitude u0) (< revised-magnitude u1000000000)) FAILURE-SIZE-CONSTRAINTS)
    (asserts! (and (> (len revised-description) u0) (< (len revised-description) u129)) FAILURE-TEXT-VALIDATION)
    (asserts! (verify-tag-structure revised-tags) FAILURE-TEXT-VALIDATION)

    ;; Execute registry update operation
    (map-set digital-artifact-database
      { artifact-sequence: artifact-sequence }
      (merge item-data { 
        title: revised-title, 
        magnitude: revised-magnitude, 
        descriptive-text: revised-description, 
        classification-tags: revised-tags 
      })
    )
    (ok true)
  )
)

;; Transfers custodian rights to specified recipient
(define-public (execute-custodian-transfer (artifact-sequence uint) (successor-custodian principal))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
    )
    ;; Authorization and existence validation
    (asserts! (confirm-item-existence artifact-sequence) FAILURE-ITEM-NOT-FOUND)
    (asserts! (is-eq (get custodian item-data) tx-sender) FAILURE-UNAUTHORIZED-ACCESS)

    ;; Execute custodian transition
    (map-set digital-artifact-database
      { artifact-sequence: artifact-sequence }
      (merge item-data { custodian: successor-custodian })
    )
    (ok true)
  )
)

;; Permanently removes artifact from registry
(define-public (eliminate-artifact-entry (artifact-sequence uint))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
    )
    ;; Authorization verification
    (asserts! (confirm-item-existence artifact-sequence) FAILURE-ITEM-NOT-FOUND)
    (asserts! (is-eq (get custodian item-data) tx-sender) FAILURE-UNAUTHORIZED-ACCESS)

    ;; Execute removal operation
    (map-delete digital-artifact-database { artifact-sequence: artifact-sequence })
    (ok true)
  )
)


;; Creates comprehensive audit record for item modifications
(define-public (create-modification-record (artifact-sequence uint) (operation-type (string-ascii 32)) (former-state (string-ascii 128)) (updated-state (string-ascii 128)))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
      (next-event-index (+ (var-get event-sequence-generator) u1))
      (ownership-validated (is-eq tx-sender (get custodian item-data)))
      (admin-validated (is-eq tx-sender SUPREME-OVERSEER))
    )
    ;; Access control verification
    (asserts! (confirm-item-existence artifact-sequence) FAILURE-ITEM-NOT-FOUND)
    (asserts! (or ownership-validated admin-validated) FAILURE-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len operation-type) u0) (<= (len operation-type) u32)) FAILURE-TEXT-VALIDATION)
    (asserts! (<= (len former-state) u128) FAILURE-TEXT-VALIDATION)
    (asserts! (<= (len updated-state) u128) FAILURE-TEXT-VALIDATION)

    ;; Generate audit trail entry
    (map-insert modification-history-log
      { artifact-sequence: artifact-sequence, event-index: next-event-index }
      {
        operation-category: operation-type,
        executing-party: tx-sender,
        execution-height: block-height,
        former-state: former-state,
        updated-state: updated-state
      }
    )

    ;; Update event sequence tracker
    (var-set event-sequence-generator next-event-index)
    (ok next-event-index)
  )
)

;; Retrieves historical modification record by sequence
(define-read-only (fetch-modification-record (artifact-sequence uint) (event-index uint))
  (map-get? modification-history-log { artifact-sequence: artifact-sequence, event-index: event-index })
)

;; ========================================
;; PERMISSION MANAGEMENT SYSTEM
;; ========================================

;; Processes individual user permission modifications
(define-private (handle-individual-permission (target-user principal) (operation-context { artifact-sequence: uint, permission-grant: bool, processed-count: uint }))
  (let
    (
      (artifact-sequence (get artifact-sequence operation-context))
      (permission-grant (get permission-grant operation-context))
    )
    (if permission-grant
      ;; Execute permission grant
      (begin
        (map-set access-control-ledger
          { artifact-sequence: artifact-sequence, requestor: target-user }
          { granted: true }
        )
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
      ;; Execute permission revocation
      (begin
        (map-delete access-control-ledger { artifact-sequence: artifact-sequence, requestor: target-user })
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
    )
  )
)

;; Manages bulk permission assignments for multiple users
(define-public (execute-bulk-permission-management (artifact-sequence uint) (target-users (list 20 principal)) (permission-grant bool))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (confirm-item-existence artifact-sequence) FAILURE-ITEM-NOT-FOUND)
    (asserts! (is-eq (get custodian item-data) tx-sender) FAILURE-UNAUTHORIZED-ACCESS)
    (asserts! (> (len target-users) u0) FAILURE-INVALID-BENEFICIARY)
    (asserts! (<= (len target-users) u20) FAILURE-INVALID-BENEFICIARY)

    ;; Execute bulk permission processing
    (fold handle-individual-permission target-users { artifact-sequence: artifact-sequence, permission-grant: permission-grant, processed-count: u0 })
    (ok true)
  )
)

;; Grants specific access rights to designated recipient
(define-public (assign-access-privilege (artifact-sequence uint) (designated-recipient principal))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
      (current-permission (map-get? access-control-ledger { artifact-sequence: artifact-sequence, requestor: designated-recipient }))
    )
    ;; Authorization and duplication checks
    (asserts! (confirm-item-existence artifact-sequence) FAILURE-ITEM-NOT-FOUND)
    (asserts! (is-eq (get custodian item-data) tx-sender) FAILURE-UNAUTHORIZED-ACCESS)
    (asserts! (not (is-eq designated-recipient tx-sender)) FAILURE-INVALID-BENEFICIARY)
    (asserts! (is-none current-permission) FAILURE-DUPLICATE-ENTRY)

    ;; Execute permission assignment
    (map-insert access-control-ledger
      { artifact-sequence: artifact-sequence, requestor: designated-recipient }
      { granted: true }
    )
    (ok true)
  )
)

;; ========================================
;; DATA RETRIEVAL & VERIFICATION FUNCTIONS
;; ========================================

;; Retrieves descriptive metadata for specified artifact
(define-public (extract-artifact-description (artifact-sequence uint))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
    )
    (ok (get descriptive-text item-data))
  )
)

;; Validates access authorization for requesting party
(define-public (confirm-access-authorization (artifact-sequence uint) (requesting-party principal))
  (let
    (
      (authorization-record (map-get? access-control-ledger { artifact-sequence: artifact-sequence, requestor: requesting-party }))
    )
    (ok (is-some authorization-record))
  )
)

;; Counts total classification tags assigned to artifact
(define-public (enumerate-classification-tags (artifact-sequence uint))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
    )
    (ok (len (get classification-tags item-data)))
  )
)

;; Validates title formatting compliance
(define-public (verify-title-formatting (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Executes comprehensive artifact authenticity verification
(define-public (execute-authenticity-verification (artifact-sequence uint) (expected-custodian principal) (expected-magnitude uint))
  (let
    (
      (item-data (unwrap! (map-get? digital-artifact-database { artifact-sequence: artifact-sequence }) FAILURE-ITEM-NOT-FOUND))
      (actual-custodian (get custodian item-data))
      (actual-magnitude (get magnitude item-data))
      (genesis-height (get genesis-height item-data))
      (authorization-exists (is-some (map-get? access-control-ledger { artifact-sequence: artifact-sequence, requestor: tx-sender })))
    )
    ;; Multi-layer verification process
    (asserts! (confirm-item-existence artifact-sequence) FAILURE-ITEM-NOT-FOUND)
    (asserts! (or authorization-exists (is-eq tx-sender actual-custodian)) FAILURE-ACCESS-DENIED)
    (asserts! (is-eq actual-custodian expected-custodian) FAILURE-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq actual-magnitude expected-magnitude) FAILURE-SIZE-CONSTRAINTS)
    (asserts! (> genesis-height u0) FAILURE-ITEM-NOT-FOUND)

    ;; Return comprehensive verification results
    (ok {
      verified: true,
      genesis-height: genesis-height,
      current-height: block-height,
      block-age: (- block-height genesis-height)
    })
  )
)


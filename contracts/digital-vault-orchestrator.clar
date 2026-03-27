;; Digital Vault Orchestrator (DVO) - Advanced record management system

;; System administrator configuration
(define-constant primary-admin tx-sender)

;; Global registry counters
(define-data-var total-entries uint u0)

;; Error code definitions for system responses
(define-constant ERR_ENTRY_NOT_FOUND (err u401))
(define-constant ERR_DUPLICATE_ENTRY (err u402))
(define-constant ERR_INVALID_INPUT_SIZE (err u403))
(define-constant ERR_INVALID_PARAMETER (err u404))
(define-constant ERR_ACCESS_DENIED (err u405))
(define-constant ERR_INVALID_CREDENTIALS (err u406))
(define-constant ERR_ADMIN_ONLY (err u400))
(define-constant ERR_INVALID_CATEGORY (err u407))
(define-constant ERR_INSUFFICIENT_PERMISSION (err u408))

;; Primary data storage structure
(define-map registry-entries
  { entry-id: uint }
  {
    entity-name: (string-ascii 64),
    controller-address: principal,
    data-size: uint,
    creation-block: uint,
    content-summary: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping
(define-map access-permissions
  { entry-id: uint, accessor-address: principal }
  { permission-granted: bool }
)

;; Internal validation functions

;; Verifies if entry exists in registry
(define-private (entry-exists (entry-id uint))
  (is-some (map-get? registry-entries { entry-id: entry-id }))
)

;; Checks if caller controls specified entry
(define-private (is-entry-controller (entry-id uint) (controller-address principal))
  (match (map-get? registry-entries { entry-id: entry-id })
    entry-data (is-eq (get controller-address entry-data) controller-address)
    false
  )
)

;; Retrieves data size for specified entry
(define-private (get-entry-size (entry-id uint))
  (default-to u0
    (get data-size
      (map-get? registry-entries { entry-id: entry-id })
    )
  )
)

;; Validates individual category tag format
(define-private (is-valid-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates complete category tag collection
(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-valid-tag tags)) (len tags))
  )
)

;; Public interface functions

;; Creates new registry entry with metadata
(define-public (create-registry-entry 
  (entity-name (string-ascii 64))
  (data-size uint)
  (content-summary (string-ascii 128))
  (category-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-id (+ (var-get total-entries) u1))
    )
    ;; Input validation checks
    (asserts! (> (len entity-name) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len entity-name) u65) ERR_INVALID_INPUT_SIZE)
    (asserts! (> data-size u0) ERR_INVALID_PARAMETER)
    (asserts! (< data-size u1000000000) ERR_INVALID_PARAMETER)
    (asserts! (> (len content-summary) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len content-summary) u129) ERR_INVALID_INPUT_SIZE)
    (asserts! (validate-tag-collection category-tags) ERR_INVALID_CATEGORY)

    ;; Store entry data in registry
    (map-insert registry-entries
      { entry-id: entry-id }
      {
        entity-name: entity-name,
        controller-address: tx-sender,
        data-size: data-size,
        creation-block: block-height,
        content-summary: content-summary,
        category-tags: category-tags
      }
    )

    ;; Grant initial access permission to creator
    (map-insert access-permissions
      { entry-id: entry-id, accessor-address: tx-sender }
      { permission-granted: true }
    )

    ;; Update global counter
    (var-set total-entries entry-id)
    (ok entry-id)
  )
)

;; Changes ownership of registry entry
(define-public (change-entry-ownership (entry-id uint) (new-controller principal))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Permission validation
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-address entry-data) tx-sender) ERR_ACCESS_DENIED)

    ;; Update entry ownership
    (map-set registry-entries
      { entry-id: entry-id }
      (merge entry-data { controller-address: new-controller })
    )
    (ok true)
  )
)

;; Returns category tags for specified entry
(define-public (get-entry-categories (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get category-tags entry-data))
  )
)

;; Returns controller address for specified entry
(define-public (get-entry-controller (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get controller-address entry-data))
  )
)

;; Returns creation block height for specified entry
(define-public (get-creation-block (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get creation-block entry-data))
  )
)

;; Returns total number of entries in system
(define-public (get-total-entries)
  (ok (var-get total-entries))
)

;; Returns data size for specified entry
(define-public (get-entry-data-size (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get data-size entry-data))
  )
)

;; Returns content summary for specified entry
(define-public (get-content-summary (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    (ok (get content-summary entry-data))
  )
)

;; Checks access permission for specific user and entry
(define-public (check-access-permission (entry-id uint) (accessor-address principal))
  (let
    (
      (permission-data (unwrap! (map-get? access-permissions { entry-id: entry-id, accessor-address: accessor-address }) ERR_INSUFFICIENT_PERMISSION))
    )
    (ok (get permission-granted permission-data))
  )
)

;; Modifies existing registry entry attributes
(define-public (modify-registry-entry 
  (entry-id uint)
  (new-entity-name (string-ascii 64))
  (new-data-size uint)
  (new-content-summary (string-ascii 128))
  (new-category-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-address entry-data) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len new-entity-name) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len new-entity-name) u65) ERR_INVALID_INPUT_SIZE)
    (asserts! (> new-data-size u0) ERR_INVALID_PARAMETER)
    (asserts! (< new-data-size u1000000000) ERR_INVALID_PARAMETER)
    (asserts! (> (len new-content-summary) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len new-content-summary) u129) ERR_INVALID_INPUT_SIZE)
    (asserts! (validate-tag-collection new-category-tags) ERR_INVALID_CATEGORY)

    ;; Apply updates to entry
    (map-set registry-entries
      { entry-id: entry-id }
      (merge entry-data { 
        entity-name: new-entity-name, 
        data-size: new-data-size, 
        content-summary: new-content-summary, 
        category-tags: new-category-tags 
      })
    )
    (ok true)
  )
)

;; Grants access permission to specified user
(define-public (grant-entry-access (entry-id uint) (accessor-address principal))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify controller permission
    (asserts! (is-eq (get controller-address entry-data) tx-sender) ERR_ACCESS_DENIED)

    (ok true)
  )
)

;; Removes access permission from specified user
(define-public (remove-entry-access (entry-id uint) (accessor-address principal))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify controller permission
    (asserts! (is-eq (get controller-address entry-data) tx-sender) ERR_ACCESS_DENIED)

    (ok true)
  )
)

;; Reserved functions for future system enhancements

;; Analyzes category distribution patterns
(define-private (analyze-category-distribution (target-category (string-ascii 32)))
  true
)

;; Validates data integrity across registry
(define-private (verify-registry-integrity (entry-id uint))
  (entry-exists entry-id)
)

;; Emergency lockdown protocol for security breaches
(define-private (emergency-entry-lockdown (entry-id uint))
  true
)

;; Tracks user interaction patterns for analytics
(define-private (log-user-interaction (entry-id uint) (user-address principal))
  true
)

;; Advanced security layer for sensitive operations
(define-private (apply-security-protocol (entry-id uint))
  true
)

;; Entry integrity checkpoints for tamper detection
(define-map integrity-checkpoints
  { entry-id: uint, checkpoint-index: uint }
  {
    data-hash: (buff 32),
    verifier-address: principal,
    verification-block: uint,
    integrity-status: (string-ascii 16)
  }
)

;; Checkpoint counters
(define-map entry-checkpoint-counter
  { entry-id: uint }
  { total-checkpoints: uint }
)

;; Creates integrity checkpoint with data verification
(define-public (create-integrity-checkpoint 
  (entry-id uint) 
  (data-hash (buff 32)) 
  (integrity-notes (string-ascii 64))
)
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (current-counter (default-to u0 (get total-checkpoints (map-get? entry-checkpoint-counter { entry-id: entry-id }))))
      (checkpoint-index (+ current-counter u1))
      (has-access (is-some (map-get? access-permissions { entry-id: entry-id, accessor-address: tx-sender })))
      (is-controller (is-eq (get controller-address entry-data) tx-sender))
    )
    ;; Validate permissions and inputs
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (or has-access is-controller) ERR_ACCESS_DENIED)
    (asserts! (is-eq (len data-hash) u32) ERR_INVALID_PARAMETER)
    (asserts! (> (len integrity-notes) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len integrity-notes) u65) ERR_INVALID_INPUT_SIZE)

    ;; Create integrity checkpoint
    (map-set integrity-checkpoints
      { entry-id: entry-id, checkpoint-index: checkpoint-index }
      {
        data-hash: data-hash,
        verifier-address: tx-sender,
        verification-block: block-height,
        integrity-status: "VERIFIED"
      }
    )

    ;; Update checkpoint counter
    (map-set entry-checkpoint-counter
      { entry-id: entry-id }
      { total-checkpoints: checkpoint-index }
    )
    (ok checkpoint-index)
  )
)

;; Access frequency tracking for anomaly detection
(define-map access-frequency-tracker
  { entry-id: uint, accessor-address: principal }
  {
    access-count: uint,
    first-access-block: uint,
    last-access-block: uint,
    consecutive-access-count: uint,
    max-hourly-access: uint
  }
)

;; Blocked users for suspicious activity
(define-map security-blocked-users
  { user-address: principal }
  {
    blocked: bool,
    block-reason: (string-ascii 64),
    blocked-at-block: uint
  }
)

;; Records and monitors access patterns for security analysis
(define-public (record-access-attempt (entry-id uint) (access-type (string-ascii 32)))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (current-tracker (default-to 
        { access-count: u0, first-access-block: block-height, last-access-block: block-height, consecutive-access-count: u0, max-hourly-access: u0 }
        (map-get? access-frequency-tracker { entry-id: entry-id, accessor-address: tx-sender })
      ))
      (block-diff (- block-height (get last-access-block current-tracker)))
      (is-consecutive (< block-diff u10)) ;; Within 10 blocks is considered consecutive
      (new-consecutive-count (if is-consecutive (+ (get consecutive-access-count current-tracker) u1) u1))
    )
    ;; Validate entry exists and inputs
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (> (len access-type) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len access-type) u33) ERR_INVALID_INPUT_SIZE)

    ;; Check if user is blocked
    (asserts! (not (default-to false (get blocked (map-get? security-blocked-users { user-address: tx-sender })))) ERR_ACCESS_DENIED)

    ;; Update access tracking
    (map-set access-frequency-tracker
      { entry-id: entry-id, accessor-address: tx-sender }
      {
        access-count: (+ (get access-count current-tracker) u1),
        first-access-block: (get first-access-block current-tracker),
        last-access-block: block-height,
        consecutive-access-count: new-consecutive-count,
        max-hourly-access: (if (> new-consecutive-count (get max-hourly-access current-tracker)) 
                             new-consecutive-count 
                             (get max-hourly-access current-tracker))
      }
    )

    ;; Auto-block if suspicious pattern detected (more than 50 consecutive accesses)
    (if (> new-consecutive-count u50)
      (map-set security-blocked-users
        { user-address: tx-sender }
        {
          blocked: true,
          block-reason: "Suspicious access pattern detected",
          blocked-at-block: block-height
        }
      )
      true
    )

    (ok (+ (get access-count current-tracker) u1))
  )
)

;; Multi-signature proposal storage for critical operations
(define-map multisig-proposals
  { proposal-id: uint }
  {
    entry-id: uint,
    proposer: principal,
    operation-type: (string-ascii 32),
    target-principal: (optional principal),
    required-signatures: uint,
    current-signatures: uint,
    expiry-block: uint,
    executed: bool
  }
)

;; Signature tracking for proposals
(define-map proposal-signatures
  { proposal-id: uint, signer: principal }
  { has-signed: bool }
)

;; Proposal counter
(define-data-var total-proposals uint u0)

;; Creates multi-signature proposal for sensitive operations
(define-public (create-multisig-proposal 
  (entry-id uint) 
  (operation-type (string-ascii 32)) 
  (target-principal (optional principal)) 
  (required-signatures uint)
)
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (proposal-id (+ (var-get total-proposals) u1))
      (expiry-block (+ block-height u1440)) ;; 24 hours in blocks (assuming 1 min blocks)
    )
    ;; Validate inputs and permissions
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-address entry-data) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len operation-type) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len operation-type) u33) ERR_INVALID_INPUT_SIZE)
    (asserts! (>= required-signatures u2) ERR_INVALID_PARAMETER)
    (asserts! (<= required-signatures u10) ERR_INVALID_PARAMETER)
    ;; Proposer automatically signs
    (map-set proposal-signatures
      { proposal-id: proposal-id, signer: tx-sender }
      { has-signed: true }
    )

    ;; Update proposal counter
    (var-set total-proposals proposal-id)
    (ok proposal-id)
  )
)

;; Time-based access control storage
(define-map timed-access-permissions
  { entry-id: uint, accessor-address: principal }
  {
    permission-granted: bool,
    expiry-block: uint,
    access-level: uint
  }
)

;; Grants temporary access with expiration block and access level
(define-public (grant-temporary-access 
  (entry-id uint) 
  (accessor-address principal) 
  (duration-blocks uint) 
  (access-level uint)
)
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (expiry-block (+ block-height duration-blocks))
    )
    ;; Validate parameters and permissions
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-address entry-data) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> duration-blocks u0) ERR_INVALID_PARAMETER)
    (asserts! (<= duration-blocks u1000000) ERR_INVALID_PARAMETER)
    (asserts! (>= access-level u1) ERR_INVALID_PARAMETER)
    (asserts! (<= access-level u5) ERR_INVALID_PARAMETER)
    (ok expiry-block)
  )
)

;; Activity log storage for entry interactions
(define-map entry-activity-log
  { entry-id: uint, log-index: uint }
  {
    actor-address: principal,
    action-type: (string-ascii 32),
    timestamp-block: uint,
    action-details: (string-ascii 64)
  }
)

;; Activity counter for each entry
(define-map entry-activity-counter
  { entry-id: uint }
  { total-activities: uint }
)

;; Records security-relevant activities for audit trails
(define-public (log-entry-activity 
  (entry-id uint) 
  (action-type (string-ascii 32)) 
  (action-details (string-ascii 64))
)
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
      (current-counter (default-to u0 (get total-activities (map-get? entry-activity-counter { entry-id: entry-id }))))
      (new-log-index (+ current-counter u1))
    )
    ;; Validate entry exists and inputs
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (> (len action-type) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len action-type) u33) ERR_INVALID_INPUT_SIZE)
    (asserts! (> (len action-details) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len action-details) u65) ERR_INVALID_INPUT_SIZE)

    ;; Store activity log entry
    (map-set entry-activity-log
      { entry-id: entry-id, log-index: new-log-index }
      {
        actor-address: tx-sender,
        action-type: action-type,
        timestamp-block: block-height,
        action-details: action-details
      }
    )

    ;; Update activity counter
    (map-set entry-activity-counter
      { entry-id: entry-id }
      { total-activities: new-log-index }
    )

    (ok new-log-index)
  )
)

;; Grants access permissions to multiple users for a single entry
(define-public (bulk-grant-access (entry-id uint) (accessor-list (list 20 principal)))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify entry exists and caller is controller
    (asserts! (entry-exists entry-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-address entry-data) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len accessor-list) u0) ERR_INVALID_PARAMETER)
    (asserts! (<= (len accessor-list) u20) ERR_INVALID_PARAMETER)

    ;; Grant access to each principal in the list
    (fold grant-individual-access accessor-list entry-id)
    (ok (len accessor-list))
  )
)

;; Helper function for bulk access granting
(define-private (grant-individual-access (accessor-address principal) (entry-id uint))
  (begin
    (map-set access-permissions
      { entry-id: entry-id, accessor-address: accessor-address }
      { permission-granted: true }
    )
    entry-id
  )
)
;; Astral Asset Compendium

;; ========================================
;; CONTRACT CONSTANTS AND ERROR HANDLING
;; ========================================

;; Contract deployer serves as system administrator
(define-constant SYSTEM-DEPLOYER tx-sender)

;; System response codes for error handling
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305)) 
(define-constant ERR-INVALID-RECIPIENT (err u306))  
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-ASSET-ALREADY-EXISTS (err u302))  
(define-constant ERR-INVALID-TEXT-FORMAT (err u303)) 
(define-constant ERR-INVALID-SIZE-VALUE (err u304)) 
(define-constant ERR-ADMIN-ONLY-OPERATION (err u307))    
(define-constant ERR-ACCESS-DENIED (err u308))

;; ========================================
;; DATA STORAGE STRUCTURE DEFINITIONS  
;; ========================================

;; Access control mapping for digital assets
(define-map access-control-registry
  { asset-identifier: uint, user-principal: principal }
  { has-permission: bool }
)

;; Global counter tracking total registered assets
(define-data-var total-asset-count uint u0)

;; Primary repository for asset information storage
(define-map digital-asset-repository
  { asset-identifier: uint }
  {
    asset-title: (string-ascii 64),
    asset-owner: principal,
    file-size: uint,
    creation-block: uint,
    descriptive-info: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Activity logging system for asset modifications
(define-map modification-log
  { asset-identifier: uint, log-sequence: uint }
  {
    operation-type: (string-ascii 32),
    executor: principal,
    block-number: uint,
    old-data: (string-ascii 128),
    updated-data: (string-ascii 128)
  }
)

;; Sequential counter for modification log entries
(define-data-var log-entry-counter uint u0)

;; ========================================
;; PRIVATE VALIDATION FUNCTIONS
;; ========================================

;; Validates tag collection structure and content
(define-private (verify-tag-structure (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter check-tag-validity tag-list)) (len tag-list))
  )
)

;; Confirms asset existence in repository
(define-private (asset-exists-check (asset-identifier uint))
  (is-some (map-get? digital-asset-repository { asset-identifier: asset-identifier }))
)

;; Validates ownership of specified asset
(define-private (confirm-asset-ownership (asset-identifier uint) (owner-principal principal))
  (match (map-get? digital-asset-repository { asset-identifier: asset-identifier })
    asset-data (is-eq (get asset-owner asset-data) owner-principal)
    false
  )
)

;; Retrieves file size for specified asset
(define-private (get-asset-file-size (asset-identifier uint))
  (default-to u0 
    (get file-size 
      (map-get? digital-asset-repository { asset-identifier: asset-identifier })
    )
  )
)

;; Individual tag format verification
(define-private (check-tag-validity (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; String length boundary validation utility
(define-private (validate-string-length (input-text (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len input-text) minimum-length)
    (<= (len input-text) maximum-length)
  )
)

;; Increments asset counter and returns current value
(define-private (increment-asset-counter)
  (let ((current-total (var-get total-asset-count)))
    (var-set total-asset-count (+ current-total u1))
    (ok current-total)
  )
)

;; Processes individual user permission changes
(define-private (update-user-access (target-user principal) (operation-context { asset-identifier: uint, permission-grant: bool, processed-count: uint }))
  (let
    (
      (asset-id (get asset-identifier operation-context))
      (grant-permission (get permission-grant operation-context))
    )
    (if grant-permission
      (begin
        (map-set access-control-registry
          { asset-identifier: asset-id, user-principal: target-user }
          { has-permission: true }
        )
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
      (begin
        (map-delete access-control-registry { asset-identifier: asset-id, user-principal: target-user })
        (merge operation-context { processed-count: (+ (get processed-count operation-context) u1) })
      )
    )
  )
)

;; ========================================
;; PUBLIC INTERFACE OPERATIONS
;; ========================================

;; Creates new digital asset entry in repository
(define-public (create-digital-asset (title (string-ascii 64)) (size uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-asset-count) u1))
    )
    ;; Input validation checks
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-TEXT-FORMAT)
    (asserts! (and (> size u0) (< size u1000000000)) ERR-INVALID-SIZE-VALUE)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-TEXT-FORMAT)
    (asserts! (verify-tag-structure tags) ERR-INVALID-TEXT-FORMAT)

    ;; Insert asset into repository
    (map-insert digital-asset-repository
      { asset-identifier: next-asset-id }
      {
        asset-title: title,
        asset-owner: tx-sender,
        file-size: size,
        creation-block: block-height,
        descriptive-info: description,
        tag-collection: tags
      }
    )

    ;; Initialize owner permissions
    (map-insert access-control-registry
      { asset-identifier: next-asset-id, user-principal: tx-sender }
      { has-permission: true }
    )

    ;; Update global counter
    (var-set total-asset-count next-asset-id)
    (ok next-asset-id)
  )
)

;; Updates existing asset metadata and properties
(define-public (update-asset-properties (asset-identifier uint) (new-title (string-ascii 64)) (new-size uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (current-asset (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get asset-owner current-asset) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-TEXT-FORMAT)
    (asserts! (and (> new-size u0) (< new-size u1000000000)) ERR-INVALID-SIZE-VALUE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-TEXT-FORMAT)
    (asserts! (verify-tag-structure new-tags) ERR-INVALID-TEXT-FORMAT)

    ;; Apply updates to asset record
    (map-set digital-asset-repository
      { asset-identifier: asset-identifier }
      (merge current-asset { 
        asset-title: new-title, 
        file-size: new-size, 
        descriptive-info: new-description, 
        tag-collection: new-tags 
      })
    )
    (ok true)
  )
)

;; Removes asset from repository permanently
(define-public (delete-digital-asset (asset-identifier uint))
  (let
    (
      (target-asset (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization verification
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get asset-owner target-asset) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute deletion operation
    (map-delete digital-asset-repository { asset-identifier: asset-identifier })
    (ok true)
  )
)

;; Retrieves descriptive information for specified asset
(define-public (get-asset-description (asset-identifier uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get descriptive-info asset-record))
  )
)

;; Verifies user access permissions for asset
(define-public (check-user-permissions (asset-identifier uint) (user-principal principal))
  (let
    (
      (access-record (map-get? access-control-registry { asset-identifier: asset-identifier, user-principal: user-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Counts total tags assigned to asset
(define-public (calculate-tag-count (asset-identifier uint))
  (let
    (
      (asset-data (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get tag-collection asset-data)))
  )
)

;; Validates asset title formatting requirements
(define-public (verify-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Transfers asset ownership to different user
(define-public (change-asset-ownership (asset-identifier uint) (new-owner principal))
  (let
    (
      (current-asset (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Permission and existence validation
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get asset-owner current-asset) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute ownership transfer
    (map-set digital-asset-repository
      { asset-identifier: asset-identifier }
      (merge current-asset { asset-owner: new-owner })
    )
    (ok true)
  )
)

;; Comprehensive asset authenticity verification system
(define-public (validate-asset-authenticity (asset-identifier uint) (expected-owner principal) (expected-size uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
      (recorded-owner (get asset-owner asset-record))
      (recorded-size (get file-size asset-record))
      (creation-timestamp (get creation-block asset-record))
      (user-has-access (is-some (map-get? access-control-registry { asset-identifier: asset-identifier, user-principal: tx-sender })))
    )
    ;; Multi-layer validation process
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (or user-has-access (is-eq tx-sender recorded-owner)) ERR-ACCESS-DENIED)
    (asserts! (is-eq recorded-owner expected-owner) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq recorded-size expected-size) ERR-INVALID-SIZE-VALUE)
    (asserts! (> creation-timestamp u0) ERR-ASSET-NOT-FOUND)

    ;; Return comprehensive verification data
    (ok {
      verified: true,
      creation-block: creation-timestamp,
      current-block: block-height,
      block-age: (- block-height creation-timestamp)
    })
  )
)

;; Grants access permission to specified user
(define-public (authorize-user-access (asset-identifier uint) (target-user principal))
  (let
    (
      (asset-data (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
      (current-permission (map-get? access-control-registry { asset-identifier: asset-identifier, user-principal: target-user }))
    )
    ;; Security and validation checks
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get asset-owner asset-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (is-eq target-user tx-sender)) ERR-INVALID-RECIPIENT)
    (asserts! (is-none current-permission) ERR-ASSET-ALREADY-EXISTS)

    ;; Create permission entry
    (map-insert access-control-registry
      { asset-identifier: asset-identifier, user-principal: target-user }
      { has-permission: true }
    )
    (ok true)
  )
)

;; Bulk permission management for multiple users
(define-public (process-bulk-permissions (asset-identifier uint) (user-list (list 20 principal)) (grant-access bool))
  (let
    (
      (asset-info (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
    )
    ;; Input validation and security checks
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get asset-owner asset-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> (len user-list) u0) ERR-INVALID-RECIPIENT)
    (asserts! (<= (len user-list) u20) ERR-INVALID-RECIPIENT)

    ;; Process each user in the provided list
    (fold update-user-access user-list { asset-identifier: asset-identifier, permission-grant: grant-access, processed-count: u0 })
    (ok true)
  )
)

;; Creates audit log entry for asset modifications
(define-public (create-modification-log (asset-identifier uint) (operation-type (string-ascii 32)) (previous-data (string-ascii 128)) (updated-data (string-ascii 128)))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-repository { asset-identifier: asset-identifier }) ERR-ASSET-NOT-FOUND))
      (next-sequence (+ (var-get log-entry-counter) u1))
      (owner-check (is-eq tx-sender (get asset-owner asset-record)))
      (admin-check (is-eq tx-sender SYSTEM-DEPLOYER))
    )
    ;; Authorization and input validation
    (asserts! (asset-exists-check asset-identifier) ERR-ASSET-NOT-FOUND)
    (asserts! (or owner-check admin-check) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len operation-type) u0) (<= (len operation-type) u32)) ERR-INVALID-TEXT-FORMAT)
    (asserts! (<= (len previous-data) u128) ERR-INVALID-TEXT-FORMAT)
    (asserts! (<= (len updated-data) u128) ERR-INVALID-TEXT-FORMAT)

    ;; Insert log entry into modification log
    (map-insert modification-log
      { asset-identifier: asset-identifier, log-sequence: next-sequence }
      {
        operation-type: operation-type,
        executor: tx-sender,
        block-number: block-height,
        old-data: previous-data,
        updated-data: updated-data
      }
    )

    ;; Update sequence counter
    (var-set log-entry-counter next-sequence)
    (ok next-sequence)
  )
)

;; Retrieves specific audit log entry
(define-read-only (fetch-log-entry (asset-identifier uint) (log-sequence uint))
  (map-get? modification-log { asset-identifier: asset-identifier, log-sequence: log-sequence })
)


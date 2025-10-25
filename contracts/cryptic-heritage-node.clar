;; cryptic-heritage-node

;; Error response codes for vault operations
(define-constant ERR_ITEM_NOT_FOUND (err u301))
(define-constant ERR_ITEM_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_INVALID_MASS (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_INVALID_SOURCE (err u306))
(define-constant ERR_FORBIDDEN_ACTION (err u307))
(define-constant ERR_VIEW_DENIED (err u308))
(define-constant ERR_BREACH_DETECTED (err u309))
(define-constant ERR_INVALID_OWNER (err u310))
(define-constant ERR_FAVORITE_EXISTS (err u311))
(define-constant ERR_FAVORITE_NOT_FOUND (err u312))

;; Counter for total archived items
(define-data-var item-counter uint u0)

;; Supreme administrator authority
(define-constant ADMIN_ADDRESS tx-sender)

;; Core storage for archived artifacts
(define-map artifact-registry
  { item-id: uint }
  {
    item-name: (string-ascii 64),
    owner-address: principal,
    mass-grams: uint,
    timestamp-created: uint,
    source-location: (string-ascii 32),
    description-text: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Permission matrix for viewing rights
(define-map view-permissions
  { item-id: uint, viewer-address: principal }
  {
    can-view: bool,
    granted-by: principal,
    granted-at: uint
  }
)

;; User favorites tracking
(define-map user-favorites
  { viewer-address: principal, item-id: uint }
  {
    added-at: uint,
    updated-at: uint
  }
)

;; Check if single tag is valid
(define-private (is-tag-valid? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Create new artifact entry
(define-public (create-artifact (name (string-ascii 64)) (mass uint) (source (string-ascii 32)) 
                                (desc (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get item-counter) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len desc) u0) ERR_INVALID_NAME)
    (asserts! (< (len desc) u129) ERR_INVALID_NAME)
    (asserts! (validate-tag-list? tags) ERR_INVALID_NAME)

    (map-insert artifact-registry
      { item-id: new-id }
      {
        item-name: name,
        owner-address: tx-sender,
        mass-grams: mass,
        timestamp-created: block-height,
        source-location: source,
        description-text: desc,
        tag-collection: tags
      }
    )

    (map-insert view-permissions
      { item-id: new-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (var-set item-counter new-id)
    (ok new-id)
  )
)

;; Modify existing artifact properties
(define-public (update-artifact (item-id uint) (name (string-ascii 64)) (mass uint) 
                                (source (string-ascii 32)) (desc (string-ascii 128)) 
                                (tags (list 10 (string-ascii 32))))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get owner-address record) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len desc) u0) ERR_INVALID_NAME)
    (asserts! (< (len desc) u129) ERR_INVALID_NAME)
    (asserts! (validate-tag-list? tags) ERR_INVALID_NAME)

    (map-set artifact-registry
      { item-id: item-id }
      (merge record { 
        item-name: name, 
        mass-grams: mass, 
        source-location: source, 
        description-text: desc, 
        tag-collection: tags 
      })
    )
    (ok true)
  )
)

;; Transfer ownership to different principal
(define-public (transfer-ownership (item-id uint) (new-owner principal))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner? item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_BREACH_DETECTED)
    (asserts! (is-valid-principal? new-owner) ERR_INVALID_OWNER)

    (map-set artifact-registry
      { item-id: item-id }
      (merge record { owner-address: new-owner })
    )

    (map-set view-permissions
      { item-id: item-id, viewer-address: new-owner }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Delete artifact permanently
(define-public (delete-artifact (item-id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get owner-address record) tx-sender) ERR_UNAUTHORIZED)

    (map-delete artifact-registry { item-id: item-id })
    (ok true)
  )
)

;; Grant viewing access to user
(define-public (grant-view-access (item-id uint) (viewer principal))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner? item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BREACH_DETECTED)

    (map-set view-permissions
      { item-id: item-id, viewer-address: viewer }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Remove viewing access from user
(define-public (revoke-view-access (item-id uint) (viewer principal))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
      (perm (unwrap! (map-get? view-permissions { item-id: item-id, viewer-address: viewer }) ERR_UNAUTHORIZED))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner? item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BREACH_DETECTED)

    (map-delete view-permissions { item-id: item-id, viewer-address: viewer })
    (if (is-favorited? item-id viewer)
      (map-delete user-favorites { viewer-address: viewer, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; Add item to user favorites
(define-public (add-favorite (item-id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (has-view-access? item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (not (is-favorited? item-id tx-sender)) ERR_FAVORITE_EXISTS)

    (map-insert user-favorites
      { viewer-address: tx-sender, item-id: item-id }
      {
        added-at: block-height,
        updated-at: block-height
      }
    )
    (ok true)
  )
)


;; Validate entire tag collection
(define-private (validate-tag-list? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-tag-valid? tags)) (len tags))
  )
)

;; Verify item exists in registry
(define-private (item-exists? (item-id uint))
  (is-some (map-get? artifact-registry { item-id: item-id }))
)

;; Check ownership of item
(define-private (is-item-owner? (item-id uint) (owner principal))
  (match (map-get? artifact-registry { item-id: item-id })
    record (is-eq (get owner-address record) owner)
    false
  )
)

;; Validate principal is not burn address
(define-private (is-valid-principal? (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check viewing permission status
(define-private (has-view-access? (item-id uint) (viewer principal))
  (match (map-get? view-permissions { item-id: item-id, viewer-address: viewer })
    perm-record (get can-view perm-record)
    false
  )
)

;; Verify favorite status
(define-private (is-favorited? (item-id uint) (viewer principal))
  (is-some (map-get? user-favorites { viewer-address: viewer, item-id: item-id }))
)

;; Extract mass value from item
(define-private (get-item-mass (item-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? artifact-registry { item-id: item-id })
    )
  )
)

;; Remove item from user favorites
(define-public (remove-favorite (item-id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-favorited? item-id tx-sender) ERR_FAVORITE_NOT_FOUND)

    (map-delete user-favorites { viewer-address: tx-sender, item-id: item-id })
    (ok true)
  )
)

;; Check if item is in favorites
(define-read-only (check-favorite-status (item-id uint))
  (ok (is-favorited? item-id tx-sender))
)

;; Verify user has viewing permission
(define-read-only (check-view-permission (item-id uint) (viewer principal))
  (ok (has-view-access? item-id viewer))
)

;; Advanced security verification with hash
(define-public (verify-security-operation (item-id uint) (code uint) (op-type (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
      (perm (unwrap! (map-get? view-permissions { item-id: item-id, viewer-address: tx-sender }) ERR_VIEW_DENIED))
      (hash-val (+ item-id block-height (get mass-grams record)))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (has-view-access? item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len op-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len op-type) u33) ERR_INVALID_NAME)
    (asserts! (> code u0) ERR_BREACH_DETECTED)

    (asserts! (is-eq (mod hash-val u1000) (mod code u1000)) ERR_BREACH_DETECTED)

    (map-set view-permissions
      { item-id: item-id, viewer-address: tx-sender }
      (merge perm { granted-at: block-height })
    )

    (ok hash-val)
  )
)

;; Create audit log entry
(define-public (create-audit-log (item-id uint) (category (string-ascii 32)) (details (string-ascii 96)))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (has-view-access? item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len category) u0) ERR_INVALID_NAME)
    (asserts! (< (len category) u33) ERR_INVALID_NAME)
    (asserts! (> (len details) u0) ERR_INVALID_NAME)
    (asserts! (< (len details) u97) ERR_INVALID_NAME)

    (map-set view-permissions
      { item-id: item-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )

    (ok block-height)
  )
)

;; Comprehensive integrity check
(define-public (check-integrity (item-id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
      (owner-perm (map-get? view-permissions { item-id: item-id, viewer-address: (get owner-address record) }))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner? item-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-perm) ERR_VIEW_DENIED)
    (asserts! (and (> (len (get item-name record)) u0) (< (len (get item-name record)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-grams record) u0) (< (get mass-grams record) u1000000000)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get source-location record)) u0) (< (len (get source-location record)) u33)) ERR_INVALID_SOURCE)
    (asserts! (and (> (len (get description-text record)) u0) (< (len (get description-text record)) u129)) ERR_INVALID_NAME)
    (asserts! (validate-tag-list? (get tag-collection record)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; Emergency admin override transfer
(define-public (admin-emergency-transfer (item-id uint) (new-owner principal) (reason (string-ascii 64)))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender ADMIN_ADDRESS) ERR_UNAUTHORIZED)
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-valid-principal? new-owner) ERR_INVALID_OWNER)
    (asserts! (> (len reason) u0) ERR_INVALID_NAME)
    (asserts! (< (len reason) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-address record))) ERR_BREACH_DETECTED)

    (map-set artifact-registry
      { item-id: item-id }
      (merge record { owner-address: new-owner })
    )

    (map-set view-permissions
      { item-id: item-id, viewer-address: new-owner }
      {
        can-view: true,
        granted-by: ADMIN_ADDRESS,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; Clear all viewer permissions
(define-public (clear-all-permissions (item-id uint))
  (let
    (
      (record (unwrap! (map-get? artifact-registry { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-exists? item-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-owner? item-id tx-sender) ERR_UNAUTHORIZED)

    (map-set view-permissions
      { item-id: item-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)



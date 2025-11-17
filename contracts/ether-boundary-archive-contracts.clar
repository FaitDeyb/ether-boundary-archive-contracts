;; ether-boundary-archive

;; ========================================
;; ERROR DEFINITIONS
;; ========================================

(define-constant ERR_ASSET_NOT_FOUND (err u401))
(define-constant ERR_ALREADY_EXISTS (err u402))
(define-constant ERR_INVALID_NAME (err u403))
(define-constant ERR_MASS_OUT_OF_RANGE (err u404))
(define-constant ERR_NOT_AUTHORIZED (err u405))
(define-constant ERR_INVALID_POSITION (err u406))
(define-constant ERR_OPERATION_FAILED (err u407))
(define-constant ERR_ACCESS_DENIED (err u408))
(define-constant ERR_INVALID_INPUT (err u409))
(define-constant ERR_INVALID_ADDRESS (err u410))
(define-constant ERR_ALREADY_TRACKED (err u411))
(define-constant ERR_NOT_TRACKED (err u412))

;; ========================================
;; IMMUTABLE CONFIGURATION
;; ========================================

(define-constant CONTRACT_DEPLOYER tx-sender)

;; ========================================
;; GLOBAL STATE MANAGEMENT
;; ========================================

(define-data-var total-registered-assets uint u0)

;; ========================================
;; PRIMARY DATA STRUCTURES
;; ========================================

(define-map asset-metadata-store
  { asset-id: uint }
  {
    name-field: (string-ascii 64),
    owner-address: principal,
    weight-metric: uint,
    created-at-block: uint,
    location-data: (string-ascii 32),
    notes-field: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

(define-map access-control-matrix
  { asset-id: uint, viewer-address: principal }
  { 
    has-access: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

(define-map user-tracking-table
  { user-address: principal, asset-id: uint }
  {
    tracked-since: uint,
    last-modified: uint
  }
)

;; ========================================
;; VALIDATION UTILITIES
;; ========================================

(define-private (check-asset-exists (id uint))
  (is-some (map-get? asset-metadata-store { asset-id: id }))
)

(define-private (verify-ownership (id uint) (owner principal))
  (match (map-get? asset-metadata-store { asset-id: id })
    record (is-eq (get owner-address record) owner)
    false
  )
)

(define-private (validate-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

(define-private (check-access-rights (id uint) (viewer principal))
  (match (map-get? access-control-matrix { asset-id: id, viewer-address: viewer })
    access-rec (get has-access access-rec)
    false
  )
)

(define-private (is-tracking-active (id uint) (user principal))
  (is-some (map-get? user-tracking-table { user-address: user, asset-id: id }))
)

(define-private (retrieve-weight (id uint))
  (default-to u0 
    (get weight-metric 
      (map-get? asset-metadata-store { asset-id: id })
    )
  )
)

(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-tag-list (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

;; ========================================
;; CORE ASSET OPERATIONS
;; ========================================

(define-public (register-new-asset 
  (asset-name (string-ascii 64)) 
  (weight uint) 
  (position (string-ascii 32)) 
  (notes (string-ascii 128)) 
  (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-id (+ (var-get total-registered-assets) u1))
    )
    (asserts! (and (> (len asset-name) u0) (< (len asset-name) u65)) ERR_INVALID_NAME)
    (asserts! (and (> weight u0) (< weight u1000000000)) ERR_MASS_OUT_OF_RANGE)
    (asserts! (and (> (len position) u0) (< (len position) u33)) ERR_INVALID_POSITION)
    (asserts! (and (> (len notes) u0) (< (len notes) u129)) ERR_INVALID_NAME)
    (asserts! (validate-tag-list tags) ERR_INVALID_NAME)

    (map-insert asset-metadata-store
      { asset-id: next-id }
      {
        name-field: asset-name,
        owner-address: tx-sender,
        weight-metric: weight,
        created-at-block: block-height,
        location-data: position,
        notes-field: notes,
        tag-collection: tags
      }
    )

    (map-insert access-control-matrix
      { asset-id: next-id, viewer-address: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (var-set total-registered-assets next-id)
    (ok next-id)
  )
)

(define-public (modify-asset-details 
  (id uint) 
  (new-name (string-ascii 64)) 
  (new-weight uint) 
  (new-position (string-ascii 32)) 
  (new-notes (string-ascii 128)) 
  (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get owner-address current-record) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (and (> (len new-name) u0) (< (len new-name) u65)) ERR_INVALID_NAME)
    (asserts! (and (> new-weight u0) (< new-weight u1000000000)) ERR_MASS_OUT_OF_RANGE)
    (asserts! (and (> (len new-position) u0) (< (len new-position) u33)) ERR_INVALID_POSITION)
    (asserts! (and (> (len new-notes) u0) (< (len new-notes) u129)) ERR_INVALID_NAME)
    (asserts! (validate-tag-list new-tags) ERR_INVALID_NAME)

    (map-set asset-metadata-store
      { asset-id: id }
      (merge current-record { 
        name-field: new-name, 
        weight-metric: new-weight, 
        location-data: new-position, 
        notes-field: new-notes, 
        tag-collection: new-tags 
      })
    )
    (ok true)
  )
)

(define-public (remove-asset-permanently (id uint))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get owner-address current-record) tx-sender) ERR_NOT_AUTHORIZED)

    (map-delete asset-metadata-store { asset-id: id })
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP MANAGEMENT
;; ========================================

(define-public (transfer-asset-ownership (id uint) (new-owner principal))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_INVALID_INPUT)
    (asserts! (validate-address new-owner) ERR_INVALID_ADDRESS)

    (map-set asset-metadata-store
      { asset-id: id }
      (merge current-record { owner-address: new-owner })
    )

    (map-set access-control-matrix
      { asset-id: id, viewer-address: new-owner }
      {
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (emergency-ownership-override 
  (id uint) 
  (emergency-owner principal) 
  (reason (string-ascii 64)))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_NOT_AUTHORIZED)
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (validate-address emergency-owner) ERR_INVALID_ADDRESS)
    (asserts! (and (> (len reason) u0) (< (len reason) u65)) ERR_INVALID_NAME)
    (asserts! (not (is-eq emergency-owner (get owner-address current-record))) ERR_INVALID_INPUT)

    (map-set asset-metadata-store
      { asset-id: id }
      (merge current-record { owner-address: emergency-owner })
    )

    (map-set access-control-matrix
      { asset-id: id, viewer-address: emergency-owner }
      {
        has-access: true,
        granted-by: CONTRACT_DEPLOYER,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ACCESS CONTROL FUNCTIONS
;; ========================================

(define-public (grant-viewing-rights (id uint) (viewer principal))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_INVALID_INPUT)

    (map-set access-control-matrix
      { asset-id: id, viewer-address: viewer }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-viewing-rights (id uint) (viewer principal))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
      (access-rec (unwrap! (map-get? access-control-matrix { asset-id: id, viewer-address: viewer }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_INVALID_INPUT)

    (map-delete access-control-matrix { asset-id: id, viewer-address: viewer })

    (if (is-tracking-active id viewer)
      (map-delete user-tracking-table { user-address: viewer, asset-id: id })
      true
    )
    (ok true)
  )
)

(define-public (remove-all-access-rights (id uint))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership id tx-sender) ERR_NOT_AUTHORIZED)

    (map-set access-control-matrix
      { asset-id: id, viewer-address: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; USER TRACKING SYSTEM
;; ========================================

(define-public (add-to-tracking (id uint))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (check-access-rights id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-tracking-active id tx-sender)) ERR_ALREADY_TRACKED)

    (map-insert user-tracking-table
      { user-address: tx-sender, asset-id: id }
      {
        tracked-since: block-height,
        last-modified: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-tracking (id uint))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (is-tracking-active id tx-sender) ERR_NOT_TRACKED)

    (map-delete user-tracking-table { user-address: tx-sender, asset-id: id })
    (ok true)
  )
)

;; ========================================
;; AUTHENTICATION PROTOCOLS
;; ========================================

(define-public (execute-auth-verification 
  (id uint) 
  (auth-value uint) 
  (operation-name (string-ascii 32)))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
      (access-rec (unwrap! (map-get? access-control-matrix { asset-id: id, viewer-address: tx-sender }) ERR_ACCESS_DENIED))
      (hash-result (+ id block-height (get weight-metric current-record)))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (check-access-rights id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (and (> (len operation-name) u0) (< (len operation-name) u33)) ERR_INVALID_NAME)
    (asserts! (> auth-value u0) ERR_INVALID_INPUT)
    (asserts! (is-eq (mod hash-result u1000) (mod auth-value u1000)) ERR_INVALID_INPUT)

    (map-set access-control-matrix
      { asset-id: id, viewer-address: tx-sender }
      (merge access-rec { granted-at-block: block-height })
    )

    (ok hash-result)
  )
)

;; ========================================
;; AUDIT LOGGING
;; ========================================

(define-public (create-audit-entry 
  (id uint) 
  (action-type (string-ascii 32)) 
  (description (string-ascii 96)))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (check-access-rights id tx-sender) ERR_ACCESS_DENIED)
    (asserts! (and (> (len action-type) u0) (< (len action-type) u33)) ERR_INVALID_NAME)
    (asserts! (and (> (len description) u0) (< (len description) u97)) ERR_INVALID_NAME)

    (map-set access-control-matrix
      { asset-id: id, viewer-address: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; ========================================
;; INTEGRITY CHECKS
;; ========================================

(define-public (run-integrity-validation (id uint))
  (let
    (
      (current-record (unwrap! (map-get? asset-metadata-store { asset-id: id }) ERR_ASSET_NOT_FOUND))
      (owner-access (map-get? access-control-matrix { asset-id: id, viewer-address: (get owner-address current-record) }))
    )
    (asserts! (check-asset-exists id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-some owner-access) ERR_ACCESS_DENIED)
    (asserts! (and (> (len (get name-field current-record)) u0) (< (len (get name-field current-record)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get weight-metric current-record) u0) (< (get weight-metric current-record) u1000000000)) ERR_MASS_OUT_OF_RANGE)
    (asserts! (and (> (len (get location-data current-record)) u0) (< (len (get location-data current-record)) u33)) ERR_INVALID_POSITION)
    (asserts! (and (> (len (get notes-field current-record)) u0) (< (len (get notes-field current-record)) u129)) ERR_INVALID_NAME)
    (asserts! (validate-tag-list (get tag-collection current-record)) ERR_INVALID_NAME)

    (ok true)
  )
)



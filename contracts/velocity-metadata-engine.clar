;; velocity-metadata-engine
;; =========================================
;; Error Response Definitions and System Constants
;; =========================================

;; Response error codes for various system failures
(define-constant ERR-ASSET-NOT-FOUND (err u401))
(define-constant ERR-ASSET-EXISTS (err u402))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u403))
(define-constant ERR-INVALID-ASSET-NAME (err u404))
(define-constant ERR-INVALID-SCALE-VALUE (err u405))
(define-constant ERR-INVALID-RECIPIENT (err u406))
(define-constant ERR-ADMIN-ONLY-FUNCTION (err u407))
(define-constant ERR-ACCESS-DENIED (err u408))

;; Protocol administrator wallet address
(define-constant PROTOCOL-ADMIN tx-sender)

;; =========================================
;; State Variables and Data Storage Maps
;; =========================================

;; Global counter for tracking registered assets
(define-data-var total-registered-assets uint u0)

;; Primary asset registry mapping structure
(define-map quantum-asset-registry
  { asset-id: uint }
  {
    asset-title: (string-ascii 64),
    creator-wallet: principal,
    scale-factor: uint,
    creation-block: uint,
    description-text: (string-ascii 128),
    tag-list: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for asset visibility
(define-map access-control-matrix
  { asset-id: uint, authorized-user: principal }
  { has-access: bool }
)

;; =========================================
;; Private Utility Functions
;; =========================================

;; Validates if asset exists in the registry
(define-private (asset-exists-in-registry (asset-id uint))
  (is-some (map-get? quantum-asset-registry { asset-id: asset-id }))
)

;; Verifies creator ownership of specific asset
(define-private (verify-creator-ownership (asset-id uint) (wallet-address principal))
  (match (map-get? quantum-asset-registry { asset-id: asset-id })
    asset-data (is-eq (get creator-wallet asset-data) wallet-address)
    false
  )
)

;; Extracts scale factor from asset record
(define-private (get-asset-scale-factor (asset-id uint))
  (default-to u0 
    (get scale-factor 
      (map-get? quantum-asset-registry { asset-id: asset-id })
    )
  )
)

;; Validates individual tag descriptor format
(define-private (is-valid-tag-descriptor (tag-descriptor (string-ascii 32)))
  (and 
    (> (len tag-descriptor) u0)
    (< (len tag-descriptor) u33)
  )
)

;; Comprehensive tag list validation
(define-private (validate-complete-tag-list (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter is-valid-tag-descriptor tag-collection)) (len tag-collection))
  )
)

;; Text field length validation utility
(define-private (validate-text-boundaries (text-input (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-input) min-chars)
    (<= (len text-input) max-chars)
  )
)

;; Increments registry counter and returns previous value
(define-private (increment-asset-counter)
  (let ((previous-count (var-get total-registered-assets)))
    (var-set total-registered-assets (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Registers new asset entry in quantum registry
(define-public (create-quantum-asset (asset-title (string-ascii 64)) (scale-factor uint) (description-text (string-ascii 128)) (tag-list (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-registered-assets) u1))
    )
    ;; Parameter validation checks
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-INVALID-ASSET-NAME)
    (asserts! (and (> scale-factor u0) (< scale-factor u1000000000)) ERR-INVALID-SCALE-VALUE)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u129)) ERR-INVALID-ASSET-NAME)
    (asserts! (validate-complete-tag-list tag-list) ERR-INVALID-ASSET-NAME)

    ;; Insert new asset into registry
    (map-insert quantum-asset-registry
      { asset-id: next-asset-id }
      {
        asset-title: asset-title,
        creator-wallet: tx-sender,
        scale-factor: scale-factor,
        creation-block: block-height,
        description-text: description-text,
        tag-list: tag-list
      }
    )

    ;; Grant access permissions to creator
    (map-insert access-control-matrix
      { asset-id: next-asset-id, authorized-user: tx-sender }
      { has-access: true }
    )

    ;; Update global asset counter
    (var-set total-registered-assets next-asset-id)
    (ok next-asset-id)
  )
)

;; Modifies existing asset metadata completely
(define-public (update-asset-metadata (asset-id uint) (new-title (string-ascii 64)) (new-scale-factor uint) (new-description (string-ascii 128)) (new-tag-list (list 10 (string-ascii 32))))
  (let
    (
      (current-asset-data (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (asset-exists-in-registry asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-wallet current-asset-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-ASSET-NAME)
    (asserts! (and (> new-scale-factor u0) (< new-scale-factor u1000000000)) ERR-INVALID-SCALE-VALUE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-ASSET-NAME)
    (asserts! (validate-complete-tag-list new-tag-list) ERR-INVALID-ASSET-NAME)

    ;; Update asset registry with new metadata
    (map-set quantum-asset-registry
      { asset-id: asset-id }
      (merge current-asset-data { 
        asset-title: new-title, 
        scale-factor: new-scale-factor, 
        description-text: new-description, 
        tag-list: new-tag-list 
      })
    )
    (ok true)
  )
)

;; Transfers asset ownership to different wallet
(define-public (transfer-asset-ownership (asset-id uint) (recipient-wallet principal))
  (let
    (
      (current-asset-data (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-registry asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-wallet current-asset-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Update ownership record in registry
    (map-set quantum-asset-registry
      { asset-id: asset-id }
      (merge current-asset-data { creator-wallet: recipient-wallet })
    )
    (ok true)
  )
)

;; Retrieves asset description text by identifier
(define-public (get-asset-description (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description-text asset-record))
  )
)

;; Permanently removes asset from registry
(define-public (delete-quantum-asset (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-registry asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-wallet asset-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Remove asset from quantum registry
    (map-delete quantum-asset-registry { asset-id: asset-id })
    (ok true)
  )
)

;; Validates asset title format compliance
(define-public (check-title-format (asset-title (string-ascii 64)))
  (ok (and (> (len asset-title) u0) (<= (len asset-title) u64)))
)

;; Counts total tags assigned to specific asset
(define-public (get-asset-tag-count (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-registry { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get tag-list asset-record)))
  )
)

;; Verifies user access permissions for asset
(define-public (check-user-access-rights (asset-id uint) (user-wallet principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { asset-id: asset-id, authorized-user: user-wallet }))
    )
    (ok (is-some permission-record))
  )
)


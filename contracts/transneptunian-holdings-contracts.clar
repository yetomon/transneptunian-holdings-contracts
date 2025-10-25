;; transneptunian-holdings-log

;; ========================================
;; MAP STRUCTURES FOR DATA PERSISTENCE
;; ========================================

(define-map asset-records
  { asset-id: uint }
  {
    label-text: (string-ascii 64),
    custodian-address: principal,
    mass-grams: uint,
    genesis-height: uint,
    source-location: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

(define-map custodian-bookmarks
  { bookmark-holder: principal, bookmarked-asset: uint }
  {
    creation-height: uint,
    last-updated: uint
  }
)

(define-map access-permissions
  { asset-reference: uint, permitted-principal: principal }
  {
    access-enabled: bool,
    grantor-principal: principal,
    grant-height: uint
  }
)

;; ========================================
;; ERROR CODES AND SYSTEM CONSTANTS
;; ========================================

(define-constant ERR_ASSET_ABSENT (err u401))
(define-constant ERR_DUPLICATE_REGISTRY (err u402)) 
(define-constant ERR_MALFORMED_COORDINATES (err u406))
(define-constant ERR_UNAUTHORIZED_OPERATION (err u407))
(define-constant ERR_INVALID_LABEL (err u403))
(define-constant ERR_WEIGHT_BOUNDS_VIOLATED (err u404))
(define-constant ERR_PERMISSION_REJECTED (err u405))
(define-constant ERR_VIEW_RESTRICTED (err u408))
(define-constant ERR_INVALID_TOKEN (err u409))
(define-constant ERR_ADDRESS_INVALID (err u410))
(define-constant ERR_BOOKMARK_EXISTS (err u411))
(define-constant ERR_NO_BOOKMARK_FOUND (err u412))

(define-constant CONTRACT_DEPLOYER tx-sender)

;; ========================================
;; DATA STORAGE VARIABLES
;; ========================================

(define-data-var total-asset-entries uint u0)

;; ========================================
;; INTERNAL UTILITY OPERATIONS
;; ========================================

(define-private (asset-record-exists (asset-id uint))
  (is-some (map-get? asset-records { asset-id: asset-id }))
)

(define-private (is-custodian-of-asset (asset-id uint) (potential-custodian principal))
  (match (map-get? asset-records { asset-id: asset-id })
    record (is-eq (get custodian-address record) potential-custodian)
    false
  )
)

(define-private (validate-principal-format (target principal))
  (not (is-eq target 'ST000000000000000000002AMW42H))
)

(define-private (has-view-permission (asset-id uint) (requester principal))
  (match (map-get? access-permissions { asset-reference: asset-id, permitted-principal: requester })
    permission-record (get access-enabled permission-record)
    false
  )
)

(define-private (bookmark-entry-exists (asset-id uint) (holder principal))
  (is-some (map-get? custodian-bookmarks { bookmark-holder: holder, bookmarked-asset: asset-id }))
)

(define-private (get-asset-mass (asset-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? asset-records { asset-id: asset-id })
    )
  )
)

;; ========================================
;; LABEL VALIDATION SUBSYSTEM
;; ========================================

(define-private (is-label-valid (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

(define-private (validate-all-labels (label-set (list 10 (string-ascii 32))))
  (and
    (> (len label-set) u0)
    (<= (len label-set) u10)
    (is-eq (len (filter is-label-valid label-set)) (len label-set))
  )
)

;; ========================================
;; CORE ASSET REGISTRATION INTERFACE
;; ========================================

(define-public (register-new-asset (label (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                   (notes (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-asset-id (+ (var-get total-asset-entries) u1))
    )
    (asserts! (> (len label) u0) ERR_INVALID_LABEL)
    (asserts! (< (len label) u65) ERR_INVALID_LABEL)
    (asserts! (> mass u0) ERR_WEIGHT_BOUNDS_VIOLATED)
    (asserts! (< mass u1000000000) ERR_WEIGHT_BOUNDS_VIOLATED)
    (asserts! (> (len location) u0) ERR_MALFORMED_COORDINATES)
    (asserts! (< (len location) u33) ERR_MALFORMED_COORDINATES)
    (asserts! (> (len notes) u0) ERR_INVALID_LABEL)
    (asserts! (< (len notes) u129) ERR_INVALID_LABEL)
    (asserts! (validate-all-labels labels) ERR_INVALID_LABEL)

    (map-insert asset-records
      { asset-id: new-asset-id }
      {
        label-text: label,
        custodian-address: tx-sender,
        mass-grams: mass,
        genesis-height: block-height,
        source-location: location,
        metadata-notes: notes,
        classification-labels: labels
      }
    )

    (map-insert access-permissions
      { asset-reference: new-asset-id, permitted-principal: tx-sender }
      { 
        access-enabled: true,
        grantor-principal: tx-sender,
        grant-height: block-height
      }
    )
    (var-set total-asset-entries new-asset-id)
    (ok new-asset-id)
  )
)

(define-public (update-asset-metadata (asset-id uint) (new-label (string-ascii 64)) (new-mass uint) 
                                      (new-location (string-ascii 32)) (new-notes (string-ascii 128)) 
                                      (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (is-eq (get custodian-address existing-record) tx-sender) ERR_PERMISSION_REJECTED)
    (asserts! (> (len new-label) u0) ERR_INVALID_LABEL)
    (asserts! (< (len new-label) u65) ERR_INVALID_LABEL)
    (asserts! (> new-mass u0) ERR_WEIGHT_BOUNDS_VIOLATED)
    (asserts! (< new-mass u1000000000) ERR_WEIGHT_BOUNDS_VIOLATED)
    (asserts! (> (len new-location) u0) ERR_MALFORMED_COORDINATES)
    (asserts! (< (len new-location) u33) ERR_MALFORMED_COORDINATES)
    (asserts! (> (len new-notes) u0) ERR_INVALID_LABEL)
    (asserts! (< (len new-notes) u129) ERR_INVALID_LABEL)
    (asserts! (validate-all-labels new-labels) ERR_INVALID_LABEL)

    (map-set asset-records
      { asset-id: asset-id }
      (merge existing-record { 
        label-text: new-label, 
        mass-grams: new-mass, 
        source-location: new-location, 
        metadata-notes: new-notes, 
        classification-labels: new-labels 
      })
    )
    (ok true)
  )
)

(define-public (delete-asset-record (asset-id uint))
  (let
    (
      (record-to-delete (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (is-eq (get custodian-address record-to-delete) tx-sender) ERR_PERMISSION_REJECTED)

    (map-delete asset-records { asset-id: asset-id })
    (ok true)
  )
)

;; ========================================
;; BOOKMARK MANAGEMENT OPERATIONS
;; ========================================

(define-public (add-to-bookmarks (asset-id uint))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (has-view-permission asset-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (not (bookmark-entry-exists asset-id tx-sender)) ERR_BOOKMARK_EXISTS)

    (map-insert custodian-bookmarks
      { bookmark-holder: tx-sender, bookmarked-asset: asset-id }
      {
        creation-height: block-height,
        last-updated: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-bookmarks (asset-id uint))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (bookmark-entry-exists asset-id tx-sender) ERR_NO_BOOKMARK_FOUND)

    (map-delete custodian-bookmarks { bookmark-holder: tx-sender, bookmarked-asset: asset-id })
    (ok true)
  )
)

(define-read-only (check-bookmark-status (asset-id uint))
  (ok (bookmark-entry-exists asset-id tx-sender))
)

;; ========================================
;; ACCESS CONTROL ADMINISTRATION
;; ========================================

(define-public (grant-view-access (asset-id uint) (recipient principal))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (is-custodian-of-asset asset-id tx-sender) ERR_PERMISSION_REJECTED)
    (asserts! (not (is-eq recipient tx-sender)) ERR_INVALID_TOKEN)

    (map-set access-permissions
      { asset-reference: asset-id, permitted-principal: recipient }
      { 
        access-enabled: true,
        grantor-principal: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-view-access (asset-id uint) (target-principal principal))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
      (permission-check (unwrap! (map-get? access-permissions { asset-reference: asset-id, permitted-principal: target-principal }) ERR_PERMISSION_REJECTED))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (is-custodian-of-asset asset-id tx-sender) ERR_PERMISSION_REJECTED)
    (asserts! (not (is-eq target-principal tx-sender)) ERR_INVALID_TOKEN)

    (map-delete access-permissions { asset-reference: asset-id, permitted-principal: target-principal })
    (if (bookmark-entry-exists asset-id target-principal)
      (map-delete custodian-bookmarks { bookmark-holder: target-principal, bookmarked-asset: asset-id })
      true
    )
    (ok true)
  )
)

(define-read-only (check-access-permission (asset-id uint) (requester principal))
  (ok (has-view-permission asset-id requester))
)

;; ========================================
;; CUSTODIANSHIP TRANSFER FUNCTIONS
;; ========================================

(define-public (transfer-custodianship (asset-id uint) (new-custodian principal))
  (let
    (
      (existing-record (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (is-custodian-of-asset asset-id tx-sender) ERR_PERMISSION_REJECTED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_INVALID_TOKEN)
    (asserts! (validate-principal-format new-custodian) ERR_ADDRESS_INVALID)

    (map-set asset-records
      { asset-id: asset-id }
      (merge existing-record { custodian-address: new-custodian })
    )

    (map-set access-permissions
      { asset-reference: asset-id, permitted-principal: new-custodian }
      {
        access-enabled: true,
        grantor-principal: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ADVANCED SECURITY PROCEDURES
;; ========================================

(define-public (verify-access-token (asset-id uint) (token-value uint) (operation-label (string-ascii 32)))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
      (permission-check (unwrap! (map-get? access-permissions { asset-reference: asset-id, permitted-principal: tx-sender }) ERR_VIEW_RESTRICTED))
      (computed-hash (+ asset-id block-height (get mass-grams record-check)))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (has-view-permission asset-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (> (len operation-label) u0) ERR_INVALID_LABEL)
    (asserts! (< (len operation-label) u33) ERR_INVALID_LABEL)
    (asserts! (> token-value u0) ERR_INVALID_TOKEN)

    (asserts! (is-eq (mod computed-hash u1000) (mod token-value u1000)) ERR_INVALID_TOKEN)

    (map-set access-permissions
      { asset-reference: asset-id, permitted-principal: tx-sender }
      (merge permission-check { grant-height: block-height })
    )

    (ok computed-hash)
  )
)

(define-public (log-access-event (asset-id uint) (event-type (string-ascii 32)) (event-details (string-ascii 96)))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (has-view-permission asset-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (> (len event-type) u0) ERR_INVALID_LABEL)
    (asserts! (< (len event-type) u33) ERR_INVALID_LABEL)
    (asserts! (> (len event-details) u0) ERR_INVALID_LABEL)
    (asserts! (< (len event-details) u97) ERR_INVALID_LABEL)

    (map-set access-permissions
      { asset-reference: asset-id, permitted-principal: tx-sender }
      { 
        access-enabled: true,
        grantor-principal: tx-sender,
        grant-height: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (run-integrity-check (asset-id uint))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
      (custodian-permission (map-get? access-permissions { asset-reference: asset-id, permitted-principal: (get custodian-address record-check) }))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (is-custodian-of-asset asset-id tx-sender) ERR_PERMISSION_REJECTED)

    (asserts! (is-some custodian-permission) ERR_VIEW_RESTRICTED)
    (asserts! (and (> (len (get label-text record-check)) u0) (< (len (get label-text record-check)) u65)) ERR_INVALID_LABEL)
    (asserts! (and (> (get mass-grams record-check) u0) (< (get mass-grams record-check) u1000000000)) ERR_WEIGHT_BOUNDS_VIOLATED)
    (asserts! (and (> (len (get source-location record-check)) u0) (< (len (get source-location record-check)) u33)) ERR_MALFORMED_COORDINATES)
    (asserts! (and (> (len (get metadata-notes record-check)) u0) (< (len (get metadata-notes record-check)) u129)) ERR_INVALID_LABEL)
    (asserts! (validate-all-labels (get classification-labels record-check)) ERR_INVALID_LABEL)

    (ok true)
  )
)

;; ========================================
;; PRIVILEGED ADMINISTRATIVE FUNCTIONS
;; ========================================

(define-public (force-custodian-reassignment (asset-id uint) (override-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_PERMISSION_REJECTED)
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (validate-principal-format override-custodian) ERR_ADDRESS_INVALID)
    (asserts! (> (len reason) u0) ERR_INVALID_LABEL)
    (asserts! (< (len reason) u65) ERR_INVALID_LABEL)
    (asserts! (not (is-eq override-custodian (get custodian-address record-check))) ERR_INVALID_TOKEN)

    (map-set asset-records
      { asset-id: asset-id }
      (merge record-check { custodian-address: override-custodian })
    )

    (map-set access-permissions
      { asset-reference: asset-id, permitted-principal: override-custodian }
      {
        access-enabled: true,
        grantor-principal: CONTRACT_DEPLOYER,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (purge-all-permissions (asset-id uint))
  (let
    (
      (record-check (unwrap! (map-get? asset-records { asset-id: asset-id }) ERR_ASSET_ABSENT))
    )
    (asserts! (asset-record-exists asset-id) ERR_ASSET_ABSENT)
    (asserts! (is-custodian-of-asset asset-id tx-sender) ERR_PERMISSION_REJECTED)

    (map-set access-permissions
      { asset-reference: asset-id, permitted-principal: tx-sender }
      { 
        access-enabled: true,
        grantor-principal: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)


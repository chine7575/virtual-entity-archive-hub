;; Virtual Entity Archive Hub
;; Provides comprehensive infrastructure for decentralized asset registration and governance

;; -----------------------------
;; CORE PROTOCOL CONSTANTS
;; -----------------------------
(define-constant PROTOCOL-OWNER tx-sender)

;; Protocol response status identifiers
(define-constant ERROR-ASSET-NOT-FOUND (err u301))
(define-constant ERROR-ADMIN-ONLY-OPERATION (err u307))
(define-constant ERROR-DUPLICATE-REGISTRATION (err u302))
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERROR-INVALID-RECIPIENT (err u306))
(define-constant ERROR-ACCESS-DENIED (err u308))
(define-constant ERROR-MALFORMED-IDENTIFIER (err u303))
(define-constant ERROR-BOUNDARY-VIOLATION (err u304))

;; -----------------------------
;; PROTOCOL STATE VARIABLES
;; -----------------------------
;; Global counter tracking total registered assets
(define-data-var total-registered-assets uint u0)

;; -----------------------------
;; CORE DATA STRUCTURES
;; -----------------------------
;; Central asset metadata storage mapping
(define-map nexus-asset-vault
  { asset-identifier: uint }
  {
    asset-label: (string-ascii 64),
    originator: principal,
    magnitude: uint,
    genesis-height: uint,
    metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for asset permissions
(define-map access-control-matrix
  { asset-identifier: uint, accessor: principal }
  { view-authorized: bool }
)

;; -----------------------------
;; INTERNAL VALIDATION UTILITIES
;; -----------------------------
;; Confirms asset presence in registry
(define-private (registry-contains-asset? (asset-identifier uint))
  (is-some (map-get? nexus-asset-vault { asset-identifier: asset-identifier }))
)

;; Validates originator authority for specified asset
(define-private (validate-originator-rights? (asset-identifier uint) (claimant principal))
  (match (map-get? nexus-asset-vault { asset-identifier: asset-identifier })
    asset-data (is-eq (get originator asset-data) claimant)
    false
  )
)

;; Extracts magnitude value from asset record
(define-private (extract-asset-magnitude (asset-identifier uint))
  (default-to u0 
    (get magnitude 
      (map-get? nexus-asset-vault { asset-identifier: asset-identifier })
    )
  )
)

;; Validates individual classification tag format
(define-private (validate-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Performs comprehensive tag collection validation
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-tag-format? tags)) (len tags))
  )
)

;; Validates string boundaries against specified constraints
(define-private (check-string-boundaries (text (string-ascii 64)) (minimum uint) (maximum uint))
  (and 
    (>= (len text) minimum)
    (<= (len text) maximum)
  )
)

;; Increments global asset counter and returns previous value
(define-private (advance-counter)
  (let ((current-count (var-get total-registered-assets)))
    (var-set total-registered-assets (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; PUBLIC PROTOCOL INTERFACE
;; -----------------------------
;; Registers new digital asset in the nexus registry
(define-public (register-nexus-asset 
    (asset-label (string-ascii 64)) 
    (magnitude uint) 
    (metadata (string-ascii 128)) 
    (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-registered-assets) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (and (> (len asset-label) u0) (< (len asset-label) u65)) ERROR-MALFORMED-IDENTIFIER)
    (asserts! (and (> magnitude u0) (< magnitude u1000000000)) ERROR-BOUNDARY-VIOLATION)
    (asserts! (and (> (len metadata) u0) (< (len metadata) u129)) ERROR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection? classification-tags) ERROR-MALFORMED-IDENTIFIER)

    ;; Insert asset record into central vault
    (map-insert nexus-asset-vault
      { asset-identifier: next-asset-id }
      {
        asset-label: asset-label,
        originator: tx-sender,
        magnitude: magnitude,
        genesis-height: block-height,
        metadata: metadata,
        classification-tags: classification-tags
      }
    )

    ;; Establish originator access permissions
    (map-insert access-control-matrix
      { asset-identifier: next-asset-id, accessor: tx-sender }
      { view-authorized: true }
    )

    ;; Update global registry counter
    (var-set total-registered-assets next-asset-id)
    (ok next-asset-id)
  )
)

;; Validates asset label format compliance
(define-public (validate-asset-label-format (asset-label (string-ascii 64)))
  (ok (and (> (len asset-label) u0) (<= (len asset-label) u64)))
)

;; Retrieves comprehensive metadata for specified asset
(define-public (retrieve-asset-metadata (asset-identifier uint))
  (let
    (
      (asset-record (unwrap! (map-get? nexus-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (ok (get metadata asset-record))
  )
)

;; Verifies accessor permissions for asset viewing
(define-public (check-access-authorization (asset-identifier uint) (accessor principal))
  (let
    (
      (authorization-record (map-get? access-control-matrix { asset-identifier: asset-identifier, accessor: accessor }))
    )
    (ok (is-some authorization-record))
  )
)

;; Calculates total classification tags assigned to asset
(define-public (calculate-tag-count (asset-identifier uint))
  (let
    (
      (asset-record (unwrap! (map-get? nexus-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags asset-record)))
  )
)

;; Transfers asset ownership between principals
(define-public (execute-ownership-transfer (asset-identifier uint) (target-principal principal))
  (let
    (
      (asset-record (unwrap! (map-get? nexus-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (asserts! (registry-contains-asset? asset-identifier) ERROR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get originator asset-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)

    ;; Execute ownership modification
    (map-set nexus-asset-vault
      { asset-identifier: asset-identifier }
      (merge asset-record { originator: target-principal })
    )
    (ok true)
  )
)

;; Executes comprehensive asset metadata modification
(define-public (modify-asset-properties 
    (asset-identifier uint) 
    (updated-label (string-ascii 64)) 
    (updated-magnitude uint) 
    (updated-metadata (string-ascii 128)) 
    (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? nexus-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    ;; Multi-stage validation sequence
    (asserts! (registry-contains-asset? asset-identifier) ERROR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get originator asset-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERROR-MALFORMED-IDENTIFIER)
    (asserts! (and (> updated-magnitude u0) (< updated-magnitude u1000000000)) ERROR-BOUNDARY-VIOLATION)
    (asserts! (and (> (len updated-metadata) u0) (< (len updated-metadata) u129)) ERROR-MALFORMED-IDENTIFIER)
    (asserts! (validate-tag-collection? updated-tags) ERROR-MALFORMED-IDENTIFIER)

    ;; Apply comprehensive metadata updates
    (map-set nexus-asset-vault
      { asset-identifier: asset-identifier }
      (merge asset-record { 
        asset-label: updated-label, 
        magnitude: updated-magnitude, 
        metadata: updated-metadata, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Executes permanent asset removal from registry
(define-public (execute-asset-removal (asset-identifier uint))
  (let
    (
      (asset-record (unwrap! (map-get? nexus-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (asserts! (registry-contains-asset? asset-identifier) ERROR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get originator asset-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)

    ;; Execute permanent registry removal
    (map-delete nexus-asset-vault { asset-identifier: asset-identifier })
    (ok true)
  )
)


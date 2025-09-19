;; Dimensional Shard Matrix Contract
;; Advanced management system for dimensional shard specimens and their categorical organization
;; Implements comprehensive access control mechanisms and specimen attribute validation protocols

;; -----------------------------
;; Response Status Indicators  
;; -----------------------------
(define-constant ERR-SPECIMEN-NOT-FOUND (err u301))
(define-constant ERR-SPECIMEN-ALREADY-EXISTS (err u302)) 
(define-constant ERR-INVALID-DESIGNATION (err u303))
(define-constant ERR-INVALID-POTENCY-LEVEL (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-FORBIDDEN-OPERATION (err u307))
(define-constant ERR-VIEWING-RESTRICTED (err u308))

;; Core system administrator principal
(define-constant MATRIX-OVERSEER tx-sender)

;; -----------------------------
;; Data Storage Infrastructure
;; -----------------------------

;; Specimen authorization tracking system
(define-map access-control-matrix
  { specimen-id: uint, viewer-principal: principal }
  { access-authorized: bool }
)

;; Primary specimen data repository
(define-map dimensional-shard-vault
  { specimen-id: uint }
  {
    designation: (string-ascii 64),
    guardian-principal: principal, 
    potency-level: uint,
    creation-height: uint,
    narrative-log: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Global specimen counter for unique identification
(define-data-var total-specimen-count uint u0)

;; -----------------------------
;; Internal Validation Functions
;; -----------------------------

;; Verify specimen presence in vault system
(define-private (specimen-vault-contains? (specimen-id uint))
  (is-some (map-get? dimensional-shard-vault { specimen-id: specimen-id }))
)

;; Validate individual category tag format
(define-private (validate-single-category (category-tag (string-ascii 32)))
  (and 
    (> (len category-tag) u0)
    (< (len category-tag) u33)
  )
)

;; Comprehensive category tag list validation
(define-private (validate-category-collection (category-list (list 10 (string-ascii 32))))
  (and
    (> (len category-list) u0)
    (<= (len category-list) u10)
    (is-eq (len (filter validate-single-category category-list)) (len category-list))
  )
)

;; String length boundary verification utility
(define-private (verify-text-constraints (text-content (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len text-content) min-bound)
    (<= (len text-content) max-bound)
  )
)

;; Guardian authority verification for specimen
(define-private (verify-guardian-status? (specimen-id uint) (potential-guardian principal))
  (match (map-get? dimensional-shard-vault { specimen-id: specimen-id })
    specimen-data (is-eq (get guardian-principal specimen-data) potential-guardian)
    false
  )
)

;; Extract potency measurement from specimen data
(define-private (retrieve-potency-measurement (specimen-id uint))
  (default-to u0 
    (get potency-level 
      (map-get? dimensional-shard-vault { specimen-id: specimen-id })
    )
  )
)

;; Increment specimen registration counter
(define-private (increment-specimen-registry)
  (let ((current-count (var-get total-specimen-count)))
    (var-set total-specimen-count (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; Public Function Interface
;; -----------------------------

;; Specimen potency level validation interface
(define-public (verify-potency-bounds (potency-value uint))
  (ok (and (> potency-value u0) (< potency-value u1000000000)))
)

;; Retrieve specimen narrative documentation
(define-public (get-specimen-narrative (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? dimensional-shard-vault { specimen-id: specimen-id }) ERR-SPECIMEN-NOT-FOUND))
    )
    (ok (get narrative-log specimen-record))
  )
)

;; Category tag quantity calculation for specimen
(define-public (calculate-category-count (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? dimensional-shard-vault { specimen-id: specimen-id }) ERR-SPECIMEN-NOT-FOUND))
    )
    (ok (len (get category-tags specimen-record)))
  )
)

;; Access permission verification for viewer
(define-public (check-viewer-authorization (specimen-id uint) (viewer-principal principal))
  (let
    (
      (authorization-entry (map-get? access-control-matrix { specimen-id: specimen-id, viewer-principal: viewer-principal }))
    )
    (ok (is-some authorization-entry))
  )
)

;; Designation format compliance verification
(define-public (verify-designation-compliance (designation (string-ascii 64)))
  (ok (and (> (len designation) u0) (<= (len designation) u64)))
)

;; Register new dimensional shard specimen
(define-public (register-dimensional-specimen (designation (string-ascii 64)) (potency-level uint) (narrative-log (string-ascii 128)) (category-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-specimen-id (+ (var-get total-specimen-count) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (and (> (len designation) u0) (< (len designation) u65)) ERR-INVALID-DESIGNATION)
    (asserts! (and (> potency-level u0) (< potency-level u1000000000)) ERR-INVALID-POTENCY-LEVEL)
    (asserts! (and (> (len narrative-log) u0) (< (len narrative-log) u129)) ERR-INVALID-DESIGNATION)
    (asserts! (validate-category-collection category-tags) ERR-INVALID-DESIGNATION)

    ;; Store specimen data in vault
    (map-insert dimensional-shard-vault
      { specimen-id: next-specimen-id }
      {
        designation: designation,
        guardian-principal: tx-sender,
        potency-level: potency-level,
        creation-height: block-height,
        narrative-log: narrative-log,
        category-tags: category-tags
      }
    )

    ;; Grant initial access to specimen guardian
    (map-insert access-control-matrix
      { specimen-id: next-specimen-id, viewer-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Update global specimen counter
    (var-set total-specimen-count next-specimen-id)
    (ok next-specimen-id)
  )
)

;; Transfer guardian responsibilities for specimen
(define-public (transfer-specimen-guardianship (specimen-id uint) (new-guardian-principal principal))
  (let
    (
      (specimen-record (unwrap! (map-get? dimensional-shard-vault { specimen-id: specimen-id }) ERR-SPECIMEN-NOT-FOUND))
    )
    (asserts! (specimen-vault-contains? specimen-id) ERR-SPECIMEN-NOT-FOUND)
    (asserts! (is-eq (get guardian-principal specimen-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute guardianship transfer
    (map-set dimensional-shard-vault
      { specimen-id: specimen-id }
      (merge specimen-record { guardian-principal: new-guardian-principal })
    )
    (ok true)
  )
)

;; Comprehensive specimen record modification
(define-public (modify-specimen-attributes (specimen-id uint) (new-designation (string-ascii 64)) (new-potency-level uint) (new-narrative-log (string-ascii 128)) (new-category-tags (list 10 (string-ascii 32))))
  (let
    (
      (specimen-record (unwrap! (map-get? dimensional-shard-vault { specimen-id: specimen-id }) ERR-SPECIMEN-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (specimen-vault-contains? specimen-id) ERR-SPECIMEN-NOT-FOUND)
    (asserts! (is-eq (get guardian-principal specimen-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-designation) u0) (< (len new-designation) u65)) ERR-INVALID-DESIGNATION)
    (asserts! (and (> new-potency-level u0) (< new-potency-level u1000000000)) ERR-INVALID-POTENCY-LEVEL)
    (asserts! (and (> (len new-narrative-log) u0) (< (len new-narrative-log) u129)) ERR-INVALID-DESIGNATION)
    (asserts! (validate-category-collection new-category-tags) ERR-INVALID-DESIGNATION)

    ;; Apply modifications to specimen record
    (map-set dimensional-shard-vault
      { specimen-id: specimen-id }
      (merge specimen-record { 
        designation: new-designation, 
        potency-level: new-potency-level, 
        narrative-log: new-narrative-log, 
        category-tags: new-category-tags 
      })
    )
    (ok true)
  )
)

;; Permanent specimen removal from vault system
(define-public (remove-specimen-from-vault (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? dimensional-shard-vault { specimen-id: specimen-id }) ERR-SPECIMEN-NOT-FOUND))
    )
    (asserts! (specimen-vault-contains? specimen-id) ERR-SPECIMEN-NOT-FOUND)
    (asserts! (is-eq (get guardian-principal specimen-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute specimen removal from vault
    (map-delete dimensional-shard-vault { specimen-id: specimen-id })
    (ok true)
  )
)


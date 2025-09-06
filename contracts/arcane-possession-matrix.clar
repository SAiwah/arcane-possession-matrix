;; arcane-possession-matrix
;; for unique collectible items with comprehensive metadata validation and administrative oversight capabilities

;; -----------------------------
;; System Configuration Variables
;; -----------------------------

;; Global counter tracking total registered assets
(define-data-var total-asset-registry uint u0)

;; Primary asset storage mapping structure
(define-map digital-vault-entries
  { asset-serial: uint }
  {
    asset-title: (string-ascii 64),
    current-custodian: principal,
    physical-specs: uint,
    creation-timestamp: uint,
    detailed-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control permission mapping
(define-map custodian-access-matrix
  { asset-serial: uint, authorized-party: principal }
  { permission-status: bool }
)

;; -----------------------------
;; Protocol Authority Definition
;; -----------------------------

;; Primary system administrator designation
(define-constant VAULT-OVERSEER tx-sender)

;; -----------------------------
;; Error Response Definitions
;; -----------------------------

;; Asset lookup and validation errors
(define-constant ERR-ASSET-NOT-FOUND (err u401))
(define-constant ERR-DUPLICATE-ASSET-ID (err u402))
(define-constant ERR-TITLE-VALIDATION-FAILED (err u403))
(define-constant ERR-SPECIFICATIONS-OUT-OF-BOUNDS (err u404))
(define-constant ERR-UNAUTHORIZED-OPERATION (err u405))
(define-constant ERR-INVALID-RECIPIENT-ADDRESS (err u406))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u407))
(define-constant ERR-ACCESS-DENIED (err u408))

;; -----------------------------
;; Asset Validation Functions
;; -----------------------------

;; Verify asset existence in registry
(define-private (asset-registered-check (asset-serial uint))
  (is-some (map-get? digital-vault-entries { asset-serial: asset-serial }))
)

;; Confirm custodian ownership privileges
(define-private (custodian-validation-check (asset-serial uint) (candidate-custodian principal))
  (match (map-get? digital-vault-entries { asset-serial: asset-serial })
    vault-record (is-eq (get current-custodian vault-record) candidate-custodian)
    false
  )
)

;; Text content length boundary verification
(define-private (text-length-validation (content-string (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len content-string) min-chars)
    (<= (len content-string) max-chars)
  )
)

;; Classification tag format verification
(define-private (tag-format-validation (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

;; Complete tag collection validation
(define-private (tag-collection-validation (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter tag-format-validation tag-list)) (len tag-list))
  )
)

;; Registry counter increment operation
(define-private (increment-asset-counter)
  (let ((current-count (var-get total-asset-registry)))
    (var-set total-asset-registry (+ current-count u1))
    (ok current-count)
  )
)

;; Asset specification retrieval
(define-private (get-asset-specifications (asset-serial uint))
  (default-to u0 
    (get physical-specs 
      (map-get? digital-vault-entries { asset-serial: asset-serial })
    )
  )
)

;; -----------------------------
;; Public Interface Operations
;; -----------------------------

;; Asset registration with comprehensive validation
(define-public (create-vault-entry (asset-title (string-ascii 64)) (physical-specs uint) (detailed-description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-serial (+ (var-get total-asset-registry) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (and (> physical-specs u0) (< physical-specs u1000000000)) ERR-SPECIFICATIONS-OUT-OF-BOUNDS)
    (asserts! (and (> (len detailed-description) u0) (< (len detailed-description) u129)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (tag-collection-validation classification-tags) ERR-TITLE-VALIDATION-FAILED)

    ;; Asset record creation
    (map-insert digital-vault-entries
      { asset-serial: next-asset-serial }
      {
        asset-title: asset-title,
        current-custodian: tx-sender,
        physical-specs: physical-specs,
        creation-timestamp: block-height,
        detailed-description: detailed-description,
        classification-tags: classification-tags
      }
    )

    ;; Initial access permission establishment
    (map-insert custodian-access-matrix
      { asset-serial: next-asset-serial, authorized-party: tx-sender }
      { permission-status: true }
    )

    ;; Counter update and return
    (var-set total-asset-registry next-asset-serial)
    (ok next-asset-serial)
  )
)

;; Description retrieval interface
(define-public (fetch-asset-description (asset-serial uint))
  (let
    (
      (vault-record (unwrap! (map-get? digital-vault-entries { asset-serial: asset-serial }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get detailed-description vault-record))
  )
)

;; Access permission verification
(define-public (check-party-authorization (asset-serial uint) (authorized-party principal))
  (let
    (
      (access-record (map-get? custodian-access-matrix { asset-serial: asset-serial, authorized-party: authorized-party }))
    )
    (ok (is-some access-record))
  )
)

;; Classification tag counting utility
(define-public (enumerate-asset-tags (asset-serial uint))
  (let
    (
      (vault-record (unwrap! (map-get? digital-vault-entries { asset-serial: asset-serial }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-record)))
  )
)

;; Title format validation interface
(define-public (verify-title-format (asset-title (string-ascii 64)))
  (ok (and (> (len asset-title) u0) (<= (len asset-title) u64)))
)

;; Custodian transfer operation
(define-public (execute-custodian-transfer (asset-serial uint) (new-custodian principal))
  (let
    (
      (vault-record (unwrap! (map-get? digital-vault-entries { asset-serial: asset-serial }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered-check asset-serial) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-custodian vault-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)

    ;; Custodian record update
    (map-set digital-vault-entries
      { asset-serial: asset-serial }
      (merge vault-record { current-custodian: new-custodian })
    )
    (ok true)
  )
)

;; Asset metadata modification
(define-public (modify-vault-metadata (asset-serial uint) (updated-title (string-ascii 64)) (updated-specs uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-record (unwrap! (map-get? digital-vault-entries { asset-serial: asset-serial }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (asset-registered-check asset-serial) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-custodian vault-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (and (> updated-specs u0) (< updated-specs u1000000000)) ERR-SPECIFICATIONS-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-TITLE-VALIDATION-FAILED)
    (asserts! (tag-collection-validation updated-tags) ERR-TITLE-VALIDATION-FAILED)

    ;; Record update with new metadata
    (map-set digital-vault-entries
      { asset-serial: asset-serial }
      (merge vault-record { 
        asset-title: updated-title, 
        physical-specs: updated-specs, 
        detailed-description: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Asset removal from registry
(define-public (remove-vault-entry (asset-serial uint))
  (let
    (
      (vault-record (unwrap! (map-get? digital-vault-entries { asset-serial: asset-serial }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registered-check asset-serial) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-custodian vault-record) tx-sender) ERR-UNAUTHORIZED-OPERATION)

    ;; Registry entry deletion
    (map-delete digital-vault-entries { asset-serial: asset-serial })
    (ok true)
  )
)


;; OriginGuard - Heritage Validation Framework

;; =========================================================
;; Section A: System Error Definitions
;; =========================================================

;; Administrative and operational error constants

(define-constant invalid-resource-identifier (err u403))
(define-constant unauthorized-operation (err u400))
(define-constant resource-not-located (err u401))
(define-constant resource-already-exists (err u402))
(define-constant invalid-resource-dimensions (err u404))
(define-constant authentication-rejected (err u405))
(define-constant operation-not-permitted (err u406))
(define-constant insufficient-privileges (err u407))
(define-constant invalid-category-assignment (err u408))

;; =========================================================
;; Section B: Protocol State Management
;; =========================================================

;; Sequential counter for resource identification
(define-data-var resource-counter uint u0)

;; Protocol administrator - established at deployment
(define-constant system-administrator tx-sender)

;; =========================================================
;; Section C: Data Structure Definitions
;; =========================================================

;; Primary storage for digital heritage resources
(define-map heritage-catalog
  { resource-identifier: uint }
  {
    resource-name: (string-ascii 64),
    resource-custodian: principal,
    resource-magnitude: uint,
    catalog-timestamp: uint,
    resource-summary: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Registry of certified authentication specialists
(define-map specialist-registry
  { specialist: principal }
  { certification-status: bool }
)

;; Comprehensive authentication record system
(define-map verification-records
  { resource-identifier: uint }
  {
    verification-status: bool,
    verified-by: principal,
    verification-timestamp: uint,
    specialist-commentary: (string-ascii 256)
  }
)

;; Access control matrix for resource viewing
(define-map access-control-matrix
  { resource-identifier: uint, accessor: principal }
  { access-authorized: bool }
)

;; =========================================================
;; Section D: Internal Validation Functions
;; =========================================================

;; Confirm resource presence in catalog
(define-private (resource-is-cataloged? (resource-identifier uint))
  (is-some (map-get? heritage-catalog { resource-identifier: resource-identifier }))
)

;; Extract resource magnitude from catalog entry
(define-private (get-resource-magnitude (resource-identifier uint))
  (default-to u0
    (get resource-magnitude
      (map-get? heritage-catalog { resource-identifier: resource-identifier })
    )
  )
)

;; Validate custodial ownership of resource
(define-private (confirm-resource-custody (resource-identifier uint) (potential-custodian principal))
  (match (map-get? heritage-catalog { resource-identifier: resource-identifier })
    resource-entry (is-eq (get resource-custodian resource-entry) potential-custodian)
    false
  )
)

;; Ensure category tag meets protocol requirements
(define-private (validate-category-tag (tag (string-ascii 32)))
  (and
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive validation for category tag collections
(define-private (validate-category-collection (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-category-tag tag-collection)) (len tag-collection))
  )
)

;; =========================================================
;; Section E: Resource Cataloging Operations
;; =========================================================

;; Primary function for cataloging new digital heritage resources
(define-public (catalog-heritage-resource
                (name (string-ascii 64))
                (magnitude uint)
                (summary (string-ascii 128))
                (category-tags (list 10 (string-ascii 32))))
  (let
    (
      (new-resource-id (+ (var-get resource-counter) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (> (len name) u0) invalid-resource-identifier)
    (asserts! (< (len name) u65) invalid-resource-identifier)
    (asserts! (> magnitude u0) invalid-resource-dimensions)
    (asserts! (< magnitude u1000000000) invalid-resource-dimensions)
    (asserts! (> (len summary) u0) invalid-resource-identifier)
    (asserts! (< (len summary) u129) invalid-resource-identifier)
    (asserts! (validate-category-collection category-tags) invalid-category-assignment)

    ;; Initialize new heritage resource entry
    (map-insert heritage-catalog
      { resource-identifier: new-resource-id }
      {
        resource-name: name,
        resource-custodian: tx-sender,
        resource-magnitude: magnitude,
        catalog-timestamp: block-height,
        resource-summary: summary,
        category-tags: category-tags
      }
    )

    ;; Establish initial access privileges for custodian
    (map-insert access-control-matrix
      { resource-identifier: new-resource-id, accessor: tx-sender }
      { access-authorized: true }
    )

    ;; Update global resource counter
    (var-set resource-counter new-resource-id)

    ;; Return newly assigned resource identifier
    (ok new-resource-id)
  )
)

;; =========================================================
;; Section F: Resource Modification Operations
;; =========================================================

;; Comprehensive resource metadata modification function
(define-public (modify-resource-metadata
                (resource-identifier uint)
                (updated-name (string-ascii 64))
                (updated-magnitude uint)
                (updated-summary (string-ascii 128))
                (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (current-resource (unwrap! (map-get? heritage-catalog { resource-identifier: resource-identifier }) resource-not-located))
    )
    ;; Verify resource existence and custodial authority
    (asserts! (resource-is-cataloged? resource-identifier) resource-not-located)
    (asserts! (is-eq (get resource-custodian current-resource) tx-sender) operation-not-permitted)

    ;; Validate all updated metadata fields
    (asserts! (> (len updated-name) u0) invalid-resource-identifier)
    (asserts! (< (len updated-name) u65) invalid-resource-identifier)
    (asserts! (> updated-magnitude u0) invalid-resource-dimensions)
    (asserts! (< updated-magnitude u1000000000) invalid-resource-dimensions)
    (asserts! (> (len updated-summary) u0) invalid-resource-identifier)
    (asserts! (< (len updated-summary) u129) invalid-resource-identifier)
    (asserts! (validate-category-collection updated-categories) invalid-category-assignment)

    ;; Apply metadata updates to existing record
    (map-set heritage-catalog
      { resource-identifier: resource-identifier }
      (merge current-resource {
        resource-name: updated-name,
        resource-magnitude: updated-magnitude,
        resource-summary: updated-summary,
        category-tags: updated-categories
      })
    )

    (ok true)
  )
)

;; Transfer custodial responsibility to designated recipient
(define-public (transfer-resource-custody (resource-identifier uint) (new-custodian principal))
  (let
    (
      (current-resource (unwrap! (map-get? heritage-catalog { resource-identifier: resource-identifier }) resource-not-located))
    )
    ;; Confirm resource presence and custodial authority
    (asserts! (resource-is-cataloged? resource-identifier) resource-not-located)
    (asserts! (is-eq (get resource-custodian current-resource) tx-sender) operation-not-permitted)

    ;; Execute custodial transfer operation
    (map-set heritage-catalog
      { resource-identifier: resource-identifier }
      (merge current-resource { resource-custodian: new-custodian })
    )

    (ok true)
  )
)

;; =========================================================
;; Section G: Resource Lifecycle Management
;; =========================================================

;; Permanent removal of resource from heritage catalog
(define-public (remove-heritage-resource (resource-identifier uint))
  (let
    (
      (target-resource (unwrap! (map-get? heritage-catalog { resource-identifier: resource-identifier }) resource-not-located))
    )
    ;; Validate resource existence and custodial permissions
    (asserts! (resource-is-cataloged? resource-identifier) resource-not-located)
    (asserts! (is-eq (get resource-custodian target-resource) tx-sender) operation-not-permitted)

    ;; Execute resource removal from catalog
    (map-delete heritage-catalog { resource-identifier: resource-identifier })

    (ok true)
  )
)

;; =========================================================
;; Section H: Access Control Administration
;; =========================================================

;; Withdraw access authorization from specified accessor
(define-public (withdraw-access-authorization (resource-identifier uint) (target-accessor principal))
  (let
    (
      (target-resource (unwrap! (map-get? heritage-catalog { resource-identifier: resource-identifier }) resource-not-located))
    )
    ;; Validate resource existence and custodial authority
    (asserts! (resource-is-cataloged? resource-identifier) resource-not-located)
    (asserts! (is-eq (get resource-custodian target-resource) tx-sender) operation-not-permitted)
    (asserts! (not (is-eq target-accessor tx-sender)) invalid-resource-identifier) ;; Custodian cannot revoke self-access

    ;; Remove access authorization entry
    (map-delete access-control-matrix { resource-identifier: resource-identifier, accessor: target-accessor })

    (ok true)
  )
)

;; =========================================================
;; Section I: Resource Information Retrieval
;; =========================================================

;; Retrieve comprehensive resource information with access validation
(define-public (retrieve-resource-information (resource-identifier uint))
  (let
    (
      (target-resource (unwrap! (map-get? heritage-catalog { resource-identifier: resource-identifier }) resource-not-located))
      (access-authorization (map-get? access-control-matrix { resource-identifier: resource-identifier, accessor: tx-sender }))
    )
    ;; Confirm resource catalog presence
    (asserts! (resource-is-cataloged? resource-identifier) resource-not-located)

    ;; Comprehensive access privilege verification
    (asserts! (or
                (is-eq (get resource-custodian target-resource) tx-sender)
                (is-some access-authorization)
                (and (is-some access-authorization) (get access-authorized (unwrap! access-authorization insufficient-privileges)))
              )
              insufficient-privileges)

    ;; Return comprehensive resource metadata
    (ok target-resource)
  )
)

;; =========================================================
;; Section J: Authentication and Verification System
;; =========================================================

;; Execute comprehensive resource authentication with specialist verification
(define-public (execute-resource-authentication (resource-identifier uint) (authentication-report (string-ascii 256)))
  (let
    (
      (target-resource (unwrap! (map-get? heritage-catalog { resource-identifier: resource-identifier }) resource-not-located))
      (specialist-credentials (unwrap! (map-get? specialist-registry { specialist: tx-sender }) operation-not-permitted))
    )
    ;; Validate resource catalog presence
    (asserts! (resource-is-cataloged? resource-identifier) resource-not-located)

    ;; Verify specialist certification status
    (asserts! (get certification-status specialist-credentials) operation-not-permitted)

    (ok true)
  )
)


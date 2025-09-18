;; Property Registry Contract
;; Manages tokenized property collateral, territory tracking, and ownership

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-PROPERTY-EXISTS (err u1002))
(define-constant ERR-PROPERTY-NOT-FOUND (err u1003))
(define-constant ERR-INVALID-INPUT (err u1004))
(define-constant ERR-TERRITORY-OCCUPIED (err u1005))
(define-constant ERR-INVALID-VALUE (err u1006))

(define-constant MAX-TERRITORY-LENGTH u50)
(define-constant MAX-METADATA-LENGTH u200)
(define-constant CONTRACT-OWNER tx-sender)

;; Role authorization
(define-map role-owner principal bool)
(define-map role-registrar principal bool)

;; Property data structures
(define-map properties
  { property-id: uint }
  {
    owner: principal,
    territory: (string-ascii 50),
    value-estimate: uint,
    is-exclusive: bool,
    metadata: (string-ascii 200),
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map territory-properties
  { territory: (string-ascii 50) }
  { property-ids: (list 100 uint), count: uint }
)

(define-map property-audit
  { audit-id: uint }
  {
    property-id: uint,
    action: (string-ascii 30),
    actor: principal,
    timestamp: uint,
    metadata: (buff 32)
  }
)

;; State variables
(define-data-var next-property-id uint u1)
(define-data-var next-audit-id uint u1)

;; Initialize contract owner
(map-set role-owner CONTRACT-OWNER true)

;; Role management
(define-public (add-registrar (registrar principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set role-registrar registrar true))
  )
)

(define-public (remove-registrar (registrar principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-delete role-registrar registrar))
  )
)

;; Helper functions
(define-private (is-contract-owner)
  (default-to false (map-get? role-owner tx-sender))
)

(define-private (is-registrar)
  (default-to false (map-get? role-registrar tx-sender))
)

(define-private (is-authorized)
  (or (is-contract-owner) (is-registrar))
)

(define-private (validate-territory (territory (string-ascii 50)))
  (and 
    (> (len territory) u0)
    (<= (len territory) MAX-TERRITORY-LENGTH)
  )
)

(define-private (validate-metadata (metadata (string-ascii 200)))
  (<= (len metadata) MAX-METADATA-LENGTH)
)

(define-private (write-audit (property-id uint) (action (string-ascii 30)) (metadata (buff 32)))
  (let ((audit-id (var-get next-audit-id)))
    (map-set property-audit
      { audit-id: audit-id }
      {
        property-id: property-id,
        action: action,
        actor: tx-sender,
        timestamp: stacks-block-height,
        metadata: metadata
      }
    )
    (var-set next-audit-id (+ audit-id u1))
    audit-id
  )
)

;; Register new property
(define-public (register-property 
    (territory (string-ascii 50))
    (value-estimate uint)
    (is-exclusive bool)
    (metadata (string-ascii 200))
  )
  (let ((property-id (var-get next-property-id)))
    (asserts! (is-authorized) ERR-NOT-AUTHORIZED)
    (asserts! (validate-territory territory) ERR-INVALID-INPUT)
    (asserts! (validate-metadata metadata) ERR-INVALID-INPUT)
    (asserts! (> value-estimate u0) ERR-INVALID-VALUE)
    
    ;; Check if exclusive property conflicts with territory
    (asserts! 
      (if is-exclusive
        (is-eq (get count (default-to { property-ids: (list), count: u0 } 
          (map-get? territory-properties { territory: territory }))) u0)
        true
      )
      ERR-TERRITORY-OCCUPIED
    )
    
    ;; Register property
    (map-set properties
      { property-id: property-id }
      {
        owner: tx-sender,
        territory: territory,
        value-estimate: value-estimate,
        is-exclusive: is-exclusive,
        metadata: metadata,
        created-at: stacks-block-height,
        status: "active"
      }
    )
    
    ;; Update territory mapping
    (let ((existing-territory (default-to { property-ids: (list), count: u0 } 
            (map-get? territory-properties { territory: territory }))))
      (map-set territory-properties
        { territory: territory }
        {
          property-ids: (unwrap! (as-max-len? (append (get property-ids existing-territory) property-id) u100) ERR-INVALID-INPUT),
          count: (+ (get count existing-territory) u1)
        }
      )
    )
    
    ;; Write audit trail
    (write-audit property-id "registered" 0x00)
    
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

;; Update property status
(define-public (update-property-status (property-id uint) (new-status (string-ascii 20)))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND)))
    (asserts! (or (is-authorized) (is-eq (get owner property) tx-sender)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len new-status) u0) ERR-INVALID-INPUT)
    
    (map-set properties
      { property-id: property-id }
      (merge property { status: new-status })
    )
    
    ;; Write audit trail
    (write-audit property-id "status-updated" 0x01)
    (ok true)
  )
)

;; Transfer property ownership
(define-public (transfer-property (property-id uint) (new-owner principal))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND)))
    (asserts! (is-eq (get owner property) tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set properties
      { property-id: property-id }
      (merge property { owner: new-owner })
    )
    
    ;; Write audit trail
    (write-audit property-id "transferred" 0x02)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-territory-properties (territory (string-ascii 50)))
  (map-get? territory-properties { territory: territory })
)

(define-read-only (get-property-audit (audit-id uint))
  (map-get? property-audit { audit-id: audit-id })
)

(define-read-only (get-next-property-id)
  (var-get next-property-id)
)

(define-read-only (is-property-owner (property-id uint) (principal-check principal))
  (match (map-get? properties { property-id: property-id })
    property (is-eq (get owner property) principal-check)
    false
  )
)
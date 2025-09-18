;; Revenue Verifier Contract
;; Manages revenue reporting, verifier confirmations, and liquidation triggers

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u4001))
(define-constant ERR-REVENUE-NOT-FOUND (err u4002))
(define-constant ERR-INVALID-INPUT (err u4003))
(define-constant ERR-INVALID-BPS (err u4004))
(define-constant ERR-ALREADY-VERIFIED (err u4005))
(define-constant ERR-INSUFFICIENT-VERIFICATIONS (err u4006))
(define-constant ERR-LIQUIDATION-THRESHOLD-NOT-MET (err u4007))

(define-constant MAX-BPS u10000) ;; 100% = 10000 basis points
(define-constant MIN-REVENUE-AMOUNT u100000) ;; 0.1 STX minimum
(define-constant REQUIRED-VERIFICATIONS u2) ;; Minimum verifications for confirmation
(define-constant LIQUIDATION-THRESHOLD-BPS u7500) ;; 75% revenue drop triggers liquidation
(define-constant CONTRACT-OWNER tx-sender)

;; Basis points helper constants
(define-constant BPS-100-PERCENT u10000)
(define-constant BPS-1-PERCENT u100)

;; Role authorization
(define-map role-owner principal bool)
(define-map role-verifier principal bool)
(define-map role-liquidation-manager principal bool)

;; Revenue reports
(define-map revenue-reports
  { revenue-id: uint }
  {
    loan-id: uint,
    property-id: uint,
    borrower: principal,
    reported-amount: uint,
    period-start: uint,
    period-end: uint,
    created-at: uint,
    status: (string-ascii 25), ;; submitted, verified, disputed, liquidation-triggered
    verification-count: uint,
    metadata: (string-ascii 200)
  }
)

(define-map revenue-verifications
  { revenue-id: uint, verifier: principal }
  {
    verified-amount: uint,
    verification-status: (string-ascii 25), ;; approved, rejected, disputed
    verified-at: uint,
    notes: (string-ascii 200)
  }
)

(define-map property-revenue-history
  { property-id: uint, period: uint }
  {
    revenue-id: uint,
    verified-amount: uint,
    verification-date: uint
  }
)

(define-map liquidation-triggers
  { trigger-id: uint }
  {
    loan-id: uint,
    property-id: uint,
    revenue-decline-bps: uint,
    triggered-at: uint,
    triggered-by: principal,
    status: (string-ascii 25) ;; active, processed, cancelled
  }
)

(define-map revenue-audit
  { audit-id: uint }
  {
    revenue-id: uint,
    action: (string-ascii 30),
    actor: principal,
    timestamp: uint,
    metadata: (buff 32)
  }
)

;; State variables
(define-data-var next-revenue-id uint u1)
(define-data-var next-trigger-id uint u1)
(define-data-var next-audit-id uint u1)

;; Initialize contract owner
(map-set role-owner CONTRACT-OWNER true)

;; Role management
(define-public (add-verifier (verifier principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set role-verifier verifier true))
  )
)

(define-public (add-liquidation-manager (manager principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set role-liquidation-manager manager true))
  )
)

(define-public (remove-verifier (verifier principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-delete role-verifier verifier))
  )
)

;; Helper functions
(define-private (is-contract-owner)
  (default-to false (map-get? role-owner tx-sender))
)

(define-private (is-verifier)
  (default-to false (map-get? role-verifier tx-sender))
)

(define-private (is-liquidation-manager)
  (default-to false (map-get? role-liquidation-manager tx-sender))
)

(define-private (validate-bps (bps uint))
  (<= bps MAX-BPS)
)

(define-private (calculate-bps-amount (amount uint) (bps uint))
  (/ (* amount bps) BPS-100-PERCENT)
)

(define-private (calculate-decline-bps (previous-amount uint) (current-amount uint))
  (if (is-eq previous-amount u0)
    u0
    (if (>= current-amount previous-amount)
      u0
      (let ((decline (- previous-amount current-amount)))
        (/ (* decline BPS-100-PERCENT) previous-amount)
      )
    )
  )
)

(define-private (write-audit (revenue-id uint) (action (string-ascii 30)) (metadata (buff 32)))
  (let ((audit-id (var-get next-audit-id)))
    (map-set revenue-audit
      { audit-id: audit-id }
      {
        revenue-id: revenue-id,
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

;; Submit revenue report
(define-public (submit-revenue-report
    (loan-id uint)
    (property-id uint)
    (reported-amount uint)
    (period-start uint)
    (period-end uint)
    (metadata (string-ascii 200))
  )
  (let ((revenue-id (var-get next-revenue-id)))
    (asserts! (>= reported-amount MIN-REVENUE-AMOUNT) ERR-INVALID-INPUT)
    (asserts! (< period-start period-end) ERR-INVALID-INPUT)
    (asserts! (<= (len metadata) u200) ERR-INVALID-INPUT)
    
    ;; Create revenue report
    (map-set revenue-reports
      { revenue-id: revenue-id }
      {
        loan-id: loan-id,
        property-id: property-id,
        borrower: tx-sender,
        reported-amount: reported-amount,
        period-start: period-start,
        period-end: period-end,
        created-at: stacks-block-height,
        status: "submitted",
        verification-count: u0,
        metadata: metadata
      }
    )
    
    ;; Write audit trail
    (write-audit revenue-id "submitted" 0x00)
    
    (var-set next-revenue-id (+ revenue-id u1))
    (ok revenue-id)
  )
)

;; Verify revenue report
(define-public (verify-revenue
    (revenue-id uint)
    (verified-amount uint)
    (verification-status (string-ascii 25))
    (notes (string-ascii 200))
  )
  (let ((report (unwrap! (map-get? revenue-reports { revenue-id: revenue-id }) ERR-REVENUE-NOT-FOUND)))
    (asserts! (is-verifier) ERR-NOT-AUTHORIZED)
    (asserts! (>= verified-amount MIN-REVENUE-AMOUNT) ERR-INVALID-INPUT)
    (asserts! (or (is-eq verification-status "approved") 
                  (is-eq verification-status "rejected") 
                  (is-eq verification-status "disputed")) ERR-INVALID-INPUT)
    
    ;; Check if already verified by this verifier
    (asserts! (is-none (map-get? revenue-verifications { revenue-id: revenue-id, verifier: tx-sender })) 
              ERR-ALREADY-VERIFIED)
    
    ;; Record verification
    (map-set revenue-verifications
      { revenue-id: revenue-id, verifier: tx-sender }
      {
        verified-amount: verified-amount,
        verification-status: verification-status,
        verified-at: stacks-block-height,
        notes: notes
      }
    )
    
    ;; Update verification count if approved
    (if (is-eq verification-status "approved")
      (let ((new-count (+ (get verification-count report) u1)))
        (map-set revenue-reports
          { revenue-id: revenue-id }
          (merge report {
            verification-count: new-count,
            status: (if (>= new-count REQUIRED-VERIFICATIONS) "verified" "submitted")
          })
        )
        
        ;; Update property revenue history if verified
        (if (>= new-count REQUIRED-VERIFICATIONS)
          (map-set property-revenue-history
            { property-id: (get property-id report), period: (get period-start report) }
            {
              revenue-id: revenue-id,
              verified-amount: verified-amount,
              verification-date: stacks-block-height
            }
          )
          true
        )
      )
      ;; If rejected or disputed, update status
      (map-set revenue-reports
        { revenue-id: revenue-id }
        (merge report { status: verification-status })
      )
    )
    
    ;; Write audit trail
    (write-audit revenue-id "verified" 0x01)
    (ok true)
  )
)

;; Check liquidation threshold and trigger if necessary
(define-public (check-liquidation-threshold (loan-id uint) (property-id uint) (current-revenue-id uint))
  (let (
    (current-report (unwrap! (map-get? revenue-reports { revenue-id: current-revenue-id }) ERR-REVENUE-NOT-FOUND))
    (current-period (get period-start current-report))
  )
    (asserts! (or (is-liquidation-manager) (is-verifier)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status current-report) "verified") ERR-INSUFFICIENT-VERIFICATIONS)
    
    ;; Get previous period revenue (assuming monthly periods)
    (let ((previous-period (- current-period u4320))) ;; ~30 days in blocks
      (match (map-get? property-revenue-history { property-id: property-id, period: previous-period })
        previous-history
        (let (
          (previous-amount (get verified-amount previous-history))
          (current-amount (get reported-amount current-report))
          (decline-bps (calculate-decline-bps previous-amount current-amount))
        )
          (if (>= decline-bps LIQUIDATION-THRESHOLD-BPS)
            (let ((trigger-id (var-get next-trigger-id)))
              ;; Trigger liquidation
              (map-set liquidation-triggers
                { trigger-id: trigger-id }
                {
                  loan-id: loan-id,
                  property-id: property-id,
                  revenue-decline-bps: decline-bps,
                  triggered-at: stacks-block-height,
                  triggered-by: tx-sender,
                  status: "active"
                }
              )
              
              ;; Update revenue report status
              (map-set revenue-reports
                { revenue-id: current-revenue-id }
                (merge current-report { status: "liquidation-triggered" })
              )
              
              ;; Write audit trail
              (write-audit current-revenue-id "liquidation-triggered" 0x02)
              
              (var-set next-trigger-id (+ trigger-id u1))
              (ok trigger-id)
            )
            ERR-LIQUIDATION-THRESHOLD-NOT-MET
          )
        )
        ;; No previous data available
        ERR-LIQUIDATION-THRESHOLD-NOT-MET
      )
    )
  )
)

;; Process liquidation trigger
(define-public (process-liquidation-trigger (trigger-id uint))
  (let ((trigger (unwrap! (map-get? liquidation-triggers { trigger-id: trigger-id }) ERR-REVENUE-NOT-FOUND)))
    (asserts! (is-liquidation-manager) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status trigger) "active") ERR-INVALID-INPUT)
    
    (map-set liquidation-triggers
      { trigger-id: trigger-id }
      (merge trigger { status: "processed" })
    )
    
    (ok true)
  )
)

;; Cancel liquidation trigger
(define-public (cancel-liquidation-trigger (trigger-id uint))
  (let ((trigger (unwrap! (map-get? liquidation-triggers { trigger-id: trigger-id }) ERR-REVENUE-NOT-FOUND)))
    (asserts! (or (is-liquidation-manager) (is-contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status trigger) "active") ERR-INVALID-INPUT)
    
    (map-set liquidation-triggers
      { trigger-id: trigger-id }
      (merge trigger { status: "cancelled" })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-revenue-report (revenue-id uint))
  (map-get? revenue-reports { revenue-id: revenue-id })
)

(define-read-only (get-revenue-verification (revenue-id uint) (verifier principal))
  (map-get? revenue-verifications { revenue-id: revenue-id, verifier: verifier })
)

(define-read-only (get-property-revenue-history (property-id uint) (period uint))
  (map-get? property-revenue-history { property-id: property-id, period: period })
)

(define-read-only (get-liquidation-trigger (trigger-id uint))
  (map-get? liquidation-triggers { trigger-id: trigger-id })
)

(define-read-only (get-revenue-audit (audit-id uint))
  (map-get? revenue-audit { audit-id: audit-id })
)

(define-read-only (calculate-revenue-decline (previous-amount uint) (current-amount uint))
  (calculate-decline-bps previous-amount current-amount)
)

(define-read-only (is-liquidation-threshold-met (decline-bps uint))
  (>= decline-bps LIQUIDATION-THRESHOLD-BPS)
)

(define-read-only (get-next-revenue-id)
  (var-get next-revenue-id)
)
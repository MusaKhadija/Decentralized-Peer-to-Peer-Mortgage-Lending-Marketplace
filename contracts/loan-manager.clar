;; Loan Manager Contract
;; Manages loan creation, lifecycle, and state transitions

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u2001))
(define-constant ERR-LOAN-NOT-FOUND (err u2002))
(define-constant ERR-INVALID-STATE (err u2003))
(define-constant ERR-INVALID-INPUT (err u2004))
(define-constant ERR-INVALID-BPS (err u2005))
(define-constant ERR-LOAN-EXISTS (err u2006))

(define-constant MAX-BPS u10000) ;; 100% = 10000 basis points
(define-constant MIN-LOAN-AMOUNT u1000000) ;; 1 STX minimum
(define-constant MAX-TERM-BLOCKS u1051200) ;; ~2 years in blocks
(define-constant CONTRACT-OWNER tx-sender)

;; Basis points helper constants
(define-constant BPS-100-PERCENT u10000)
(define-constant BPS-1-PERCENT u100)

;; Role authorization
(define-map role-owner principal bool)
(define-map role-loan-officer principal bool)
(define-map role-liquidator principal bool)

;; Loan states: requested, active, repaid, defaulted, liquidated
(define-map loans
  { loan-id: uint }
  {
    borrower: principal,
    property-id: uint,
    amount-requested: uint,
    interest-rate-bps: uint,
    term-blocks: uint,
    created-at: uint,
    funded-at: (optional uint),
    status: (string-ascii 20),
    escrow-id: (optional uint),
    amount-repaid: uint,
    last-payment-block: (optional uint)
  }
)

(define-map loan-terms
  { loan-id: uint }
  {
    monthly-payment: uint,
    late-fee-bps: uint,
    grace-period-blocks: uint,
    collateral-ratio-bps: uint
  }
)

(define-map loan-audit
  { audit-id: uint }
  {
    loan-id: uint,
    action: (string-ascii 30),
    actor: principal,
    timestamp: uint,
    metadata: (buff 32)
  }
)

;; State variables
(define-data-var next-loan-id uint u1)
(define-data-var next-audit-id uint u1)

;; Initialize contract owner
(map-set role-owner CONTRACT-OWNER true)

;; Role management
(define-public (add-loan-officer (officer principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set role-loan-officer officer true))
  )
)

(define-public (add-liquidator (liquidator principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set role-liquidator liquidator true))
  )
)

;; Helper functions
(define-private (is-contract-owner)
  (default-to false (map-get? role-owner tx-sender))
)

(define-private (is-loan-officer)
  (default-to false (map-get? role-loan-officer tx-sender))
)

(define-private (is-liquidator)
  (default-to false (map-get? role-liquidator tx-sender))
)

(define-private (is-authorized-admin)
  (or (is-contract-owner) (is-loan-officer))
)

(define-private (validate-bps (bps uint))
  (<= bps MAX-BPS)
)

(define-private (calculate-bps-amount (amount uint) (bps uint))
  (/ (* amount bps) BPS-100-PERCENT)
)

(define-private (write-audit (loan-id uint) (action (string-ascii 30)) (metadata (buff 32)))
  (let ((audit-id (var-get next-audit-id)))
    (map-set loan-audit
      { audit-id: audit-id }
      {
        loan-id: loan-id,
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

(define-private (validate-state-transition (current-status (string-ascii 20)) (new-status (string-ascii 20)))
  (if (is-eq current-status "requested")
    (or (is-eq new-status "active") (is-eq new-status "cancelled"))
    (if (is-eq current-status "active")
      (or (is-eq new-status "repaid") (is-eq new-status "defaulted"))
      (if (is-eq current-status "defaulted")
        (is-eq new-status "liquidated")
        false
      )
    )
  )
)

;; Create loan request
(define-public (create-loan-request
    (property-id uint)
    (amount-requested uint)
    (interest-rate-bps uint)
    (term-blocks uint)
    (monthly-payment uint)
    (late-fee-bps uint)
    (grace-period-blocks uint)
    (collateral-ratio-bps uint)
  )
  (let ((loan-id (var-get next-loan-id)))
    (asserts! (>= amount-requested MIN-LOAN-AMOUNT) ERR-INVALID-INPUT)
    (asserts! (validate-bps interest-rate-bps) ERR-INVALID-BPS)
    (asserts! (validate-bps late-fee-bps) ERR-INVALID-BPS)
    (asserts! (validate-bps collateral-ratio-bps) ERR-INVALID-BPS)
    (asserts! (<= term-blocks MAX-TERM-BLOCKS) ERR-INVALID-INPUT)
    (asserts! (> monthly-payment u0) ERR-INVALID-INPUT)
    
    ;; Create loan
    (map-set loans
      { loan-id: loan-id }
      {
        borrower: tx-sender,
        property-id: property-id,
        amount-requested: amount-requested,
        interest-rate-bps: interest-rate-bps,
        term-blocks: term-blocks,
        created-at: stacks-block-height,
        funded-at: none,
        status: "requested",
        escrow-id: none,
        amount-repaid: u0,
        last-payment-block: none
      }
    )
    
    ;; Set loan terms
    (map-set loan-terms
      { loan-id: loan-id }
      {
        monthly-payment: monthly-payment,
        late-fee-bps: late-fee-bps,
        grace-period-blocks: grace-period-blocks,
        collateral-ratio-bps: collateral-ratio-bps
      }
    )
    
    ;; Write audit trail
    (write-audit loan-id "requested" 0x00)
    
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

;; Activate loan (after funding)
(define-public (activate-loan (loan-id uint) (escrow-id uint))
  (let ((loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR-LOAN-NOT-FOUND)))
    (asserts! (is-authorized-admin) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) "requested") ERR-INVALID-STATE)
    
    (map-set loans
      { loan-id: loan-id }
      (merge loan {
        status: "active",
        funded-at: (some stacks-block-height),
        escrow-id: (some escrow-id)
      })
    )
    
    ;; Write audit trail
    (write-audit loan-id "activated" 0x01)
    (ok true)
  )
)

;; Record loan payment
(define-public (record-payment (loan-id uint) (payment-amount uint))
  (let ((loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR-LOAN-NOT-FOUND)))
    (asserts! (or (is-authorized-admin) (is-eq (get borrower loan) tx-sender)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) "active") ERR-INVALID-STATE)
    (asserts! (> payment-amount u0) ERR-INVALID-INPUT)
    
    (let ((new-amount-repaid (+ (get amount-repaid loan) payment-amount)))
      (map-set loans
        { loan-id: loan-id }
        (merge loan {
          amount-repaid: new-amount-repaid,
          last-payment-block: (some stacks-block-height),
          status: (if (>= new-amount-repaid (get amount-requested loan)) "repaid" "active")
        })
      )
      
      ;; Write audit trail
      (write-audit loan-id "payment-recorded" 0x02)
      (ok true)
    )
  )
)

;; Mark loan as defaulted
(define-public (mark-defaulted (loan-id uint))
  (let ((loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR-LOAN-NOT-FOUND)))
    (asserts! (is-authorized-admin) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) "active") ERR-INVALID-STATE)
    
    (map-set loans
      { loan-id: loan-id }
      (merge loan { status: "defaulted" })
    )
    
    ;; Write audit trail
    (write-audit loan-id "defaulted" 0x03)
    (ok true)
  )
)

;; Mark loan as liquidated
(define-public (mark-liquidated (loan-id uint))
  (let ((loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR-LOAN-NOT-FOUND)))
    (asserts! (or (is-liquidator) (is-authorized-admin)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) "defaulted") ERR-INVALID-STATE)
    
    (map-set loans
      { loan-id: loan-id }
      (merge loan { status: "liquidated" })
    )
    
    ;; Write audit trail
    (write-audit loan-id "liquidated" 0x04)
    (ok true)
  )
)

;; Cancel loan request
(define-public (cancel-loan (loan-id uint))
  (let ((loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR-LOAN-NOT-FOUND)))
    (asserts! (or (is-authorized-admin) (is-eq (get borrower loan) tx-sender)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status loan) "requested") ERR-INVALID-STATE)
    
    (map-set loans
      { loan-id: loan-id }
      (merge loan { status: "cancelled" })
    )
    
    ;; Write audit trail
    (write-audit loan-id "cancelled" 0x05)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

(define-read-only (get-loan-terms (loan-id uint))
  (map-get? loan-terms { loan-id: loan-id })
)

(define-read-only (get-loan-audit (audit-id uint))
  (map-get? loan-audit { audit-id: audit-id })
)

(define-read-only (calculate-interest (principal uint) (rate-bps uint) (blocks uint))
  ;; Simple interest calculation: P * R * T / 10000
  (let ((annual-interest (calculate-bps-amount principal rate-bps)))
    (/ (* annual-interest blocks) u52560) ;; ~1 year in blocks
  )
)

(define-read-only (calculate-late-fee (payment-amount uint) (late-fee-bps uint))
  (calculate-bps-amount payment-amount late-fee-bps)
)

(define-read-only (get-next-loan-id)
  (var-get next-loan-id)
)
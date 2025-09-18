;; Escrow Vault Contract
;; Manages STX deposits, releases, and escrow operations for loans

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u3001))
(define-constant ERR-ESCROW-NOT-FOUND (err u3002))
(define-constant ERR-INSUFFICIENT-FUNDS (err u3003))
(define-constant ERR-INVALID-STATE (err u3004))
(define-constant ERR-INVALID-INPUT (err u3005))
(define-constant ERR-TRANSFER-FAILED (err u3006))
(define-constant ERR-ESCROW-EXISTS (err u3007))

(define-constant MIN-ESCROW-AMOUNT u1000000) ;; 1 STX minimum
(define-constant CONTRACT-OWNER tx-sender)

;; Role authorization
(define-map role-owner principal bool)
(define-map role-escrow-manager principal bool)
(define-map role-loan-officer principal bool)

;; Escrow states: created, funded, active, released, cancelled
(define-map escrows
  { escrow-id: uint }
  {
    loan-id: uint,
    lender: principal,
    borrower: principal,
    amount: uint,
    created-at: uint,
    funded-at: (optional uint),
    released-at: (optional uint),
    status: (string-ascii 20),
    release-conditions: (string-ascii 100)
  }
)

(define-map escrow-balances
  { escrow-id: uint }
  {
    deposited: uint,
    released: uint,
    remaining: uint
  }
)

(define-map escrow-audit
  { audit-id: uint }
  {
    escrow-id: uint,
    action: (string-ascii 30),
    actor: principal,
    amount: uint,
    timestamp: uint,
    metadata: (buff 32)
  }
)

;; State variables
(define-data-var next-escrow-id uint u1)
(define-data-var next-audit-id uint u1)
(define-data-var total-escrowed uint u0)

;; Initialize contract owner
(map-set role-owner CONTRACT-OWNER true)

;; Role management
(define-public (add-escrow-manager (manager principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set role-escrow-manager manager true))
  )
)

(define-public (add-loan-officer (officer principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (ok (map-set role-loan-officer officer true))
  )
)

;; Helper functions
(define-private (is-contract-owner)
  (default-to false (map-get? role-owner tx-sender))
)

(define-private (is-escrow-manager)
  (default-to false (map-get? role-escrow-manager tx-sender))
)

(define-private (is-loan-officer)
  (default-to false (map-get? role-loan-officer tx-sender))
)

(define-private (is-authorized-manager)
  (or (is-contract-owner) (is-escrow-manager) (is-loan-officer))
)

(define-private (write-audit (escrow-id uint) (action (string-ascii 30)) (amount uint) (metadata (buff 32)))
  (let ((audit-id (var-get next-audit-id)))
    (map-set escrow-audit
      { audit-id: audit-id }
      {
        escrow-id: escrow-id,
        action: action,
        actor: tx-sender,
        amount: amount,
        timestamp: stacks-block-height,
        metadata: metadata
      }
    )
    (var-set next-audit-id (+ audit-id u1))
    audit-id
  )
)

(define-private (validate-state-transition (current-status (string-ascii 20)) (new-status (string-ascii 20)))
  (if (is-eq current-status "created")
    (or (is-eq new-status "funded") (is-eq new-status "cancelled"))
    (if (is-eq current-status "funded")
      (or (is-eq new-status "active") (is-eq new-status "cancelled"))
      (if (is-eq current-status "active")
        (or (is-eq new-status "released") (is-eq new-status "cancelled"))
        false
      )
    )
  )
)

;; Create escrow
(define-public (create-escrow
    (loan-id uint)
    (borrower principal)
    (amount uint)
    (release-conditions (string-ascii 100))
  )
  (let ((escrow-id (var-get next-escrow-id)))
    (asserts! (is-authorized-manager) ERR-NOT-AUTHORIZED)
    (asserts! (>= amount MIN-ESCROW-AMOUNT) ERR-INVALID-INPUT)
    (asserts! (> (len release-conditions) u0) ERR-INVALID-INPUT)
    
    ;; Create escrow
    (map-set escrows
      { escrow-id: escrow-id }
      {
        loan-id: loan-id,
        lender: tx-sender,
        borrower: borrower,
        amount: amount,
        created-at: stacks-block-height,
        funded-at: none,
        released-at: none,
        status: "created",
        release-conditions: release-conditions
      }
    )
    
    ;; Initialize balance tracking
    (map-set escrow-balances
      { escrow-id: escrow-id }
      {
        deposited: u0,
        released: u0,
        remaining: u0
      }
    )
    
    ;; Write audit trail
    (write-audit escrow-id "created" amount 0x00)
    
    (var-set next-escrow-id (+ escrow-id u1))
    (ok escrow-id)
  )
)

;; Deposit funds to escrow
(define-public (deposit-to-escrow (escrow-id uint) (amount uint))
  (let (
    (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    (balance (unwrap! (map-get? escrow-balances { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
  )
    (asserts! (> amount u0) ERR-INVALID-INPUT)
    (asserts! (is-eq (get status escrow) "created") ERR-INVALID-STATE)
    (asserts! (or (is-eq (get lender escrow) tx-sender) (is-authorized-manager)) ERR-NOT-AUTHORIZED)
    
    ;; Transfer STX to contract
    (match (stx-transfer? amount tx-sender (as-contract tx-sender))
      success (begin
        ;; Update escrow status and balance
        (let ((new-deposited (+ (get deposited balance) amount)))
          (map-set escrow-balances
            { escrow-id: escrow-id }
            (merge balance {
              deposited: new-deposited,
              remaining: new-deposited
            })
          )
          
          ;; Update escrow status if fully funded
          (if (>= new-deposited (get amount escrow))
            (map-set escrows
              { escrow-id: escrow-id }
              (merge escrow {
                status: "funded",
                funded-at: (some stacks-block-height)
              })
            )
            true
          )
          
          ;; Update total escrowed
          (var-set total-escrowed (+ (var-get total-escrowed) amount))
          
          ;; Write audit trail
          (write-audit escrow-id "deposited" amount 0x01)
          (ok true)
        )
      )
      error ERR-TRANSFER-FAILED
    )
  )
)

;; Activate escrow (when loan becomes active)
(define-public (activate-escrow (escrow-id uint))
  (let ((escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND)))
    (asserts! (is-authorized-manager) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status escrow) "funded") ERR-INVALID-STATE)
    
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { status: "active" })
    )
    
    ;; Write audit trail
    (write-audit escrow-id "activated" u0 0x02)
    (ok true)
  )
)

;; Release funds from escrow
(define-public (release-escrow-funds (escrow-id uint) (recipient principal) (amount uint))
  (let (
    (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    (balance (unwrap! (map-get? escrow-balances { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
  )
    (asserts! (is-escrow-manager) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status escrow) "active") ERR-INVALID-STATE)
    (asserts! (> amount u0) ERR-INVALID-INPUT)
    (asserts! (<= amount (get remaining balance)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Transfer STX from contract
    (match (as-contract (stx-transfer? amount tx-sender recipient))
      success (begin
        ;; Update balance
        (let ((new-released (+ (get released balance) amount))
              (new-remaining (- (get remaining balance) amount)))
          (map-set escrow-balances
            { escrow-id: escrow-id }
            (merge balance {
              released: new-released,
              remaining: new-remaining
            })
          )
          
          ;; Mark as fully released if no funds remaining
          (if (is-eq new-remaining u0)
            (map-set escrows
              { escrow-id: escrow-id }
              (merge escrow {
                status: "released",
                released-at: (some stacks-block-height)
              })
            )
            true
          )
          
          ;; Update total escrowed
          (var-set total-escrowed (- (var-get total-escrowed) amount))
          
          ;; Write audit trail
          (write-audit escrow-id "released" amount 0x03)
          (ok true)
        )
      )
      error ERR-TRANSFER-FAILED
    )
  )
)

;; Cancel escrow and refund
(define-public (cancel-escrow (escrow-id uint))
  (let (
    (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    (balance (unwrap! (map-get? escrow-balances { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
  )
    (asserts! (is-authorized-manager) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get status escrow) "released")) ERR-INVALID-STATE)
    
    ;; Refund remaining balance to lender if any
    (if (> (get remaining balance) u0)
      (match (as-contract (stx-transfer? (get remaining balance) tx-sender (get lender escrow)))
        success (begin
          ;; Update total escrowed
          (var-set total-escrowed (- (var-get total-escrowed) (get remaining balance)))
          
          ;; Update balance
          (map-set escrow-balances
            { escrow-id: escrow-id }
            (merge balance {
              released: (+ (get released balance) (get remaining balance)),
              remaining: u0
            })
          )
          true
        )
        error false
      )
      true
    )
    
    ;; Mark as cancelled
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { status: "cancelled" })
    )
    
    ;; Write audit trail
    (write-audit escrow-id "cancelled" (get remaining balance) 0x04)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows { escrow-id: escrow-id })
)

(define-read-only (get-escrow-balance (escrow-id uint))
  (map-get? escrow-balances { escrow-id: escrow-id })
)

(define-read-only (get-escrow-audit (audit-id uint))
  (map-get? escrow-audit { audit-id: audit-id })
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-read-only (get-total-escrowed)
  (var-get total-escrowed)
)

(define-read-only (get-next-escrow-id)
  (var-get next-escrow-id)
)
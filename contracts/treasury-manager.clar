
;; title: treasury-manager
;; version: 1.0.0
;; summary: Corporate Treasury Management platform for mid-size companies
;; description: Multi-bank account integration, liquidity forecasting, and automated fund transfers

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ACCOUNT-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-FORECAST-NOT-FOUND (err u104))
(define-constant MIN-LIQUIDITY-THRESHOLD u1000000) ;; 1 STX minimum

;; data vars
(define-data-var treasury-admin principal tx-sender)
(define-data-var next-account-id uint u1)
(define-data-var next-forecast-id uint u1)
(define-data-var total-managed-funds uint u0)

;; data maps
(define-map bank-accounts
  { account-id: uint }
  {
    bank-name: (string-ascii 50),
    account-type: (string-ascii 20),
    balance: uint,
    owner: principal,
    active: bool,
    created-at: uint
  }
)

(define-map liquidity-forecasts
  { forecast-id: uint }
  {
    account-id: uint,
    projected-inflow: uint,
    projected-outflow: uint,
    forecast-period: uint,
    confidence-level: uint,
    created-by: principal,
    created-at: uint
  }
)

(define-map fund-transfers
  { transfer-id: uint }
  {
    from-account: uint,
    to-account: uint,
    amount: uint,
    status: (string-ascii 20),
    initiated-by: principal,
    executed-at: (optional uint)
  }
)

(define-map authorized-users principal bool)

;; public functions

;; Add new bank account
(define-public (add-bank-account (bank-name (string-ascii 50)) (account-type (string-ascii 20)) (initial-balance uint))
  (let (
    (account-id (var-get next-account-id))
    (caller tx-sender)
  )
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (asserts! (> initial-balance u0) ERR-INVALID-AMOUNT)
    
    (map-set bank-accounts
      { account-id: account-id }
      {
        bank-name: bank-name,
        account-type: account-type,
        balance: initial-balance,
        owner: caller,
        active: true,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-account-id (+ account-id u1))
    (var-set total-managed-funds (+ (var-get total-managed-funds) initial-balance))
    
    (ok account-id)
  )
)

;; Update account balance
(define-public (update-account-balance (account-id uint) (new-balance uint))
  (let (
    (account (unwrap! (map-get? bank-accounts { account-id: account-id }) ERR-ACCOUNT-NOT-FOUND))
    (caller tx-sender)
  )
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (asserts! (get active account) ERR-ACCOUNT-NOT-FOUND)
    
    (let (
      (old-balance (get balance account))
      (balance-diff (if (> new-balance old-balance)
                      (- new-balance old-balance)
                      (- old-balance new-balance)))
    )
      (map-set bank-accounts
        { account-id: account-id }
        (merge account { balance: new-balance })
      )
      
      (if (> new-balance old-balance)
        (var-set total-managed-funds (+ (var-get total-managed-funds) balance-diff))
        (var-set total-managed-funds (- (var-get total-managed-funds) balance-diff))
      )
      
      (ok new-balance)
    )
  )
)

;; Create liquidity forecast
(define-public (create-liquidity-forecast (account-id uint) (projected-inflow uint) (projected-outflow uint) (forecast-period uint) (confidence-level uint))
  (let (
    (forecast-id (var-get next-forecast-id))
    (caller tx-sender)
  )
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? bank-accounts { account-id: account-id })) ERR-ACCOUNT-NOT-FOUND)
    (asserts! (<= confidence-level u100) ERR-INVALID-AMOUNT)
    
    (map-set liquidity-forecasts
      { forecast-id: forecast-id }
      {
        account-id: account-id,
        projected-inflow: projected-inflow,
        projected-outflow: projected-outflow,
        forecast-period: forecast-period,
        confidence-level: confidence-level,
        created-by: caller,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-forecast-id (+ forecast-id u1))
    
    (ok forecast-id)
  )
)

;; Execute fund transfer between accounts
(define-public (execute-fund-transfer (from-account uint) (to-account uint) (amount uint))
  (let (
    (from-acc (unwrap! (map-get? bank-accounts { account-id: from-account }) ERR-ACCOUNT-NOT-FOUND))
    (to-acc (unwrap! (map-get? bank-accounts { account-id: to-account }) ERR-ACCOUNT-NOT-FOUND))
    (caller tx-sender)
  )
    (asserts! (is-authorized caller) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get balance from-acc) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (get active from-acc) ERR-ACCOUNT-NOT-FOUND)
    (asserts! (get active to-acc) ERR-ACCOUNT-NOT-FOUND)
    
    ;; Update source account balance
    (map-set bank-accounts
      { account-id: from-account }
      (merge from-acc { balance: (- (get balance from-acc) amount) })
    )
    
    ;; Update destination account balance
    (map-set bank-accounts
      { account-id: to-account }
      (merge to-acc { balance: (+ (get balance to-acc) amount) })
    )
    
    (ok { from: from-account, to: to-account, amount: amount, executed-at: stacks-block-height })
  )
)

;; Set treasury admin
(define-public (set-treasury-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get treasury-admin)) ERR-NOT-AUTHORIZED)
    (var-set treasury-admin new-admin)
    (ok true)
  )
)

;; Authorize user
(define-public (authorize-user (user principal))
  (begin
    (asserts! (is-eq tx-sender (var-get treasury-admin)) ERR-NOT-AUTHORIZED)
    (map-set authorized-users user true)
    (ok true)
  )
)

;; Deactivate account
(define-public (deactivate-account (account-id uint))
  (let (
    (account (unwrap! (map-get? bank-accounts { account-id: account-id }) ERR-ACCOUNT-NOT-FOUND))
  )
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set bank-accounts
      { account-id: account-id }
      (merge account { active: false })
    )
    
    (var-set total-managed-funds (- (var-get total-managed-funds) (get balance account)))
    
    (ok true)
  )
)

;; read only functions

;; Get account details
(define-read-only (get-account (account-id uint))
  (map-get? bank-accounts { account-id: account-id })
)

;; Get liquidity forecast
(define-read-only (get-forecast (forecast-id uint))
  (map-get? liquidity-forecasts { forecast-id: forecast-id })
)

;; Calculate net liquidity position for account
(define-read-only (calculate-net-liquidity (forecast-id uint))
  (match (map-get? liquidity-forecasts { forecast-id: forecast-id })
    forecast (ok (- (get projected-inflow forecast) (get projected-outflow forecast)))
    ERR-FORECAST-NOT-FOUND
  )
)

;; Get total managed funds
(define-read-only (get-total-managed-funds)
  (var-get total-managed-funds)
)

;; Check if account meets liquidity threshold
(define-read-only (meets-liquidity-threshold (account-id uint))
  (match (map-get? bank-accounts { account-id: account-id })
    account (ok (>= (get balance account) MIN-LIQUIDITY-THRESHOLD))
    ERR-ACCOUNT-NOT-FOUND
  )
)

;; Get treasury admin
(define-read-only (get-treasury-admin)
  (var-get treasury-admin)
)

;; Check if user is authorized
(define-read-only (is-user-authorized (user principal))
  (default-to false (map-get? authorized-users user))
)

;; Get account balance
(define-read-only (get-account-balance (account-id uint))
  (match (map-get? bank-accounts { account-id: account-id })
    account (ok (get balance account))
    ERR-ACCOUNT-NOT-FOUND
  )
)

;; private functions

;; Check if caller is authorized
(define-private (is-authorized (caller principal))
  (or 
    (is-eq caller (var-get treasury-admin))
    (default-to false (map-get? authorized-users caller))
  )
)

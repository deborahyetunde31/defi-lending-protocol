;; Loan Manager Contract for DeFi Lending Protocol
;; Manages loan creation, health monitoring, interest rates, and liquidations

;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-COLLATERAL (err u101))
(define-constant ERR-LOAN-NOT-FOUND (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-LIQUIDATION-THRESHOLD-NOT-MET (err u104))
(define-constant ERR-LOAN-ALREADY-EXISTS (err u105))
(define-constant ERR-INSUFFICIENT-BALANCE (err u106))

;; Configuration constants
(define-constant MIN-COLLATERAL-RATIO u150) ;; 150%
(define-constant LIQUIDATION-THRESHOLD u130) ;; 130%
(define-constant BASE-INTEREST-RATE u5) ;; 5%
(define-constant MAX-INTEREST-RATE u25) ;; 25%

;; Data Variables
(define-data-var loan-counter uint u0)
(define-data-var total-loans-value uint u0)
(define-data-var total-collateral-value uint u0)

;; Data Maps
(define-map loans
  { loan-id: uint }
  {
    borrower: principal,
    collateral-amount: uint,
    loan-amount: uint,
    interest-rate: uint,
    created-at: uint,
    last-payment: uint,
    is-active: bool
  }
)

(define-map user-loans
  { user: principal }
  { loan-ids: (list 50 uint) }
)

(define-map collateral-balances
  { user: principal }
  { balance: uint }
)

(define-map interest-accrued
  { loan-id: uint }
  { amount: uint }
)

;; Private Functions

;; Calculate current interest rate based on utilization
(define-private (calculate-interest-rate (utilization-rate uint))
  (let
    (
      (rate (+ BASE-INTEREST-RATE (/ (* utilization-rate u20) u100)))
    )
    (if (> rate MAX-INTEREST-RATE)
      MAX-INTEREST-RATE
      rate
    )
  )
)

;; Calculate health factor for a loan
(define-private (calculate-health-factor (collateral-amount uint) (loan-amount uint))
  (if (is-eq loan-amount u0)
    u999
    (/ (* collateral-amount u100) loan-amount)
  )
)

;; Calculate utilization rate
(define-private (calculate-utilization-rate)
  (let
    (
      (total-loans (var-get total-loans-value))
      (total-collateral (var-get total-collateral-value))
    )
    (if (is-eq total-collateral u0)
      u0
      (/ (* total-loans u100) total-collateral)
    )
  )
)

;; Update loan interest
(define-private (update-loan-interest (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan-data
    (let
      (
        (time-passed (- block-height (get last-payment loan-data)))
        (interest-amount (/ (* (get loan-amount loan-data) (get interest-rate loan-data) time-passed) (* u100 u144 u365)))
        (current-accrued (default-to u0 (get amount (map-get? interest-accrued { loan-id: loan-id }))))
      )
      (map-set interest-accrued
        { loan-id: loan-id }
        { amount: (+ current-accrued interest-amount) }
      )
      (ok interest-amount)
    )
    (err ERR-LOAN-NOT-FOUND)
  )
)

;; Public Functions

;; Create a new loan
(define-public (create-loan (collateral-amount uint) (loan-amount uint))
  (let
    (
      (loan-id (+ (var-get loan-counter) u1))
      (health-factor (calculate-health-factor collateral-amount loan-amount))
      (current-rate (calculate-interest-rate (calculate-utilization-rate)))
      (user-balance (default-to u0 (get balance (map-get? collateral-balances { user: tx-sender }))))
    )
    (asserts! (>= collateral-amount loan-amount) ERR-INSUFFICIENT-COLLATERAL)
    (asserts! (>= health-factor MIN-COLLATERAL-RATIO) ERR-INSUFFICIENT-COLLATERAL)
    (asserts! (> loan-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> collateral-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= user-balance collateral-amount) ERR-INSUFFICIENT-BALANCE)
    
    ;; Update collateral balance
    (map-set collateral-balances
      { user: tx-sender }
      { balance: (- user-balance collateral-amount) }
    )
    
    ;; Create loan record
    (map-set loans
      { loan-id: loan-id }
      {
        borrower: tx-sender,
        collateral-amount: collateral-amount,
        loan-amount: loan-amount,
        interest-rate: current-rate,
        created-at: block-height,
        last-payment: block-height,
        is-active: true
      }
    )
    
    ;; Update user loans list
    (let
      (
        (current-loans (default-to (list) (get loan-ids (map-get? user-loans { user: tx-sender }))))
      )
      (map-set user-loans
        { user: tx-sender }
        { loan-ids: (unwrap! (as-max-len? (append current-loans loan-id) u50) ERR-INVALID-AMOUNT) }
      )
    )
    
    ;; Update global counters
    (var-set loan-counter loan-id)
    (var-set total-loans-value (+ (var-get total-loans-value) loan-amount))
    (var-set total-collateral-value (+ (var-get total-collateral-value) collateral-amount))
    
    (ok loan-id)
  )
)

;; Repay loan
(define-public (repay-loan (loan-id uint) (payment-amount uint))
  (match (map-get? loans { loan-id: loan-id })
    loan-data
    (let
      (
        (borrower (get borrower loan-data))
        (loan-amount (get loan-amount loan-data))
        (collateral-amount (get collateral-amount loan-data))
        (accrued-interest (default-to u0 (get amount (map-get? interest-accrued { loan-id: loan-id }))))
        (total-owed (+ loan-amount accrued-interest))
      )
      (asserts! (is-eq tx-sender borrower) ERR-UNAUTHORIZED)
      (asserts! (get is-active loan-data) ERR-LOAN-NOT-FOUND)
      (asserts! (> payment-amount u0) ERR-INVALID-AMOUNT)
      
      ;; Update interest before payment
      (unwrap! (update-loan-interest loan-id) ERR-LOAN-NOT-FOUND)
      
      (if (>= payment-amount total-owed)
        ;; Full repayment
        (begin
          (map-set loans
            { loan-id: loan-id }
            (merge loan-data { is-active: false, last-payment: block-height })
          )
          ;; Return collateral
          (let
            (
              (current-balance (default-to u0 (get balance (map-get? collateral-balances { user: borrower }))))
            )
            (map-set collateral-balances
              { user: borrower }
              { balance: (+ current-balance collateral-amount) }
            )
          )
          ;; Update global values
          (var-set total-loans-value (- (var-get total-loans-value) loan-amount))
          (var-set total-collateral-value (- (var-get total-collateral-value) collateral-amount))
          (ok loan-id)
        )
        ;; Partial payment
        (begin
          (let
            (
              (remaining-loan (- total-owed payment-amount))
            )
            (map-set loans
              { loan-id: loan-id }
              (merge loan-data { loan-amount: remaining-loan, last-payment: block-height })
            )
            (map-set interest-accrued
              { loan-id: loan-id }
              { amount: u0 }
            )
            (ok loan-id)
          )
        )
      )
    )
    (err ERR-LOAN-NOT-FOUND)
  )
)

;; Liquidate unhealthy loan
(define-public (liquidate-loan (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan-data
    (let
      (
        (borrower (get borrower loan-data))
        (collateral-amount (get collateral-amount loan-data))
        (loan-amount (get loan-amount loan-data))
        (accrued-interest (default-to u0 (get amount (map-get? interest-accrued { loan-id: loan-id }))))
        (total-debt (+ loan-amount accrued-interest))
        (health-factor (calculate-health-factor collateral-amount total-debt))
      )
      (asserts! (get is-active loan-data) ERR-LOAN-NOT-FOUND)
      (asserts! (<= health-factor LIQUIDATION-THRESHOLD) ERR-LIQUIDATION-THRESHOLD-NOT-MET)
      
      ;; Mark loan as inactive
      (map-set loans
        { loan-id: loan-id }
        (merge loan-data { is-active: false })
      )
      
      ;; Transfer collateral to liquidator
      (let
        (
          (liquidator-balance (default-to u0 (get balance (map-get? collateral-balances { user: tx-sender }))))
        )
        (map-set collateral-balances
          { user: tx-sender }
          { balance: (+ liquidator-balance collateral-amount) }
        )
      )
      
      ;; Update global values
      (var-set total-loans-value (- (var-get total-loans-value) loan-amount))
      (var-set total-collateral-value (- (var-get total-collateral-value) collateral-amount))
      
      (ok loan-id)
    )
    (err ERR-LOAN-NOT-FOUND)
  )
)

;; Deposit collateral
(define-public (deposit-collateral (amount uint))
  (let
    (
      (current-balance (default-to u0 (get balance (map-get? collateral-balances { user: tx-sender }))))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    (map-set collateral-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok amount)
  )
)

;; Read-only Functions

;; Get loan details
(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

;; Get user's collateral balance
(define-read-only (get-collateral-balance (user principal))
  (default-to u0 (get balance (map-get? collateral-balances { user: user })))
)

;; Get user's loans
(define-read-only (get-user-loans (user principal))
  (default-to (list) (get loan-ids (map-get? user-loans { user: user })))
)

;; Get current interest rate
(define-read-only (get-current-interest-rate)
  (calculate-interest-rate (calculate-utilization-rate))
)

;; Get loan health factor
(define-read-only (get-loan-health-factor (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan-data
    (let
      (
        (accrued-interest (default-to u0 (get amount (map-get? interest-accrued { loan-id: loan-id }))))
        (total-debt (+ (get loan-amount loan-data) accrued-interest))
      )
      (ok (calculate-health-factor (get collateral-amount loan-data) total-debt))
    )
    (err ERR-LOAN-NOT-FOUND)
  )
)

;; Get protocol statistics
(define-read-only (get-protocol-stats)
  {
    total-loans: (var-get total-loans-value),
    total-collateral: (var-get total-collateral-value),
    utilization-rate: (calculate-utilization-rate),
    current-interest-rate: (get-current-interest-rate),
    total-loan-count: (var-get loan-counter)
  }
)

;; Get accrued interest for loan
(define-read-only (get-accrued-interest (loan-id uint))
  (default-to u0 (get amount (map-get? interest-accrued { loan-id: loan-id })))
)

;; Calculate total debt for loan
(define-read-only (get-total-debt (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan-data
    (let
      (
        (principal-amount (get loan-amount loan-data))
        (interest-amount (get-accrued-interest loan-id))
      )
      (ok (+ principal-amount interest-amount))
    )
    (err ERR-LOAN-NOT-FOUND)
  )
)

;; Check if loan is liquidatable
(define-read-only (is-liquidatable (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan-data
    (if (get is-active loan-data)
      (let
        (
          (health-factor-result (get-loan-health-factor loan-id))
        )
        (match health-factor-result
          health-factor
          (ok (<= health-factor LIQUIDATION-THRESHOLD))
          error
          (ok false)
        )
      )
      (ok false)
    )
    (err ERR-LOAN-NOT-FOUND)
  )
)

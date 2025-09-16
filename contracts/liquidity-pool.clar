;; Liquidity Pool Contract for DeFi Lending Protocol
;; Manages lending pools, dynamic interest rates, and governance token rewards

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-INSUFFICIENT-FUNDS (err u201))
(define-constant ERR-POOL-NOT-FOUND (err u202))
(define-constant ERR-INVALID-AMOUNT (err u203))
(define-constant ERR-WITHDRAWAL-EXCEEDS-BALANCE (err u204))
(define-constant ERR-POOL-ALREADY-EXISTS (err u205))
(define-constant ERR-INSUFFICIENT-LIQUIDITY (err u206))

;; Pool configuration constants
(define-constant MIN-RESERVE-RATIO u10) ;; 10% minimum reserve
(define-constant REWARD-RATE u2) ;; 2% governance token reward rate
(define-constant MAX-UTILIZATION u90) ;; 90% maximum utilization
(define-constant BLOCKS-PER-YEAR u52560) ;; Approximate blocks per year

;; Data Variables
(define-data-var pool-counter uint u0)
(define-data-var total-governance-tokens uint u1000000) ;; 1M governance tokens
(define-data-var distributed-tokens uint u0)

;; Data Maps
(define-map asset-pools
  { asset-id: uint }
  {
    total-deposits: uint,
    total-borrowed: uint,
    base-rate: uint,
    utilization-multiplier: uint,
    reserve-factor: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map user-deposits
  { user: principal, asset-id: uint }
  {
    amount: uint,
    last-update: uint,
    accumulated-rewards: uint
  }
)

(define-map user-borrows
  { user: principal, asset-id: uint }
  {
    amount: uint,
    interest-rate: uint,
    last-update: uint
  }
)

(define-map governance-balances
  { user: principal }
  { balance: uint }
)

(define-map pool-reserves
  { asset-id: uint }
  { amount: uint }
)

(define-map user-interest-earned
  { user: principal, asset-id: uint }
  { amount: uint }
)

;; Private Functions

;; Calculate current utilization rate for a pool
(define-private (calculate-utilization (asset-id uint))
  (match (map-get? asset-pools { asset-id: asset-id })
    pool-data
    (let
      (
        (total-deposits (get total-deposits pool-data))
        (total-borrowed (get total-borrowed pool-data))
      )
      (if (is-eq total-deposits u0)
        u0
        (/ (* total-borrowed u100) total-deposits)
      )
    )
    u0
  )
)

;; Calculate dynamic interest rate for borrowing
(define-private (calculate-borrow-rate (asset-id uint))
  (match (map-get? asset-pools { asset-id: asset-id })
    pool-data
    (let
      (
        (utilization (calculate-utilization asset-id))
        (base-rate (get base-rate pool-data))
        (multiplier (get utilization-multiplier pool-data))
      )
      (+ base-rate (/ (* utilization multiplier) u100))
    )
    u0
  )
)

;; Calculate supply interest rate (what lenders earn)
(define-private (calculate-supply-rate (asset-id uint))
  (let
    (
      (borrow-rate (calculate-borrow-rate asset-id))
      (utilization (calculate-utilization asset-id))
      (reserve-factor (default-to u10 (get reserve-factor (map-get? asset-pools { asset-id: asset-id }))))
    )
    (/ (* borrow-rate utilization (- u100 reserve-factor)) (* u100 u100))
  )
)

;; Update user interest earnings
(define-private (update-user-interest (user principal) (asset-id uint))
  (match (map-get? user-deposits { user: user, asset-id: asset-id })
    deposit-data
    (let
      (
        (blocks-passed (- block-height (get last-update deposit-data)))
        (deposit-amount (get amount deposit-data))
        (supply-rate (calculate-supply-rate asset-id))
        (calculated-interest (/ (* deposit-amount supply-rate blocks-passed) (* u100 BLOCKS-PER-YEAR)))
        (current-earned (default-to u0 (get amount (map-get? user-interest-earned { user: user, asset-id: asset-id }))))
      )
      (map-set user-interest-earned
        { user: user, asset-id: asset-id }
        { amount: (+ current-earned calculated-interest) }
      )
      (ok calculated-interest)
    )
    (ok u0)
  )
)

;; Calculate governance token rewards
(define-private (calculate-governance-rewards (user principal) (asset-id uint) (amount uint))
  (let
    (
      (reward-amount (/ (* amount REWARD-RATE) u100))
      (current-balance (default-to u0 (get balance (map-get? governance-balances { user: user }))))
      (remaining-tokens (- (var-get total-governance-tokens) (var-get distributed-tokens)))
    )
    (if (>= remaining-tokens reward-amount)
      (begin
        (map-set governance-balances
          { user: user }
          { balance: (+ current-balance reward-amount) }
        )
        (var-set distributed-tokens (+ (var-get distributed-tokens) reward-amount))
        reward-amount
      )
      u0
    )
  )
)

;; Public Functions

;; Create a new asset pool
(define-public (create-pool (asset-id uint) (base-rate uint) (utilization-multiplier uint))
  (let
    (
      (pool-id (+ (var-get pool-counter) u1))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? asset-pools { asset-id: asset-id })) ERR-POOL-ALREADY-EXISTS)
    (asserts! (> base-rate u0) ERR-INVALID-AMOUNT)
    (asserts! (> utilization-multiplier u0) ERR-INVALID-AMOUNT)
    
    (map-set asset-pools
      { asset-id: asset-id }
      {
        total-deposits: u0,
        total-borrowed: u0,
        base-rate: base-rate,
        utilization-multiplier: utilization-multiplier,
        reserve-factor: u10,
        is-active: true,
        created-at: block-height
      }
    )
    
    (var-set pool-counter pool-id)
    (ok asset-id)
  )
)

;; Supply assets to earn interest
(define-public (supply-assets (asset-id uint) (amount uint))
  (match (map-get? asset-pools { asset-id: asset-id })
    pool-data
    (let
      (
        (current-deposits (default-to { amount: u0, last-update: block-height, accumulated-rewards: u0 } 
                          (map-get? user-deposits { user: tx-sender, asset-id: asset-id })))
      )
      (asserts! (get is-active pool-data) ERR-POOL-NOT-FOUND)
      (asserts! (> amount u0) ERR-INVALID-AMOUNT)
      
      ;; Update interest before adding new deposit
      (unwrap! (update-user-interest tx-sender asset-id) ERR-POOL-NOT-FOUND)
      
      ;; Update user deposit
      (map-set user-deposits
        { user: tx-sender, asset-id: asset-id }
        {
          amount: (+ (get amount current-deposits) amount),
          last-update: block-height,
          accumulated-rewards: (get accumulated-rewards current-deposits)
        }
      )
      
      ;; Update pool totals
      (map-set asset-pools
        { asset-id: asset-id }
        (merge pool-data { total-deposits: (+ (get total-deposits pool-data) amount) })
      )
      
      ;; Award governance tokens
      (let
        (
          (rewards (calculate-governance-rewards tx-sender asset-id amount))
        )
        (ok amount)
      )
    )
    (err ERR-POOL-NOT-FOUND)
  )
)

;; Borrow assets from pool
(define-public (borrow-assets (asset-id uint) (amount uint))
  (match (map-get? asset-pools { asset-id: asset-id })
    pool-data
    (let
      (
        (available-liquidity (- (get total-deposits pool-data) (get total-borrowed pool-data)))
        (current-borrow (default-to { amount: u0, interest-rate: u0, last-update: block-height }
                        (map-get? user-borrows { user: tx-sender, asset-id: asset-id })))
        (new-utilization (/ (* (+ (get total-borrowed pool-data) amount) u100) (get total-deposits pool-data)))
        (borrow-rate (calculate-borrow-rate asset-id))
      )
      (asserts! (get is-active pool-data) ERR-POOL-NOT-FOUND)
      (asserts! (> amount u0) ERR-INVALID-AMOUNT)
      (asserts! (>= available-liquidity amount) ERR-INSUFFICIENT-LIQUIDITY)
      (asserts! (<= new-utilization MAX-UTILIZATION) ERR-INSUFFICIENT-LIQUIDITY)
      
      ;; Update user borrow position
      (map-set user-borrows
        { user: tx-sender, asset-id: asset-id }
        {
          amount: (+ (get amount current-borrow) amount),
          interest-rate: borrow-rate,
          last-update: block-height
        }
      )
      
      ;; Update pool totals
      (map-set asset-pools
        { asset-id: asset-id }
        (merge pool-data { total-borrowed: (+ (get total-borrowed pool-data) amount) })
      )
      
      ;; Award governance tokens for borrowing
      (let
        (
          (rewards (calculate-governance-rewards tx-sender asset-id (/ amount u2))) ;; Half rewards for borrowing
        )
        (ok amount)
      )
    )
    (err ERR-POOL-NOT-FOUND)
  )
)

;; Repay borrowed assets
(define-public (repay-assets (asset-id uint) (amount uint))
  (match (map-get? user-borrows { user: tx-sender, asset-id: asset-id })
    borrow-data
    (match (map-get? asset-pools { asset-id: asset-id })
      pool-data
      (let
        (
          (borrowed-amount (get amount borrow-data))
          (blocks-passed (- block-height (get last-update borrow-data)))
          (interest-rate (get interest-rate borrow-data))
          (interest-owed (/ (* borrowed-amount interest-rate blocks-passed) (* u100 BLOCKS-PER-YEAR)))
          (total-owed (+ borrowed-amount interest-owed))
          (repayment (if (>= amount total-owed) total-owed amount))
        )
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (>= amount repayment) ERR-INSUFFICIENT-FUNDS)
        
        (if (>= repayment total-owed)
          ;; Full repayment
          (begin
            (map-delete user-borrows { user: tx-sender, asset-id: asset-id })
            (map-set asset-pools
              { asset-id: asset-id }
              (merge pool-data { total-borrowed: (- (get total-borrowed pool-data) borrowed-amount) })
            )
            ;; Add interest to reserves
            (let
              (
                (current-reserves (default-to u0 (get amount (map-get? pool-reserves { asset-id: asset-id }))))
              )
              (map-set pool-reserves
                { asset-id: asset-id }
                { amount: (+ current-reserves interest-owed) }
              )
            )
            (ok amount)
          )
          ;; Partial repayment
          (begin
            (map-set user-borrows
              { user: tx-sender, asset-id: asset-id }
              (merge borrow-data { 
                amount: (- total-owed repayment), 
                last-update: block-height 
              })
            )
            (ok amount)
          )
        )
      )
      (err ERR-POOL-NOT-FOUND)
    )
    (err ERR-POOL-NOT-FOUND)
  )
)

;; Withdraw supplied assets plus interest
(define-public (withdraw-assets (asset-id uint) (amount uint))
  (match (map-get? user-deposits { user: tx-sender, asset-id: asset-id })
    deposit-data
    (match (map-get? asset-pools { asset-id: asset-id })
      pool-data
      (let
        (
          (user-deposit (get amount deposit-data))
          (earned-interest (default-to u0 (get amount (map-get? user-interest-earned { user: tx-sender, asset-id: asset-id }))))
          (total-available (+ user-deposit earned-interest))
          (pool-liquidity (- (get total-deposits pool-data) (get total-borrowed pool-data)))
        )
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (>= total-available amount) ERR-WITHDRAWAL-EXCEEDS-BALANCE)
        (asserts! (>= pool-liquidity amount) ERR-INSUFFICIENT-LIQUIDITY)
        
        ;; Update user deposit
        (if (>= amount total-available)
          ;; Full withdrawal
          (begin
            (map-delete user-deposits { user: tx-sender, asset-id: asset-id })
            (map-delete user-interest-earned { user: tx-sender, asset-id: asset-id })
          )
          ;; Partial withdrawal
          (begin
            (map-set user-deposits
              { user: tx-sender, asset-id: asset-id }
              (merge deposit-data { amount: (- total-available amount), last-update: block-height })
            )
            (map-set user-interest-earned
              { user: tx-sender, asset-id: asset-id }
              { amount: u0 }
            )
          )
        )
        
        ;; Update pool totals
        (map-set asset-pools
          { asset-id: asset-id }
          (merge pool-data { total-deposits: (- (get total-deposits pool-data) amount) })
        )
        
        (ok amount)
      )
      (err ERR-POOL-NOT-FOUND)
    )
    (err ERR-POOL-NOT-FOUND)
  )
)

;; Read-only Functions

;; Get pool information
(define-read-only (get-pool-info (asset-id uint))
  (match (map-get? asset-pools { asset-id: asset-id })
    pool-data
    (ok {
      pool-data: pool-data,
      utilization-rate: (calculate-utilization asset-id),
      supply-rate: (calculate-supply-rate asset-id),
      borrow-rate: (calculate-borrow-rate asset-id),
      available-liquidity: (- (get total-deposits pool-data) (get total-borrowed pool-data))
    })
    (err ERR-POOL-NOT-FOUND)
  )
)

;; Get user deposit information
(define-read-only (get-user-deposit (user principal) (asset-id uint))
  (match (map-get? user-deposits { user: user, asset-id: asset-id })
    deposit-data
    (let
      (
        (earned-interest (default-to u0 (get amount (map-get? user-interest-earned { user: user, asset-id: asset-id }))))
      )
      (ok {
        deposit-data: deposit-data,
        earned-interest: earned-interest,
        total-balance: (+ (get amount deposit-data) earned-interest)
      })
    )
    (err ERR-POOL-NOT-FOUND)
  )
)

;; Get user borrow information
(define-read-only (get-user-borrow (user principal) (asset-id uint))
  (map-get? user-borrows { user: user, asset-id: asset-id })
)

;; Get governance token balance
(define-read-only (get-governance-balance (user principal))
  (default-to u0 (get balance (map-get? governance-balances { user: user })))
)

;; Get pool reserves
(define-read-only (get-pool-reserves (asset-id uint))
  (default-to u0 (get amount (map-get? pool-reserves { asset-id: asset-id })))
)

;; Get protocol statistics
(define-read-only (get-protocol-statistics)
  {
    total-pools: (var-get pool-counter),
    total-governance-tokens: (var-get total-governance-tokens),
    distributed-tokens: (var-get distributed-tokens),
    remaining-tokens: (- (var-get total-governance-tokens) (var-get distributed-tokens))
  }
)

;; Calculate estimated annual percentage yield for suppliers
(define-read-only (get-supply-apy (asset-id uint))
  (let
    (
      (supply-rate (calculate-supply-rate asset-id))
    )
    ;; Simple APY calculation: rate * blocks per year / 100
    (/ (* supply-rate BLOCKS-PER-YEAR) u100)
  )
)

;; Calculate estimated annual percentage rate for borrowers
(define-read-only (get-borrow-apr (asset-id uint))
  (let
    (
      (borrow-rate (calculate-borrow-rate asset-id))
    )
    ;; Simple APR calculation: rate * blocks per year / 100
    (/ (* borrow-rate BLOCKS-PER-YEAR) u100)
  )
)

;; Get total value locked in protocol
(define-read-only (get-total-value-locked)
  (let
    (
      (all-pools (list u1 u2 u3 u4 u5)) ;; Support up to 5 asset pools
    )
    (fold + (map get-pool-total-deposits all-pools) u0)
  )
)

;; Helper function to get total deposits for a pool
(define-read-only (get-pool-total-deposits (asset-id uint))
  (match (map-get? asset-pools { asset-id: asset-id })
    pool-data
    (get total-deposits pool-data)
    u0
  )
)

;; Calculate health of all pools
(define-read-only (get-protocol-health)
  {
    total-deposits: (get-total-value-locked),
    average-utilization: u50, ;; Simplified calculation
    active-pools: (var-get pool-counter),
    governance-tokens-distributed: (var-get distributed-tokens)
  }
)

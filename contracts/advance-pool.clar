;; AdvanceDAO - Advance Pool Contract
;; Handles salary advance requests, approvals, and repayments
;; Manages the funding pool for employee salary advances

;; ========================================
;; CONSTANTS AND ERROR CODES
;; ========================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-FUNDS (err u101))
(define-constant ERR-EMPLOYEE-NOT-VERIFIED (err u102))
(define-constant ERR-ADVANCE-NOT-FOUND (err u103))
(define-constant ERR-ADVANCE-ALREADY-APPROVED (err u104))
(define-constant ERR-ADVANCE-ALREADY-REPAID (err u105))
(define-constant ERR-INVALID-AMOUNT (err u106))
(define-constant ERR-REPAYMENT-OVERDUE (err u107))
(define-constant ERR-INVALID-REPAYMENT-PERIOD (err u108))
(define-constant ERR-ADVANCE-LIMIT-EXCEEDED (err u109))
(define-constant ERR-POOL-WITHDRAWAL-RESTRICTED (err u110))

;; System parameters
(define-constant MAX-ADVANCE-PERCENTAGE u50) ;; 50% of salary
(define-constant MAX-ADVANCE-AMOUNT u10000000) ;; 10,000 microSTX
(define-constant MIN-REPAYMENT-BLOCKS u144) ;; ~1 day
(define-constant MAX-REPAYMENT-BLOCKS u2016) ;; ~2 weeks
(define-constant INTEREST-RATE u5) ;; 5% base interest
(define-constant VOTING-PERIOD u144) ;; 144 blocks for voting

;; ========================================
;; DATA VARIABLES
;; ========================================

;; Pool state
(define-data-var total-pool-balance uint u0)
(define-data-var total-advances-outstanding uint u0)
(define-data-var next-request-id uint u1)
(define-data-var dao-governance-contract (optional principal) none)

;; ========================================
;; DATA MAPS
;; ========================================

;; Pool contributors and their balances
(define-map pool-contributors principal uint)

;; Verified employees with salary information
(define-map verified-employees principal {
  monthly-salary: uint,
  employer: principal,
  is-active: bool,
  total-advances-taken: uint,
  current-outstanding: uint
})

;; Advance requests
(define-map advance-requests uint {
  employee: principal,
  amount: uint,
  interest-amount: uint,
  total-amount: uint,
  repayment-blocks: uint,
  request-block: uint,
  approval-block: (optional uint),
  repayment-due-block: (optional uint),
  is-approved: bool,
  is-repaid: bool,
  amount-repaid: uint,
  approver: (optional principal)
})

;; Employee's active advances
(define-map employee-advances principal (list 10 uint))

;; ========================================
;; PRIVATE FUNCTIONS
;; ========================================

;; Calculate interest on advance amount
(define-private (calculate-interest (amount uint))
  (/ (* amount INTEREST-RATE) u100)
)

;; Check if employee can take advance
(define-private (can-employee-take-advance (employee principal) (amount uint))
  (match (map-get? verified-employees employee)
    employee-data
    (let (
      (max-allowed-by-salary (/ (* (get monthly-salary employee-data) MAX-ADVANCE-PERCENTAGE) u100))
      (max-allowed-amount (if (< max-allowed-by-salary MAX-ADVANCE-AMOUNT) 
                            max-allowed-by-salary 
                            MAX-ADVANCE-AMOUNT))
      (current-outstanding (get current-outstanding employee-data))
    )
      (and
        (get is-active employee-data)
        (> amount u0)
        (<= amount max-allowed-amount)
        (<= (+ current-outstanding amount) max-allowed-amount)
      )
    )
    false
  )
)

;; Update employee outstanding balance
(define-private (update-employee-outstanding (employee principal) (amount uint) (is-repayment bool))
  (match (map-get? verified-employees employee)
    employee-data
    (let (
      (new-outstanding (if is-repayment
                         (if (>= (get current-outstanding employee-data) amount)
                           (- (get current-outstanding employee-data) amount)
                           u0)
                         (+ (get current-outstanding employee-data) amount)))
      (new-total (if is-repayment
                   (get total-advances-taken employee-data)
                   (+ (get total-advances-taken employee-data) amount)))
    )
      (map-set verified-employees employee
        (merge employee-data {
          current-outstanding: new-outstanding,
          total-advances-taken: new-total
        })
      )
      (ok true)
    )
    ERR-EMPLOYEE-NOT-VERIFIED
  )
)

;; Add advance to employee's list
(define-private (add-advance-to-employee (employee principal) (request-id uint))
  (let (
    (current-advances (default-to (list) (map-get? employee-advances employee)))
    (new-advances (unwrap! (as-max-len? (append current-advances request-id) u10) ERR-INVALID-AMOUNT))
  )
    (map-set employee-advances employee new-advances)
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS
;; ========================================

;; Initialize DAO governance contract (can only be set once)
(define-public (set-dao-governance (governance-contract principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (var-get dao-governance-contract)) ERR-NOT-AUTHORIZED)
    (var-set dao-governance-contract (some governance-contract))
    (ok true)
  )
)

;; Contribute funds to the advance pool
(define-public (contribute-to-pool (amount uint))
  (let (
    (current-contribution (default-to u0 (map-get? pool-contributors tx-sender)))
  )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set pool-contributors tx-sender (+ current-contribution amount))
    (var-set total-pool-balance (+ (var-get total-pool-balance) amount))
    (ok amount)
  )
)

;; Add verified employee (only employers or contract owner)
(define-public (add-employee (employee principal) (monthly-salary uint) (employer principal))
  (begin
    (asserts! (or (is-eq tx-sender employer) (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
    (asserts! (> monthly-salary u0) ERR-INVALID-AMOUNT)
    (map-set verified-employees employee {
      monthly-salary: monthly-salary,
      employer: employer,
      is-active: true,
      total-advances-taken: u0,
      current-outstanding: u0
    })
    (ok true)
  )
)

;; Deactivate employee (employer or contract owner only)
(define-public (deactivate-employee (employee principal))
  (match (map-get? verified-employees employee)
    employee-data
    (begin
      (asserts! (or (is-eq tx-sender (get employer employee-data)) 
                   (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
      (map-set verified-employees employee
        (merge employee-data { is-active: false })
      )
      (ok true)
    )
    ERR-EMPLOYEE-NOT-VERIFIED
  )
)

;; Request salary advance
(define-public (request-advance (amount uint) (repayment-blocks uint))
  (let (
    (request-id (var-get next-request-id))
    (interest-amount (calculate-interest amount))
    (total-amount (+ amount interest-amount))
    (current-block stacks-block-height)
  )
    (asserts! (can-employee-take-advance tx-sender amount) ERR-ADVANCE-LIMIT-EXCEEDED)
    (asserts! (>= repayment-blocks MIN-REPAYMENT-BLOCKS) ERR-INVALID-REPAYMENT-PERIOD)
    (asserts! (<= repayment-blocks MAX-REPAYMENT-BLOCKS) ERR-INVALID-REPAYMENT-PERIOD)
    
    ;; Create advance request
    (map-set advance-requests request-id {
      employee: tx-sender,
      amount: amount,
      interest-amount: interest-amount,
      total-amount: total-amount,
      repayment-blocks: repayment-blocks,
      request-block: current-block,
      approval-block: none,
      repayment-due-block: none,
      is-approved: false,
      is-repaid: false,
      amount-repaid: u0,
      approver: none
    })
    
    ;; Add to employee's advance list
    (try! (add-advance-to-employee tx-sender request-id))
    
    ;; Increment request counter
    (var-set next-request-id (+ request-id u1))
    
    (ok request-id)
  )
)

;; Approve advance (only DAO governance or contract owner)
(define-public (approve-advance (request-id uint))
  (match (map-get? advance-requests request-id)
    request-data
    (let (
      (current-block stacks-block-height)
      (repayment-due (+ current-block (get repayment-blocks request-data)))
      (amount (get amount request-data))
      (employee (get employee request-data))
    )
      (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                   (is-eq (some tx-sender) (var-get dao-governance-contract))) ERR-NOT-AUTHORIZED)
      (asserts! (not (get is-approved request-data)) ERR-ADVANCE-ALREADY-APPROVED)
      (asserts! (>= (var-get total-pool-balance) amount) ERR-INSUFFICIENT-FUNDS)
      
      ;; Update pool balances
      (var-set total-pool-balance (- (var-get total-pool-balance) amount))
      (var-set total-advances-outstanding (+ (var-get total-advances-outstanding) amount))
      
      ;; Update employee outstanding
      (try! (update-employee-outstanding employee amount false))
      
      ;; Transfer funds to employee
      (try! (as-contract (stx-transfer? amount tx-sender employee)))
      
      ;; Update request status
      (map-set advance-requests request-id
        (merge request-data {
          is-approved: true,
          approval-block: (some current-block),
          repayment-due-block: (some repayment-due),
          approver: (some tx-sender)
        })
      )
      
      (ok true)
    )
    ERR-ADVANCE-NOT-FOUND
  )
)

;; Repay advance
(define-public (repay-advance (request-id uint) (amount uint))
  (match (map-get? advance-requests request-id)
    request-data
    (let (
      (employee (get employee request-data))
      (total-amount (get total-amount request-data))
      (amount-repaid (get amount-repaid request-data))
      (remaining-amount (- total-amount amount-repaid))
      (actual-repayment (if (<= amount remaining-amount) amount remaining-amount))
      (new-amount-repaid (+ amount-repaid actual-repayment))
      (is-fully-repaid (>= new-amount-repaid total-amount))
    )
      (asserts! (is-eq tx-sender employee) ERR-NOT-AUTHORIZED)
      (asserts! (get is-approved request-data) ERR-NOT-AUTHORIZED)
      (asserts! (not (get is-repaid request-data)) ERR-ADVANCE-ALREADY-REPAID)
      (asserts! (> actual-repayment u0) ERR-INVALID-AMOUNT)
      
      ;; Transfer repayment to contract
      (try! (stx-transfer? actual-repayment tx-sender (as-contract tx-sender)))
      
      ;; Update pool balance
      (var-set total-pool-balance (+ (var-get total-pool-balance) actual-repayment))
      
      ;; Update outstanding if fully repaid
      (try! (if is-fully-repaid
        (begin
          (var-set total-advances-outstanding (- (var-get total-advances-outstanding) (get amount request-data)))
          (update-employee-outstanding employee (get amount request-data) true)
        )
        (ok true)
      ))
      
      ;; Update request
      (map-set advance-requests request-id
        (merge request-data {
          amount-repaid: new-amount-repaid,
          is-repaid: is-fully-repaid
        })
      )
      
      (ok actual-repayment)
    )
    ERR-ADVANCE-NOT-FOUND
  )
)

;; Withdraw from pool (with restrictions)
(define-public (withdraw-from-pool (amount uint))
  (let (
    (contributor-balance (default-to u0 (map-get? pool-contributors tx-sender)))
    (available-pool (- (var-get total-pool-balance) (var-get total-advances-outstanding)))
  )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= amount contributor-balance) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount available-pool) ERR-POOL-WITHDRAWAL-RESTRICTED)
    
    ;; Transfer funds back to contributor
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    ;; Update balances
    (map-set pool-contributors tx-sender (- contributor-balance amount))
    (var-set total-pool-balance (- (var-get total-pool-balance) amount))
    
    (ok amount)
  )
)

;; ========================================
;; READ-ONLY FUNCTIONS
;; ========================================

;; Get pool information
(define-read-only (get-pool-info)
  {
    total-balance: (var-get total-pool-balance),
    outstanding-advances: (var-get total-advances-outstanding),
    available-balance: (- (var-get total-pool-balance) (var-get total-advances-outstanding)),
    next-request-id: (var-get next-request-id)
  }
)

;; Get contributor balance
(define-read-only (get-contributor-balance (contributor principal))
  (default-to u0 (map-get? pool-contributors contributor))
)

;; Get employee information
(define-read-only (get-employee-info (employee principal))
  (map-get? verified-employees employee)
)

;; Get advance request details
(define-read-only (get-advance-request (request-id uint))
  (map-get? advance-requests request-id)
)

;; Get employee advances
(define-read-only (get-employee-advances (employee principal))
  (default-to (list) (map-get? employee-advances employee))
)

;; Check if employee is eligible for advance
(define-read-only (is-employee-eligible (employee principal) (amount uint))
  (can-employee-take-advance employee amount)
)

;; Calculate maximum advance for employee
(define-read-only (get-max-advance-amount (employee principal))
  (match (map-get? verified-employees employee)
    employee-data
    (let (
      (max-by-salary (/ (* (get monthly-salary employee-data) MAX-ADVANCE-PERCENTAGE) u100))
      (max-allowed (if (< max-by-salary MAX-ADVANCE-AMOUNT) max-by-salary MAX-ADVANCE-AMOUNT))
      (current-outstanding (get current-outstanding employee-data))
    )
      (if (> max-allowed current-outstanding)
        (- max-allowed current-outstanding)
        u0
      )
    )
    u0
  )
)

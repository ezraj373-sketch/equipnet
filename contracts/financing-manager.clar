;; EquipNet Financing Manager Contract
;; Handles equipment financing, leases, and payment management

;; =============================================================================
;; CONSTANTS
;; =============================================================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-AGREEMENT-NOT-FOUND (err u201))
(define-constant ERR-EQUIPMENT-NOT-AVAILABLE (err u202))
(define-constant ERR-INVALID-TERMS (err u203))
(define-constant ERR-PAYMENT-FAILED (err u204))
(define-constant ERR-ALREADY-DEFAULTED (err u205))
(define-constant ERR-NOT-DUE (err u206))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u207))
(define-constant ERR-AGREEMENT-COMPLETED (err u208))
(define-constant ERR-INVALID-INTEREST-RATE (err u209))
(define-constant ERR-INVALID-TERM (err u210))
(define-constant ERR-BORROWER-IS-LENDER (err u211))
(define-constant ERR-AGREEMENT-ACTIVE (err u212))

;; Agreement type constants
(define-constant AGREEMENT-TYPE-LOAN u1)
(define-constant AGREEMENT-TYPE-LEASE u2)
(define-constant AGREEMENT-TYPE-RENT u3)
(define-constant AGREEMENT-TYPE-LEASE-TO-OWN u4)

;; Agreement status constants  
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-DEFAULTED u3)
(define-constant STATUS-CANCELLED u4)

;; Interest rate and term limits
(define-constant MAX-INTEREST-RATE u5000) ;; 50% per year
(define-constant MIN-TERM-MONTHS u1)
(define-constant MAX-TERM-MONTHS u360) ;; 30 years
(define-constant INTEREST-SCALE u10000) ;; For percentage calculations
(define-constant BLOCKS-PER-MONTH u4320) ;; Approximately 30 days worth of blocks

;; Default grace period (in blocks)
(define-constant DEFAULT-GRACE_PERIOD u1440) ;; ~10 days

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; =============================================================================
;; DATA MAPS AND VARIABLES
;; =============================================================================

;; Agreement counter for unique IDs
(define-data-var agreement-id-counter uint u0)

;; Financing agreements
(define-map agreements
  { agreement-id: uint }
  {
    equipment-id: uint,
    borrower: principal,
    lender: principal,
    agreement-type: uint,
    principal-amount: uint,
    interest-rate: uint,
    term-months: uint,
    monthly-payment: uint,
    payments-made: uint,
    total-paid: uint,
    next-payment-due: uint,
    status: uint,
    created-at: uint,
    completed-at: (optional uint),
    collateral-value: uint,
    late-payment-fee: uint,
    grace-period-end: (optional uint)
  }
)

;; Payment history
(define-map payment-history
  { agreement-id: uint, payment-id: uint }
  {
    payment-amount: uint,
    payment-date: uint,
    principal-portion: uint,
    interest-portion: uint,
    late-fee-portion: uint,
    remaining-balance: uint,
    payment-method: (string-ascii 50)
  }
)

;; Payment counter for each agreement
(define-map agreement-payment-counters
  { agreement-id: uint }
  { payment-count: uint }
)

;; Lender profiles and lending limits
(define-map lender-profiles
  { lender: principal }
  {
    total-lent: uint,
    active-loans: uint,
    default-rate: uint,
    reputation-score: uint,
    max-loan-amount: uint,
    authorized: bool
  }
)

;; Borrower credit profiles
(define-map borrower-profiles
  { borrower: principal }
  {
    total-borrowed: uint,
    active-agreements: uint,
    payment-history-score: uint,
    default-count: uint,
    credit-limit: uint,
    last-payment-date: (optional uint)
  }
)

;; Platform fee structure
(define-map platform-fees
  { fee-type: (string-ascii 20) }
  { fee-rate: uint, fee-amount: uint }
)

;; Revenue tracking for equipment owners
(define-map equipment-revenue
  { equipment-id: uint }
  {
    total-revenue: uint,
    total-expenses: uint,
    net-profit: uint,
    utilization-rate: uint
  }
)

;; Financing administrators
(define-map financing-admins
  { principal: principal }
  { authorized: bool, granted-by: principal, granted-at: uint }
)

;; =============================================================================
;; PRIVATE FUNCTIONS
;; =============================================================================

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; Check if caller is financing admin
(define-private (is-financing-admin (caller principal))
  (default-to false 
    (get authorized (map-get? financing-admins { principal: caller }))
  )
)

;; Calculate monthly payment for loan/lease
(define-private (calculate-monthly-payment 
  (principal-amount uint) 
  (annual-interest-rate uint) 
  (term-months uint)
)
  (if (is-eq annual-interest-rate u0)
    ;; If no interest, just divide principal by term
    (/ principal-amount term-months)
    ;; Otherwise calculate payment with interest
    (let
      (
        (monthly-rate (/ annual-interest-rate (* u12 INTEREST-SCALE)))
        (rate-factor (+ u1 monthly-rate))
        ;; Simplified payment calculation (avoiding complex exponentiation)
        (payment-estimate (/ (* principal-amount monthly-rate) 
                           (- u1 (/ u1 rate-factor))))
      )
      ;; Add 10% buffer for simplified calculation
      (+ payment-estimate (/ payment-estimate u10))
    )
  )
)

;; Calculate next payment due date
(define-private (calculate-next-payment-due (current-date uint))
  (+ current-date BLOCKS-PER-MONTH)
)

;; Update borrower profile after payment
(define-private (update-borrower-profile (borrower principal) (on-time bool))
  (let
    (
      (profile (default-to 
        { 
          total-borrowed: u0, 
          active-agreements: u0, 
          payment-history-score: u800, 
          default-count: u0, 
          credit-limit: u100000, 
          last-payment-date: none 
        }
        (map-get? borrower-profiles { borrower: borrower })
      ))
      (new-score (if on-time
                   (if (> (+ (get payment-history-score profile) u10) u1000) u1000 (+ (get payment-history-score profile) u10))
                   (if (< (- (get payment-history-score profile) u50) u300) u300 (- (get payment-history-score profile) u50))))
    )
    (map-set borrower-profiles
      { borrower: borrower }
      (merge profile {
        payment-history-score: new-score,
        last-payment-date: (some stacks-block-height)
      })
    )
  )
)

;; Update lender profile after payment received
(define-private (update-lender-profile (lender principal) (amount-received uint))
  (let
    (
      (profile (default-to 
        { 
          total-lent: u0, 
          active-loans: u0, 
          default-rate: u0, 
          reputation-score: u800, 
          max-loan-amount: u1000000, 
          authorized: true 
        }
        (map-get? lender-profiles { lender: lender })
      ))
    )
    (map-set lender-profiles
      { lender: lender }
      (merge profile {
        total-lent: (+ (get total-lent profile) amount-received)
      })
    )
  )
)

;; Record payment in history
(define-private (record-payment 
  (agreement-id uint) 
  (payment-amount uint) 
  (principal-portion uint) 
  (interest-portion uint)
  (late-fee uint)
  (remaining-balance uint)
)
  (let
    (
      (payment-count (default-to u0 
        (get payment-count (map-get? agreement-payment-counters { agreement-id: agreement-id }))))
      (new-payment-id (+ payment-count u1))
    )
    (begin
      ;; Record payment
      (map-set payment-history
        { agreement-id: agreement-id, payment-id: new-payment-id }
        {
          payment-amount: payment-amount,
          payment-date: stacks-block-height,
          principal-portion: principal-portion,
          interest-portion: interest-portion,
          late-fee-portion: late-fee,
          remaining-balance: remaining-balance,
          payment-method: "blockchain"
        }
      )
      ;; Update payment counter
      (map-set agreement-payment-counters
        { agreement-id: agreement-id }
        { payment-count: new-payment-id }
      )
      true
    )
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get agreement by ID
(define-read-only (get-agreement (agreement-id uint))
  (map-get? agreements { agreement-id: agreement-id })
)

;; Get payment history
(define-read-only (get-payment-record (agreement-id uint) (payment-id uint))
  (map-get? payment-history { agreement-id: agreement-id, payment-id: payment-id })
)

;; Get borrower profile
(define-read-only (get-borrower-profile (borrower principal))
  (map-get? borrower-profiles { borrower: borrower })
)

;; Get lender profile
(define-read-only (get-lender-profile (lender principal))
  (map-get? lender-profiles { lender: lender })
)

;; Calculate remaining balance
(define-read-only (get-remaining-balance (agreement-id uint))
  (match (map-get? agreements { agreement-id: agreement-id })
    agreement
      (let
        (
          (total-payments (* (get payments-made agreement) (get monthly-payment agreement)))
        )
        (if (>= total-payments (get principal-amount agreement))
          u0
          (- (get principal-amount agreement) total-payments)
        )
      )
    u0
  )
)

;; Check if payment is overdue
(define-read-only (is-payment-overdue (agreement-id uint))
  (match (map-get? agreements { agreement-id: agreement-id })
    agreement
      (and 
        (is-eq (get status agreement) STATUS-ACTIVE)
        (> stacks-block-height (get next-payment-due agreement))
      )
    false
  )
)

;; Get current agreement count
(define-read-only (get-agreement-count)
  (var-get agreement-id-counter)
)

;; Get equipment revenue data
(define-read-only (get-equipment-revenue (equipment-id uint))
  (map-get? equipment-revenue { equipment-id: equipment-id })
)

;; Calculate late payment fee
(define-read-only (calculate-late-fee (agreement-id uint))
  (match (map-get? agreements { agreement-id: agreement-id })
    agreement
      (if (is-payment-overdue agreement-id)
        (/ (get monthly-payment agreement) u10) ;; 10% late fee
        u0
      )
    u0
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS
;; =============================================================================

;; Initialize contract
(define-public (initialize)
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set financing-admins 
      { principal: CONTRACT-OWNER }
      { authorized: true, granted-by: CONTRACT-OWNER, granted-at: stacks-block-height }
    )
    ;; Set default platform fees
    (map-set platform-fees
      { fee-type: "origination" }
      { fee-rate: u200, fee-amount: u0 }
    )
    (ok true)
  )
)

;; Add financing administrator
(define-public (add-financing-admin (new-admin principal))
  (begin
    (asserts! (or (is-contract-owner) (is-financing-admin tx-sender)) ERR-NOT-AUTHORIZED)
    (map-set financing-admins 
      { principal: new-admin }
      { authorized: true, granted-by: tx-sender, granted-at: stacks-block-height }
    )
    (ok true)
  )
)

;; Create financing agreement
(define-public (create-agreement
  (equipment-id uint)
  (borrower principal)
  (agreement-type uint)
  (principal-amount uint)
  (interest-rate uint)
  (term-months uint)
  (collateral-value uint)
)
  (let
    (
      (new-agreement-id (+ (var-get agreement-id-counter) u1))
      (monthly-payment (calculate-monthly-payment principal-amount interest-rate term-months))
    )
    (begin
      ;; Validate inputs
      (asserts! (not (is-eq tx-sender borrower)) ERR-BORROWER-IS-LENDER)
      (asserts! (<= interest-rate MAX-INTEREST-RATE) ERR-INVALID-INTEREST-RATE)
      (asserts! (and (>= term-months MIN-TERM-MONTHS) (<= term-months MAX-TERM-MONTHS)) ERR-INVALID-TERM)
      (asserts! (> principal-amount u0) ERR-INVALID-TERMS)
      
      ;; Create agreement
      (map-set agreements
        { agreement-id: new-agreement-id }
        {
          equipment-id: equipment-id,
          borrower: borrower,
          lender: tx-sender,
          agreement-type: agreement-type,
          principal-amount: principal-amount,
          interest-rate: interest-rate,
          term-months: term-months,
          monthly-payment: monthly-payment,
          payments-made: u0,
          total-paid: u0,
          next-payment-due: (calculate-next-payment-due stacks-block-height),
          status: STATUS-ACTIVE,
          created-at: stacks-block-height,
          completed-at: none,
          collateral-value: collateral-value,
          late-payment-fee: u0,
          grace-period-end: none
        }
      )
      
      ;; Update borrower profile
      (let
        (
          (borrower-profile (default-to 
            { total-borrowed: u0, active-agreements: u0, payment-history-score: u800, 
              default-count: u0, credit-limit: u100000, last-payment-date: none }
            (map-get? borrower-profiles { borrower: borrower })
          ))
        )
        (map-set borrower-profiles
          { borrower: borrower }
          (merge borrower-profile {
            total-borrowed: (+ (get total-borrowed borrower-profile) principal-amount),
            active-agreements: (+ (get active-agreements borrower-profile) u1)
          })
        )
      )
      
      ;; Update lender profile
      (let
        (
          (lender-profile (default-to 
            { total-lent: u0, active-loans: u0, default-rate: u0, 
              reputation-score: u800, max-loan-amount: u1000000, authorized: true }
            (map-get? lender-profiles { lender: tx-sender })
          ))
        )
        (map-set lender-profiles
          { lender: tx-sender }
          (merge lender-profile {
            active-loans: (+ (get active-loans lender-profile) u1)
          })
        )
      )
      
      ;; Update counter
      (var-set agreement-id-counter new-agreement-id)
      
      (ok new-agreement-id)
    )
  )
)

;; Make payment on agreement
(define-public (make-payment (agreement-id uint) (payment-amount uint))
  (let
    (
      (agreement (unwrap! (map-get? agreements { agreement-id: agreement-id }) ERR-AGREEMENT-NOT-FOUND))
      (late-fee (calculate-late-fee agreement-id))
      (required-payment (+ (get monthly-payment agreement) late-fee))
      (is-on-time (<= stacks-block-height (get next-payment-due agreement)))
    )
    (begin
      ;; Check authorization
      (asserts! (is-eq tx-sender (get borrower agreement)) ERR-NOT-AUTHORIZED)
      (asserts! (is-eq (get status agreement) STATUS-ACTIVE) ERR-AGREEMENT-COMPLETED)
      (asserts! (>= payment-amount (get monthly-payment agreement)) ERR-INSUFFICIENT-PAYMENT)
      
      ;; Calculate payment breakdown (simplified)
      (let
        (
          (interest-portion (/ (* (get principal-amount agreement) (get interest-rate agreement)) 
                             (* u12 INTEREST-SCALE)))
          (principal-portion (- payment-amount interest-portion late-fee))
          (new-payments-made (+ (get payments-made agreement) u1))
          (new-total-paid (+ (get total-paid agreement) payment-amount))
          (remaining-balance (get-remaining-balance agreement-id))
          (is-final-payment (>= new-payments-made (get term-months agreement)))
        )
        
        ;; Record payment
        (record-payment agreement-id payment-amount principal-portion interest-portion late-fee remaining-balance)
        
        ;; Update agreement
        (map-set agreements
          { agreement-id: agreement-id }
          (merge agreement {
            payments-made: new-payments-made,
            total-paid: new-total-paid,
            next-payment-due: (if is-final-payment 
                                stacks-block-height 
                                (calculate-next-payment-due stacks-block-height)),
            status: (if is-final-payment STATUS-COMPLETED STATUS-ACTIVE),
            completed-at: (if is-final-payment (some stacks-block-height) none)
          })
        )
        
        ;; Update profiles
        (update-borrower-profile (get borrower agreement) is-on-time)
        (update-lender-profile (get lender agreement) payment-amount)
        
        ;; Update equipment revenue
        (let
          (
            (revenue-data (default-to 
              { total-revenue: u0, total-expenses: u0, net-profit: u0, utilization-rate: u0 }
              (map-get? equipment-revenue { equipment-id: (get equipment-id agreement) })
            ))
          )
          (map-set equipment-revenue
            { equipment-id: (get equipment-id agreement) }
            (merge revenue-data {
              total-revenue: (+ (get total-revenue revenue-data) payment-amount)
            })
          )
        )
        
        (ok true)
      )
    )
  )
)

;; Mark agreement as defaulted
(define-public (mark-default (agreement-id uint))
  (let
    (
      (agreement (unwrap! (map-get? agreements { agreement-id: agreement-id }) ERR-AGREEMENT-NOT-FOUND))
    )
    (begin
      ;; Check authorization (lender or admin)
      (asserts! 
        (or 
          (is-eq tx-sender (get lender agreement))
          (is-financing-admin tx-sender)
        ) 
        ERR-NOT-AUTHORIZED
      )
      
      (asserts! (is-eq (get status agreement) STATUS-ACTIVE) ERR-ALREADY-DEFAULTED)
      (asserts! (is-payment-overdue agreement-id) ERR-NOT-DUE)
      
      ;; Mark as defaulted
      (map-set agreements
        { agreement-id: agreement-id }
        (merge agreement {
          status: STATUS-DEFAULTED,
          completed-at: (some stacks-block-height)
        })
      )
      
      ;; Update borrower profile
      (let
        (
          (borrower-profile (unwrap! (map-get? borrower-profiles { borrower: (get borrower agreement) }) ERR-NOT-AUTHORIZED))
        )
        (map-set borrower-profiles
          { borrower: (get borrower agreement) }
          (merge borrower-profile {
            default-count: (+ (get default-count borrower-profile) u1),
            active-agreements: (- (get active-agreements borrower-profile) u1),
            payment-history-score: (if (< (- (get payment-history-score borrower-profile) u200) u100) u100 (- (get payment-history-score borrower-profile) u200))
          })
        )
      )
      
      (ok true)
    )
  )
)


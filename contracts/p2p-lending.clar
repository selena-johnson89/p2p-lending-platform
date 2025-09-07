;; P2P Lending Platform Smart Contract
;; A decentralized peer-to-peer lending system with borrower verification,
;; risk assessment, automated matching, and repayment tracking.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-loan-active (err u104))
(define-constant err-loan-not-active (err u105))
(define-constant err-insufficient-funds (err u106))
(define-constant err-already-verified (err u107))
(define-constant err-not-verified (err u108))
(define-constant err-loan-defaulted (err u109))

;; Loan status constants
(define-constant status-requested u1)
(define-constant status-funded u2)
(define-constant status-active u3)
(define-constant status-repaid u4)
(define-constant status-defaulted u5)

;; Risk levels
(define-constant risk-low u1)
(define-constant risk-medium u2)
(define-constant risk-high u3)

;; Data Variables
(define-data-var loan-id-nonce uint u0)
(define-data-var total-loans uint u0)
(define-data-var total-volume uint u0)

;; Data Maps

;; Borrower verification and profile
(define-map borrower-profiles
  { borrower: principal }
  {
    verified: bool,
    credit-score: uint,
    total-borrowed: uint,
    total-repaid: uint,
    default-count: uint,
    verification-timestamp: uint
  }
)

;; Loan requests and details
(define-map loans
  { loan-id: uint }
  {
    borrower: principal,
    lender: (optional principal),
    amount: uint,
    interest-rate: uint,
    duration: uint,
    purpose: (string-ascii 100),
    risk-level: uint,
    status: uint,
    created-at: uint,
    funded-at: (optional uint),
    due-date: (optional uint),
    repaid-amount: uint
  }
)

;; Lender profiles and preferences
(define-map lender-profiles
  { lender: principal }
  {
    total-lent: uint,
    active-loans: uint,
    preferred-risk-level: uint,
    min-amount: uint,
    max-amount: uint
  }
)

;; Track loan repayments
(define-map repayments
  { loan-id: uint, payment-id: uint }
  {
    amount: uint,
    timestamp: uint,
    from: principal
  }
)

;; Public Functions

;; Borrower verification function
(define-public (verify-borrower (credit-score uint))
  (let (
    (caller tx-sender)
    (current-profile (default-to 
      { verified: false, credit-score: u0, total-borrowed: u0, total-repaid: u0, default-count: u0, verification-timestamp: u0 }
      (map-get? borrower-profiles { borrower: caller })
    ))
  )
    (asserts! (not (get verified current-profile)) err-already-verified)
    (asserts! (and (>= credit-score u300) (<= credit-score u850)) err-invalid-amount)
    (map-set borrower-profiles
      { borrower: caller }
      (merge current-profile {
        verified: true,
        credit-score: credit-score,
        verification-timestamp: stacks-block-height
      })
    )
    (ok true)
  )
)

;; Create loan request
(define-public (create-loan-request (amount uint) (interest-rate uint) (duration uint) (purpose (string-ascii 100)))
  (let (
    (caller tx-sender)
    (new-loan-id (+ (var-get loan-id-nonce) u1))
    (borrower-profile (map-get? borrower-profiles { borrower: caller }))
    (risk-level (calculate-risk-level caller amount))
  )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (and (> interest-rate u0) (<= interest-rate u50)) err-invalid-amount)
    (asserts! (and (> duration u0) (<= duration u365)) err-invalid-amount)
    (asserts! (is-some borrower-profile) err-not-verified)
    (asserts! (get verified (unwrap! borrower-profile err-not-verified)) err-not-verified)
    
    (map-set loans
      { loan-id: new-loan-id }
      {
        borrower: caller,
        lender: none,
        amount: amount,
        interest-rate: interest-rate,
        duration: duration,
        purpose: purpose,
        risk-level: risk-level,
        status: status-requested,
        created-at: stacks-block-height,
        funded-at: none,
        due-date: none,
        repaid-amount: u0
      }
    )
    
    (var-set loan-id-nonce new-loan-id)
    (var-set total-loans (+ (var-get total-loans) u1))
    (ok new-loan-id)
  )
)

;; Fund a loan request
(define-public (fund-loan (loan-id uint))
  (let (
    (caller tx-sender)
    (loan-info (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
    (loan-amount (get amount loan-info))
    (due-date (+ stacks-block-height (get duration loan-info)))
  )
    (asserts! (is-eq (get status loan-info) status-requested) err-loan-active)
    (asserts! (not (is-eq caller (get borrower loan-info))) err-unauthorized)
    
    ;; Transfer STX from lender to borrower
    (try! (stx-transfer? loan-amount caller (get borrower loan-info)))
    
    ;; Update loan status
    (map-set loans
      { loan-id: loan-id }
      (merge loan-info {
        lender: (some caller),
        status: status-active,
        funded-at: (some stacks-block-height),
        due-date: (some due-date)
      })
    )
    
    ;; Update lender profile
    (update-lender-profile caller loan-amount true)
    
    ;; Update borrower profile
    (update-borrower-borrowed (get borrower loan-info) loan-amount)
    
    (var-set total-volume (+ (var-get total-volume) loan-amount))
    (ok true)
  )
)

;; Make loan repayment
(define-public (repay-loan (loan-id uint) (amount uint))
  (let (
    (caller tx-sender)
    (loan-info (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
    (lender (unwrap! (get lender loan-info) err-not-found))
    (total-due (calculate-total-due loan-info))
    (current-repaid (get repaid-amount loan-info))
    (new-repaid-amount (+ current-repaid amount))
  )
    (asserts! (is-eq caller (get borrower loan-info)) err-unauthorized)
    (asserts! (is-eq (get status loan-info) status-active) err-loan-not-active)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= new-repaid-amount total-due) err-invalid-amount)
    
    ;; Transfer payment to lender
    (try! (stx-transfer? amount caller lender))
    
    ;; Update loan repayment amount
    (map-set loans
      { loan-id: loan-id }
      (merge loan-info {
        repaid-amount: new-repaid-amount,
        status: (if (>= new-repaid-amount total-due) status-repaid status-active)
      })
    )
    
    ;; Record repayment
    (record-repayment loan-id amount)
    
    ;; Update borrower profile if loan fully repaid
    (if (>= new-repaid-amount total-due)
      (begin
        (update-borrower-repaid caller (get amount loan-info))
        (update-lender-profile lender (get amount loan-info) false)
      )
      true
    )
    
    (ok new-repaid-amount)
  )
)

;; Register as lender with preferences
(define-public (register-lender (preferred-risk-level uint) (min-amount uint) (max-amount uint))
  (let (
    (caller tx-sender)
  )
    (asserts! (<= preferred-risk-level risk-high) err-invalid-amount)
    (asserts! (and (> min-amount u0) (> max-amount min-amount)) err-invalid-amount)
    
    (map-set lender-profiles
      { lender: caller }
      {
        total-lent: u0,
        active-loans: u0,
        preferred-risk-level: preferred-risk-level,
        min-amount: min-amount,
        max-amount: max-amount
      }
    )
    (ok true)
  )
)

;; Mark loan as defaulted (only contract owner)
(define-public (mark-loan-defaulted (loan-id uint))
  (let (
    (loan-info (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status loan-info) status-active) err-loan-not-active)
    
    ;; Check if loan is past due
    (asserts! (> stacks-block-height (unwrap! (get due-date loan-info) err-not-found)) err-loan-active)
    
    ;; Update loan status
    (map-set loans
      { loan-id: loan-id }
      (merge loan-info { status: status-defaulted })
    )
    
    ;; Update borrower default count
    (update-borrower-default (get borrower loan-info))
    
    ;; Update lender profile
    (match (get lender loan-info)
      lender-addr (update-lender-profile lender-addr (get amount loan-info) false)
      true
    )
    
    (ok true)
  )
)

;; Read-only Functions

;; Get loan information
(define-read-only (get-loan-info (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

;; Get borrower profile
(define-read-only (get-borrower-profile (borrower principal))
  (map-get? borrower-profiles { borrower: borrower })
)

;; Get lender profile
(define-read-only (get-lender-profile (lender principal))
  (map-get? lender-profiles { lender: lender })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-loans: (var-get total-loans),
    total-volume: (var-get total-volume),
    current-loan-id: (var-get loan-id-nonce)
  }
)

;; Calculate total amount due (principal + interest)
(define-read-only (calculate-total-due (loan-info { borrower: principal, lender: (optional principal), amount: uint, interest-rate: uint, duration: uint, purpose: (string-ascii 100), risk-level: uint, status: uint, created-at: uint, funded-at: (optional uint), due-date: (optional uint), repaid-amount: uint }))
  (let (
    (principal (get amount loan-info))
    (interest-rate (get interest-rate loan-info))
    (interest-amount (/ (* principal interest-rate) u100))
  )
    (+ principal interest-amount)
  )
)

;; Check if loan matches lender preferences
(define-read-only (matches-lender-preferences (lender principal) (loan-id uint))
  (match (map-get? lender-profiles { lender: lender })
    lender-profile
      (match (map-get? loans { loan-id: loan-id })
        loan-info
          (let (
            (amount (get amount loan-info))
            (risk-level (get risk-level loan-info))
          )
            (and
              (>= amount (get min-amount lender-profile))
              (<= amount (get max-amount lender-profile))
              (<= risk-level (get preferred-risk-level lender-profile))
            )
          )
        false
      )
    false
  )
)

;; Private Functions

;; Calculate risk level based on borrower profile and amount
(define-private (calculate-risk-level (borrower principal) (amount uint))
  (match (map-get? borrower-profiles { borrower: borrower })
    profile
      (let (
        (credit-score (get credit-score profile))
        (default-count (get default-count profile))
        (total-borrowed (get total-borrowed profile))
      )
        (if (or (< credit-score u600) (> default-count u2) (> amount u100000))
          risk-high
          (if (or (< credit-score u700) (> default-count u0) (> amount u50000))
            risk-medium
            risk-low
          )
        )
      )
    risk-high
  )
)

;; Update lender profile
(define-private (update-lender-profile (lender principal) (amount uint) (is-new-loan bool))
  (match (map-get? lender-profiles { lender: lender })
    profile
      (map-set lender-profiles
        { lender: lender }
        {
          total-lent: (if is-new-loan (+ (get total-lent profile) amount) (get total-lent profile)),
          active-loans: (if is-new-loan (+ (get active-loans profile) u1) (- (get active-loans profile) u1)),
          preferred-risk-level: (get preferred-risk-level profile),
          min-amount: (get min-amount profile),
          max-amount: (get max-amount profile)
        }
      )
    false
  )
)

;; Update borrower borrowed amount
(define-private (update-borrower-borrowed (borrower principal) (amount uint))
  (match (map-get? borrower-profiles { borrower: borrower })
    profile
      (map-set borrower-profiles
        { borrower: borrower }
        (merge profile { total-borrowed: (+ (get total-borrowed profile) amount) })
      )
    false
  )
)

;; Update borrower repaid amount
(define-private (update-borrower-repaid (borrower principal) (amount uint))
  (match (map-get? borrower-profiles { borrower: borrower })
    profile
      (map-set borrower-profiles
        { borrower: borrower }
        (merge profile { total-repaid: (+ (get total-repaid profile) amount) })
      )
    false
  )
)

;; Update borrower default count
(define-private (update-borrower-default (borrower principal))
  (match (map-get? borrower-profiles { borrower: borrower })
    profile
      (map-set borrower-profiles
        { borrower: borrower }
        (merge profile { default-count: (+ (get default-count profile) u1) })
      )
    false
  )
)

;; Record a repayment
(define-private (record-repayment (loan-id uint) (amount uint))
  (let (
    (loan-info (default-to { borrower: tx-sender, lender: none, amount: u0, interest-rate: u0, duration: u0, purpose: "", risk-level: u0, status: u0, created-at: u0, funded-at: none, due-date: none, repaid-amount: u0 } (map-get? loans { loan-id: loan-id })))
    (payment-id (+ (get repaid-amount loan-info) u1))
  )
    (map-set repayments
      { loan-id: loan-id, payment-id: payment-id }
      {
        amount: amount,
        timestamp: stacks-block-height,
        from: tx-sender
      }
    )
    true
  )
)

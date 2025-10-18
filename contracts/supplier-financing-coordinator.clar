;; Supplier Financing Coordinator
;; Coordinate retail supplier financing and trade credit programs,
;; assess supplier creditworthiness, manage financing terms,
;; optimize payment cycles, and improve supplier relationships

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_SUPPLIER_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_FINANCING_NOT_FOUND (err u104))
(define-constant ERR_PAYMENT_ALREADY_PROCESSED (err u105))
(define-constant ERR_CREDIT_LIMIT_EXCEEDED (err u106))
(define-constant ERR_SUPPLIER_ALREADY_EXISTS (err u107))
(define-constant ERR_INVALID_STATUS (err u108))
(define-constant ERR_FINANCING_EXPIRED (err u109))

;; Minimum and maximum financing amounts
(define-constant MIN_FINANCING_AMOUNT u1000)
(define-constant MAX_FINANCING_AMOUNT u10000000)
(define-constant DEFAULT_CREDIT_LIMIT u500000)
(define-constant INTEREST_RATE_BASIS_POINTS u500) ;; 5%

;; Data Variables
(define-data-var next-supplier-id uint u1)
(define-data-var next-financing-id uint u1)
(define-data-var total-financing-volume uint u0)
(define-data-var platform-fee-rate uint u100) ;; 1% in basis points

;; Data Maps
(define-map suppliers 
  { supplier-id: uint }
  {
    address: principal,
    business-name: (string-ascii 100),
    credit-score: uint,
    credit-limit: uint,
    outstanding-balance: uint,
    registration-date: uint,
    status: (string-ascii 20),
    payment-history-score: uint,
    last-payment-date: uint
  }
)

(define-map supplier-addresses
  { address: principal }
  { supplier-id: uint }
)

(define-map financing-requests
  { financing-id: uint }
  {
    supplier-id: uint,
    amount: uint,
    interest-rate: uint,
    term-days: uint,
    status: (string-ascii 20),
    request-date: uint,
    approval-date: uint,
    due-date: uint,
    paid-amount: uint,
    collateral-type: (string-ascii 50)
  }
)

(define-map payment-records
  { payment-id: uint }
  {
    financing-id: uint,
    amount: uint,
    payment-date: uint,
    payment-type: (string-ascii 20),
    processed-by: principal
  }
)

(define-map credit-assessments
  { supplier-id: uint }
  {
    financial-strength: uint,
    payment-reliability: uint,
    business-longevity: uint,
    industry-risk: uint,
    overall-rating: uint,
    assessment-date: uint,
    assessor: principal
  }
)

;; Private Functions

(define-private (calculate-interest (principal-amount uint) (rate uint) (days uint))
  ;; Calculate interest based on daily compounding
  (let ((daily-rate (/ rate u36500))) ;; Convert basis points to daily rate
    (/ (* principal-amount rate days) u36500)
  )
)

(define-private (update-credit-score (supplier-id uint) (payment-amount uint) (on-time bool))
  (let ((supplier-data (unwrap-panic (map-get? suppliers { supplier-id: supplier-id }))))
    (let ((current-score (get payment-history-score supplier-data))
          (score-adjustment (if on-time u10 (- u0 u20))))
      (map-set suppliers
        { supplier-id: supplier-id }
        (merge supplier-data {
          payment-history-score: (+ current-score score-adjustment),
          last-payment-date: stacks-block-height
        })
      )
    )
  )
)

(define-private (assess-creditworthiness (supplier-id uint))
  (let ((supplier-data (unwrap-panic (map-get? suppliers { supplier-id: supplier-id }))))
    (let ((credit-score (get credit-score supplier-data))
          (payment-score (get payment-history-score supplier-data))
          (outstanding (get outstanding-balance supplier-data))
          (credit-limit (get credit-limit supplier-data)))
      ;; Simple creditworthiness algorithm
      (+ (+ credit-score payment-score) 
         (if (< outstanding (/ credit-limit u2)) u50 u0))
    )
  )
)

;; Public Functions

(define-public (register-supplier (business-name (string-ascii 100)) (initial-credit-limit uint))
  (let ((supplier-id (var-get next-supplier-id))
        (sender tx-sender))
    (asserts! (is-none (map-get? supplier-addresses { address: sender })) ERR_SUPPLIER_ALREADY_EXISTS)
    (asserts! (> initial-credit-limit u0) ERR_INVALID_AMOUNT)
    
    (map-set suppliers
      { supplier-id: supplier-id }
      {
        address: sender,
        business-name: business-name,
        credit-score: u750, ;; Default credit score
        credit-limit: (if (> initial-credit-limit DEFAULT_CREDIT_LIMIT) DEFAULT_CREDIT_LIMIT initial-credit-limit),
        outstanding-balance: u0,
        registration-date: stacks-block-height,
        status: "active",
        payment-history-score: u100,
        last-payment-date: u0
      }
    )
    
    (map-set supplier-addresses
      { address: sender }
      { supplier-id: supplier-id }
    )
    
    (var-set next-supplier-id (+ supplier-id u1))
    (ok supplier-id)
  )
)

(define-public (apply-for-financing (amount uint) (term-days uint) (collateral-type (string-ascii 50)))
  (let ((sender tx-sender)
        (supplier-lookup (map-get? supplier-addresses { address: sender })))
    
    (asserts! (is-some supplier-lookup) ERR_SUPPLIER_NOT_FOUND)
    (asserts! (and (>= amount MIN_FINANCING_AMOUNT) (<= amount MAX_FINANCING_AMOUNT)) ERR_INVALID_AMOUNT)
    (asserts! (and (>= term-days u1) (<= term-days u365)) ERR_INVALID_AMOUNT)
    
    (let ((supplier-id (get supplier-id (unwrap-panic supplier-lookup)))
          (financing-id (var-get next-financing-id))
          (supplier-data (unwrap-panic (map-get? suppliers { supplier-id: supplier-id }))))
      
      ;; Check credit limit
      (let ((available-credit (- (get credit-limit supplier-data) (get outstanding-balance supplier-data))))
        (asserts! (>= available-credit amount) ERR_CREDIT_LIMIT_EXCEEDED)
        
        ;; Create financing request
        (map-set financing-requests
          { financing-id: financing-id }
          {
            supplier-id: supplier-id,
            amount: amount,
            interest-rate: INTEREST_RATE_BASIS_POINTS,
            term-days: term-days,
            status: "pending",
            request-date: stacks-block-height,
            approval-date: u0,
            due-date: u0,
            paid-amount: u0,
            collateral-type: collateral-type
          }
        )
        
        (var-set next-financing-id (+ financing-id u1))
        (ok financing-id)
      )
    )
  )
)

(define-public (approve-financing (financing-id uint))
  (let ((sender tx-sender)
        (financing-data (map-get? financing-requests { financing-id: financing-id })))
    
    (asserts! (is-eq sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some financing-data) ERR_FINANCING_NOT_FOUND)
    
    (let ((financing (unwrap-panic financing-data))
          (supplier-id (get supplier-id financing))
          (amount (get amount financing))
          (term-days (get term-days financing)))
      
      (asserts! (is-eq (get status financing) "pending") ERR_INVALID_STATUS)
      
      ;; Update financing request status
      (map-set financing-requests
        { financing-id: financing-id }
        (merge financing {
          status: "approved",
          approval-date: stacks-block-height,
          due-date: (+ stacks-block-height term-days)
        })
      )
      
      ;; Update supplier outstanding balance
      (let ((supplier-data (unwrap-panic (map-get? suppliers { supplier-id: supplier-id }))))
        (map-set suppliers
          { supplier-id: supplier-id }
          (merge supplier-data {
            outstanding-balance: (+ (get outstanding-balance supplier-data) amount)
          })
        )
      )
      
      ;; Update platform metrics
      (var-set total-financing-volume (+ (var-get total-financing-volume) amount))
      
      (ok true)
    )
  )
)

(define-public (process-payment (financing-id uint) (payment-amount uint))
  (let ((sender tx-sender)
        (financing-data (map-get? financing-requests { financing-id: financing-id })))
    
    (asserts! (is-some financing-data) ERR_FINANCING_NOT_FOUND)
    (asserts! (> payment-amount u0) ERR_INVALID_AMOUNT)
    
    (let ((financing (unwrap-panic financing-data))
          (supplier-id (get supplier-id financing))
          (supplier-data (unwrap-panic (map-get? suppliers { supplier-id: supplier-id }))))
      
      ;; Verify sender is the supplier
      (asserts! (is-eq sender (get address supplier-data)) ERR_NOT_AUTHORIZED)
      (asserts! (is-eq (get status financing) "approved") ERR_INVALID_STATUS)
      
      ;; Calculate total due (principal + interest)
      (let ((principal (get amount financing))
            (interest (calculate-interest principal (get interest-rate financing) (get term-days financing)))
            (total-due (+ principal interest))
            (current-paid (get paid-amount financing))
            (remaining-balance (- total-due current-paid)))
        
        (asserts! (<= payment-amount remaining-balance) ERR_INVALID_AMOUNT)
        
        ;; Update financing record
        (let ((new-paid-amount (+ current-paid payment-amount))
              (is-full-payment (>= new-paid-amount total-due)))
          
          (map-set financing-requests
            { financing-id: financing-id }
            (merge financing {
              paid-amount: new-paid-amount,
              status: (if is-full-payment "completed" "partial")
            })
          )
          
          ;; Update supplier balance
          (let ((balance-reduction (if is-full-payment principal (/ (* payment-amount principal) total-due))))
            (map-set suppliers
              { supplier-id: supplier-id }
              (merge supplier-data {
                outstanding-balance: (- (get outstanding-balance supplier-data) balance-reduction)
              })
            )
          )
          
          ;; Update credit score based on payment
          (let ((is-on-time (<= stacks-block-height (get due-date financing))))
            (update-credit-score supplier-id payment-amount is-on-time)
          )
          
          (ok { payment-processed: payment-amount, remaining-balance: (- remaining-balance payment-amount) })
        )
      )
    )
  )
)

(define-public (update-credit-limit (supplier-id uint) (new-credit-limit uint))
  (let ((sender tx-sender)
        (supplier-data (map-get? suppliers { supplier-id: supplier-id })))
    
    (asserts! (is-eq sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some supplier-data) ERR_SUPPLIER_NOT_FOUND)
    (asserts! (> new-credit-limit u0) ERR_INVALID_AMOUNT)
    
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge (unwrap-panic supplier-data) {
        credit-limit: new-credit-limit
      })
    )
    
    (ok true)
  )
)

(define-public (conduct-credit-assessment (supplier-id uint) (financial-strength uint) (payment-reliability uint) (business-longevity uint) (industry-risk uint))
  (let ((sender tx-sender)
        (supplier-data (map-get? suppliers { supplier-id: supplier-id })))
    
    (asserts! (is-eq sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some supplier-data) ERR_SUPPLIER_NOT_FOUND)
    
    ;; Validate assessment scores (0-100)
    (asserts! (and (<= financial-strength u100) (<= payment-reliability u100) 
                   (<= business-longevity u100) (<= industry-risk u100)) ERR_INVALID_AMOUNT)
    
    (let ((overall-rating (/ (+ financial-strength payment-reliability business-longevity (- u100 industry-risk)) u4)))
      
      (map-set credit-assessments
        { supplier-id: supplier-id }
        {
          financial-strength: financial-strength,
          payment-reliability: payment-reliability,
          business-longevity: business-longevity,
          industry-risk: industry-risk,
          overall-rating: overall-rating,
          assessment-date: stacks-block-height,
          assessor: sender
        }
      )
      
      ;; Update supplier credit score based on assessment
      (map-set suppliers
        { supplier-id: supplier-id }
        (merge (unwrap-panic supplier-data) {
          credit-score: (+ (* overall-rating u8) u200) ;; Scale to 200-1000 range
        })
      )
      
      (ok overall-rating)
    )
  )
)

;; Read-only functions

(define-read-only (get-supplier-info (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-supplier-by-address (address principal))
  (match (map-get? supplier-addresses { address: address })
    supplier-lookup (map-get? suppliers { supplier-id: (get supplier-id supplier-lookup) })
    none
  )
)

(define-read-only (get-financing-details (financing-id uint))
  (map-get? financing-requests { financing-id: financing-id })
)

(define-read-only (get-credit-assessment (supplier-id uint))
  (map-get? credit-assessments { supplier-id: supplier-id })
)

(define-read-only (get-platform-stats)
  {
    total-suppliers: (- (var-get next-supplier-id) u1),
    total-financing-requests: (- (var-get next-financing-id) u1),
    total-financing-volume: (var-get total-financing-volume),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

(define-read-only (calculate-financing-terms (amount uint) (term-days uint))
  (let ((interest (calculate-interest amount INTEREST_RATE_BASIS_POINTS term-days))
        (platform-fee (/ (* amount (var-get platform-fee-rate)) u10000)))
    {
      principal: amount,
      interest: interest,
      platform-fee: platform-fee,
      total-repayment: (+ amount interest),
      daily-rate: (/ INTEREST_RATE_BASIS_POINTS u365)
    }
  )
)


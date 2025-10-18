;; Inventory Funding Manager
;; Manage retail inventory financing and working capital solutions,
;; assess inventory values, coordinate funding arrangements,
;; track inventory performance, and optimize cash flow

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_RETAILER_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_INSUFFICIENT_COLLATERAL (err u103))
(define-constant ERR_INVENTORY_NOT_FOUND (err u104))
(define-constant ERR_FUNDING_NOT_FOUND (err u105))
(define-constant ERR_INVALID_STATUS (err u106))
(define-constant ERR_RETAILER_ALREADY_EXISTS (err u107))
(define-constant ERR_INVENTORY_ALREADY_EXISTS (err u108))
(define-constant ERR_VALUATION_EXPIRED (err u109))
(define-constant ERR_FUNDING_LIMIT_EXCEEDED (err u110))

;; Funding parameters
(define-constant MIN_FUNDING_AMOUNT u5000)
(define-constant MAX_FUNDING_AMOUNT u50000000)
(define-constant DEFAULT_LTV_RATIO u70) ;; 70% loan-to-value ratio
(define-constant INVENTORY_DEPRECIATION_RATE u5) ;; 5% monthly depreciation
(define-constant FUNDING_INTEREST_RATE u600) ;; 6% annually in basis points

;; Data Variables
(define-data-var next-retailer-id uint u1)
(define-data-var next-inventory-id uint u1)
(define-data-var next-funding-id uint u1)
(define-data-var total-inventory-value uint u0)
(define-data-var total-funding-outstanding uint u0)
(define-data-var platform-funding-fee uint u150) ;; 1.5% funding fee

;; Data Maps
(define-map retailers
  { retailer-id: uint }
  {
    address: principal,
    business-name: (string-ascii 100),
    credit-rating: uint,
    total-inventory-value: uint,
    outstanding-funding: uint,
    registration-date: uint,
    status: (string-ascii 20),
    funding-limit: uint,
    last-valuation-date: uint
  }
)

(define-map retailer-addresses
  { address: principal }
  { retailer-id: uint }
)

(define-map inventory-items
  { inventory-id: uint }
  {
    retailer-id: uint,
    item-category: (string-ascii 50),
    item-description: (string-ascii 200),
    quantity: uint,
    unit-value: uint,
    total-value: uint,
    acquisition-date: uint,
    last-valuation-date: uint,
    valuation-method: (string-ascii 30),
    condition-score: uint,
    location: (string-ascii 100),
    status: (string-ascii 20)
  }
)

(define-map funding-agreements
  { funding-id: uint }
  {
    retailer-id: uint,
    collateral-inventory-ids: (list 10 uint),
    funding-amount: uint,
    ltv-ratio: uint,
    interest-rate: uint,
    term-months: uint,
    disbursement-date: uint,
    maturity-date: uint,
    repaid-amount: uint,
    status: (string-ascii 20),
    collateral-value: uint
  }
)

(define-map inventory-valuations
  { valuation-id: uint }
  {
    inventory-id: uint,
    valuation-amount: uint,
    valuation-date: uint,
    valuator: principal,
    valuation-method: (string-ascii 30),
    market-conditions: (string-ascii 50),
    depreciation-factor: uint,
    confidence-score: uint
  }
)

(define-map funding-payments
  { payment-id: uint }
  {
    funding-id: uint,
    payment-amount: uint,
    payment-date: uint,
    payment-type: (string-ascii 20),
    remaining-balance: uint
  }
)

;; Private Functions

(define-private (calculate-depreciated-value (original-value uint) (months-elapsed uint))
  ;; Apply monthly depreciation to inventory value
  (let ((depreciation-factor (/ (* INVENTORY_DEPRECIATION_RATE months-elapsed) u100)))
    (if (>= depreciation-factor u100)
      (/ original-value u10) ;; Minimum 10% of original value
      (- original-value (/ (* original-value depreciation-factor) u100))
    )
  )
)

(define-private (calculate-funding-interest (principal uint) (rate uint) (months uint))
  ;; Calculate monthly compound interest
  (let ((monthly-rate (/ rate u1200))) ;; Convert annual basis points to monthly rate
    (/ (* principal rate months) u1200)
  )
)

(define-private (assess-inventory-risk (inventory-id uint))
  (let ((inventory-data (unwrap-panic (map-get? inventory-items { inventory-id: inventory-id }))))
    (let ((condition-score (get condition-score inventory-data))
          (age-months (/ (- stacks-block-height (get acquisition-date inventory-data)) u4320)) ;; Assuming 4320 blocks per month
          (category (get item-category inventory-data)))
      ;; Simple risk scoring based on condition, age, and category
      (+ condition-score
         (if (<= age-months u6) u20 u0) ;; Bonus for newer inventory
         (if (is-eq category "electronics") u10 u5)) ;; Category-specific scoring
    )
  )
)

(define-private (update-retailer-metrics (retailer-id uint))
  (let ((retailer-data (unwrap-panic (map-get? retailers { retailer-id: retailer-id }))))
    ;; This would typically aggregate all inventory values for the retailer
    ;; Simplified implementation updates last valuation date
    (map-set retailers
      { retailer-id: retailer-id }
      (merge retailer-data {
        last-valuation-date: stacks-block-height
      })
    )
  )
)

;; Public Functions

(define-public (register-retailer (business-name (string-ascii 100)) (initial-funding-limit uint))
  (let ((retailer-id (var-get next-retailer-id))
        (sender tx-sender))
    (asserts! (is-none (map-get? retailer-addresses { address: sender })) ERR_RETAILER_ALREADY_EXISTS)
    (asserts! (> initial-funding-limit u0) ERR_INVALID_AMOUNT)
    
    (map-set retailers
      { retailer-id: retailer-id }
      {
        address: sender,
        business-name: business-name,
        credit-rating: u750, ;; Default credit rating
        total-inventory-value: u0,
        outstanding-funding: u0,
        registration-date: stacks-block-height,
        status: "active",
        funding-limit: initial-funding-limit,
        last-valuation-date: u0
      }
    )
    
    (map-set retailer-addresses
      { address: sender }
      { retailer-id: retailer-id }
    )
    
    (var-set next-retailer-id (+ retailer-id u1))
    (ok retailer-id)
  )
)

(define-public (register-inventory (item-category (string-ascii 50)) (item-description (string-ascii 200)) (quantity uint) (unit-value uint) (location (string-ascii 100)))
  (let ((sender tx-sender)
        (retailer-lookup (map-get? retailer-addresses { address: sender })))
    
    (asserts! (is-some retailer-lookup) ERR_RETAILER_NOT_FOUND)
    (asserts! (and (> quantity u0) (> unit-value u0)) ERR_INVALID_AMOUNT)
    
    (let ((retailer-id (get retailer-id (unwrap-panic retailer-lookup)))
          (inventory-id (var-get next-inventory-id))
          (total-value (* quantity unit-value)))
      
      (map-set inventory-items
        { inventory-id: inventory-id }
        {
          retailer-id: retailer-id,
          item-category: item-category,
          item-description: item-description,
          quantity: quantity,
          unit-value: unit-value,
          total-value: total-value,
          acquisition-date: stacks-block-height,
          last-valuation-date: stacks-block-height,
          valuation-method: "initial-cost",
          condition-score: u85, ;; Default good condition
          location: location,
          status: "active"
        }
      )
      
      ;; Update total inventory value
      (var-set total-inventory-value (+ (var-get total-inventory-value) total-value))
      
      ;; Update retailer's inventory value
      (let ((retailer-data (unwrap-panic (map-get? retailers { retailer-id: retailer-id }))))
        (map-set retailers
          { retailer-id: retailer-id }
          (merge retailer-data {
            total-inventory-value: (+ (get total-inventory-value retailer-data) total-value)
          })
        )
      )
      
      (var-set next-inventory-id (+ inventory-id u1))
      (ok inventory-id)
    )
  )
)

(define-public (request-funding (collateral-inventory-ids (list 10 uint)) (funding-amount uint) (term-months uint))
  (let ((sender tx-sender)
        (retailer-lookup (map-get? retailer-addresses { address: sender })))
    
    (asserts! (is-some retailer-lookup) ERR_RETAILER_NOT_FOUND)
    (asserts! (and (>= funding-amount MIN_FUNDING_AMOUNT) (<= funding-amount MAX_FUNDING_AMOUNT)) ERR_INVALID_AMOUNT)
    (asserts! (and (>= term-months u1) (<= term-months u36)) ERR_INVALID_AMOUNT)
    
    (let ((retailer-id (get retailer-id (unwrap-panic retailer-lookup)))
          (funding-id (var-get next-funding-id))
          (retailer-data (unwrap-panic (map-get? retailers { retailer-id: retailer-id }))))
      
      ;; Check funding limit
      (let ((available-funding (- (get funding-limit retailer-data) (get outstanding-funding retailer-data))))
        (asserts! (>= available-funding funding-amount) ERR_FUNDING_LIMIT_EXCEEDED)
        
        ;; Calculate total collateral value (simplified - would need to iterate through inventory IDs)
        (let ((collateral-value (* (len collateral-inventory-ids) u100000))) ;; Placeholder calculation
          
          ;; Check LTV ratio
          (let ((max-funding (/ (* collateral-value DEFAULT_LTV_RATIO) u100)))
            (asserts! (<= funding-amount max-funding) ERR_INSUFFICIENT_COLLATERAL)
            
            (map-set funding-agreements
              { funding-id: funding-id }
              {
                retailer-id: retailer-id,
                collateral-inventory-ids: collateral-inventory-ids,
                funding-amount: funding-amount,
                ltv-ratio: DEFAULT_LTV_RATIO,
                interest-rate: FUNDING_INTEREST_RATE,
                term-months: term-months,
                disbursement-date: u0,
                maturity-date: u0,
                repaid-amount: u0,
                status: "pending",
                collateral-value: collateral-value
              }
            )
            
            (var-set next-funding-id (+ funding-id u1))
            (ok funding-id)
          )
        )
      )
    )
  )
)

(define-public (approve-funding (funding-id uint))
  (let ((sender tx-sender)
        (funding-data (map-get? funding-agreements { funding-id: funding-id })))
    
    (asserts! (is-eq sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some funding-data) ERR_FUNDING_NOT_FOUND)
    
    (let ((funding (unwrap-panic funding-data))
          (retailer-id (get retailer-id funding))
          (funding-amount (get funding-amount funding))
          (term-months (get term-months funding)))
      
      (asserts! (is-eq (get status funding) "pending") ERR_INVALID_STATUS)
      
      ;; Update funding agreement
      (map-set funding-agreements
        { funding-id: funding-id }
        (merge funding {
          status: "approved",
          disbursement-date: stacks-block-height,
          maturity-date: (+ stacks-block-height (* term-months u4320)) ;; Assuming 4320 blocks per month
        })
      )
      
      ;; Update retailer outstanding funding
      (let ((retailer-data (unwrap-panic (map-get? retailers { retailer-id: retailer-id }))))
        (map-set retailers
          { retailer-id: retailer-id }
          (merge retailer-data {
            outstanding-funding: (+ (get outstanding-funding retailer-data) funding-amount)
          })
        )
      )
      
      ;; Update platform metrics
      (var-set total-funding-outstanding (+ (var-get total-funding-outstanding) funding-amount))
      
      (ok true)
    )
  )
)

(define-public (make-payment (funding-id uint) (payment-amount uint))
  (let ((sender tx-sender)
        (funding-data (map-get? funding-agreements { funding-id: funding-id })))
    
    (asserts! (is-some funding-data) ERR_FUNDING_NOT_FOUND)
    (asserts! (> payment-amount u0) ERR_INVALID_AMOUNT)
    
    (let ((funding (unwrap-panic funding-data))
          (retailer-id (get retailer-id funding))
          (retailer-data (unwrap-panic (map-get? retailers { retailer-id: retailer-id }))))
      
      ;; Verify sender is the retailer
      (asserts! (is-eq sender (get address retailer-data)) ERR_NOT_AUTHORIZED)
      (asserts! (is-eq (get status funding) "approved") ERR_INVALID_STATUS)
      
      ;; Calculate total due amount
      (let ((principal (get funding-amount funding))
            (interest (calculate-funding-interest principal (get interest-rate funding) (get term-months funding)))
            (total-due (+ principal interest))
            (current-paid (get repaid-amount funding))
            (remaining-balance (- total-due current-paid)))
        
        (asserts! (<= payment-amount remaining-balance) ERR_INVALID_AMOUNT)
        
        ;; Update funding record
        (let ((new-paid-amount (+ current-paid payment-amount))
              (is-full-payment (>= new-paid-amount total-due)))
          
          (map-set funding-agreements
            { funding-id: funding-id }
            (merge funding {
              repaid-amount: new-paid-amount,
              status: (if is-full-payment "completed" "active")
            })
          )
          
          ;; Update retailer outstanding funding
          (let ((funding-reduction (if is-full-payment principal (/ (* payment-amount principal) total-due))))
            (map-set retailers
              { retailer-id: retailer-id }
              (merge retailer-data {
                outstanding-funding: (- (get outstanding-funding retailer-data) funding-reduction)
              })
            )
          )
          
          ;; Update platform metrics
          (if is-full-payment
            (var-set total-funding-outstanding (- (var-get total-funding-outstanding) principal))
            true
          )
          
          (ok { payment-processed: payment-amount, remaining-balance: (- remaining-balance payment-amount) })
        )
      )
    )
  )
)

(define-public (update-inventory-valuation (inventory-id uint) (new-valuation uint) (valuation-method (string-ascii 30)))
  (let ((sender tx-sender)
        (inventory-data (map-get? inventory-items { inventory-id: inventory-id })))
    
    (asserts! (is-eq sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some inventory-data) ERR_INVENTORY_NOT_FOUND)
    (asserts! (> new-valuation u0) ERR_INVALID_AMOUNT)
    
    (let ((inventory (unwrap-panic inventory-data))
          (old-value (get total-value inventory))
          (retailer-id (get retailer-id inventory)))
      
      ;; Update inventory valuation
      (map-set inventory-items
        { inventory-id: inventory-id }
        (merge inventory {
          total-value: new-valuation,
          last-valuation-date: stacks-block-height,
          valuation-method: valuation-method
        })
      )
      
      ;; Update total inventory value
      (var-set total-inventory-value (+ (- (var-get total-inventory-value) old-value) new-valuation))
      
      ;; Update retailer's total inventory value
      (let ((retailer-data (unwrap-panic (map-get? retailers { retailer-id: retailer-id }))))
        (map-set retailers
          { retailer-id: retailer-id }
          (merge retailer-data {
            total-inventory-value: (+ (- (get total-inventory-value retailer-data) old-value) new-valuation)
          })
        )
      )
      
      (update-retailer-metrics retailer-id)
      (ok new-valuation)
    )
  )
)

;; Read-only functions

(define-read-only (get-retailer-info (retailer-id uint))
  (map-get? retailers { retailer-id: retailer-id })
)

(define-read-only (get-retailer-by-address (address principal))
  (match (map-get? retailer-addresses { address: address })
    retailer-lookup (map-get? retailers { retailer-id: (get retailer-id retailer-lookup) })
    none
  )
)

(define-read-only (get-inventory-details (inventory-id uint))
  (map-get? inventory-items { inventory-id: inventory-id })
)

(define-read-only (get-funding-details (funding-id uint))
  (map-get? funding-agreements { funding-id: funding-id })
)

(define-read-only (get-platform-metrics)
  {
    total-retailers: (- (var-get next-retailer-id) u1),
    total-inventory-items: (- (var-get next-inventory-id) u1),
    total-funding-agreements: (- (var-get next-funding-id) u1),
    total-inventory-value: (var-get total-inventory-value),
    total-funding-outstanding: (var-get total-funding-outstanding),
    platform-funding-fee: (var-get platform-funding-fee)
  }
)

(define-read-only (calculate-funding-capacity (retailer-id uint))
  (let ((retailer-data (map-get? retailers { retailer-id: retailer-id })))
    (match retailer-data
      retailer {
        max-funding-based-on-inventory: (/ (* (get total-inventory-value retailer) DEFAULT_LTV_RATIO) u100),
        current-funding-limit: (get funding-limit retailer),
        outstanding-funding: (get outstanding-funding retailer),
        available-capacity: (- (get funding-limit retailer) (get outstanding-funding retailer))
      }
      { max-funding-based-on-inventory: u0, current-funding-limit: u0, outstanding-funding: u0, available-capacity: u0 }
    )
  )
)

(define-read-only (get-inventory-risk-assessment (inventory-id uint))
  (match (map-get? inventory-items { inventory-id: inventory-id })
    inventory {
      inventory-id: inventory-id,
      risk-score: (assess-inventory-risk inventory-id),
      current-value: (get total-value inventory),
      depreciated-value: (calculate-depreciated-value 
                          (get total-value inventory) 
                          (/ (- stacks-block-height (get acquisition-date inventory)) u4320)),
      condition-score: (get condition-score inventory)
    }
    { inventory-id: u0, risk-score: u0, current-value: u0, depreciated-value: u0, condition-score: u0 }
  )
)


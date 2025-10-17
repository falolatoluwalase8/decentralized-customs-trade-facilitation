;; Duty Calculation Processor
;; Calculate import duties and taxes accurately, determine applicable rates,
;; process payments, manage exemptions and rebates, and ensure regulatory compliance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u2001))
(define-constant ERR_INVALID_CALCULATION (err u2002))
(define-constant ERR_PAYMENT_FAILED (err u2003))
(define-constant ERR_TAX_NOT_FOUND (err u2006))
(define-constant ERR_EXEMPTION_NOT_VALID (err u2007))

;; Tax Types
(define-constant TAX_TYPE_IMPORT_DUTY u1)
(define-constant TAX_TYPE_VAT u2)
(define-constant TAX_TYPE_EXCISE u3)
(define-constant TAX_TYPE_CUSTOMS_FEE u4)
(define-constant TAX_TYPE_ANTI_DUMPING u5)

;; Payment Status
(define-constant PAYMENT_STATUS_PENDING u1)
(define-constant PAYMENT_STATUS_PAID u2)
(define-constant PAYMENT_STATUS_FAILED u3)
(define-constant PAYMENT_STATUS_REFUNDED u4)

;; Data Maps
(define-map TaxRates
  {commodity-code: (string-ascii 20), country-origin: (string-ascii 50)}
  {
    import-duty-rate: uint,
    vat-rate: uint,
    excise-rate: uint,
    anti-dumping-rate: uint,
    minimum-duty: uint,
    effective-date: uint,
    expiry-date: uint
  }
)

(define-map DutyCalculations
  {calculation-id: uint}
  {
    importer: principal,
    commodity-code: (string-ascii 20),
    country-origin: (string-ascii 50),
    declared-value: uint,
    quantity: uint,
    unit: (string-ascii 10),
    total-duty: uint,
    total-tax: uint,
    total-fees: uint,
    calculation-date: uint,
    status: uint,
    exemption-applied: (optional uint),
    payment-reference: (optional uint)
  }
)

(define-map TaxPayments
  {payment-id: uint}
  {
    calculation-id: uint,
    payer: principal,
    amount-due: uint,
    amount-paid: uint,
    payment-date: uint,
    payment-method: (string-ascii 50),
    status: uint
  }
)

(define-map TaxExemptions
  {exemption-id: uint}
  {
    beneficiary: principal,
    commodity-code: (string-ascii 20),
    exemption-type: uint,
    percentage: uint,
    valid-from: uint,
    valid-until: uint,
    authority: (string-ascii 100),
    conditions: (string-ascii 300)
  }
)

(define-map UserCalculations
  {user: principal}
  {calculation-ids: (list 200 uint)}
)

;; Data Variables
(define-data-var next-calculation-id uint u1)
(define-data-var next-payment-id uint u1)
(define-data-var next-exemption-id uint u1)
(define-data-var total-duty-collected uint u0)
(define-data-var processing-fee uint u50)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

;; Utility Functions
(define-private (is-valid-tax-type (tax-type uint))
  (and (>= tax-type u1) (<= tax-type u5))
)

(define-private (calculate-percentage (amount uint) (rate uint))
  (/ (* amount rate) u10000)
)

(define-private (apply-exemption-discount (amount uint) (exemption-percentage uint))
  (- amount (/ (* amount exemption-percentage) u100))
)

;; Tax Rate Management
(define-public (set-tax-rates (commodity-code (string-ascii 20)) (country-origin (string-ascii 50)))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    
    (map-set TaxRates
      {commodity-code: commodity-code, country-origin: country-origin}
      {
        import-duty-rate: u1000,
        vat-rate: u1500,
        excise-rate: u500,
        anti-dumping-rate: u200,
        minimum-duty: u50,
        effective-date: stacks-block-height,
        expiry-date: (+ stacks-block-height u52560)
      }
    )
    
    (print {
      action: "tax-rates-updated",
      commodity-code: commodity-code,
      country-origin: country-origin
    })
    
    (ok true)
  )
)

;; Duty Calculation Function
(define-public (calculate-duties
    (commodity-code (string-ascii 20))
    (country-origin (string-ascii 50))
    (declared-value uint)
    (quantity uint)
    (unit (string-ascii 10)))
  
  (let (
    (calculation-id (var-get next-calculation-id))
    (tax-rates (unwrap! (map-get? TaxRates {commodity-code: commodity-code, country-origin: country-origin}) ERR_TAX_NOT_FOUND))
  )
    (asserts! (> declared-value u0) ERR_INVALID_CALCULATION)
    (asserts! (> quantity u0) ERR_INVALID_CALCULATION)
    
    (asserts! (<= (get effective-date tax-rates) stacks-block-height) ERR_INVALID_CALCULATION)
    (asserts! (> (get expiry-date tax-rates) stacks-block-height) ERR_INVALID_CALCULATION)
    
    (let (
      (import-duty (if (> (calculate-percentage declared-value (get import-duty-rate tax-rates)) (get minimum-duty tax-rates))
                       (calculate-percentage declared-value (get import-duty-rate tax-rates))
                       (get minimum-duty tax-rates)))
      (vat-amount (calculate-percentage (+ declared-value import-duty) (get vat-rate tax-rates)))
      (excise-amount (calculate-percentage declared-value (get excise-rate tax-rates)))
      (anti-dumping-amount (calculate-percentage declared-value (get anti-dumping-rate tax-rates)))
      (customs-fee (var-get processing-fee))
      
      (total-duty import-duty)
      (total-tax (+ vat-amount excise-amount anti-dumping-amount))
      (total-fees customs-fee)
    )
      
      (map-set DutyCalculations
        {calculation-id: calculation-id}
        {
          importer: tx-sender,
          commodity-code: commodity-code,
          country-origin: country-origin,
          declared-value: declared-value,
          quantity: quantity,
          unit: unit,
          total-duty: total-duty,
          total-tax: total-tax,
          total-fees: total-fees,
          calculation-date: stacks-block-height,
          status: PAYMENT_STATUS_PENDING,
          exemption-applied: none,
          payment-reference: none
        }
      )
      
      (match (map-get? UserCalculations {user: tx-sender})
        user-calcs (map-set UserCalculations
                     {user: tx-sender}
                     {calculation-ids: (unwrap! (as-max-len?
                       (append (get calculation-ids user-calcs) calculation-id) u200)
                       ERR_INVALID_CALCULATION)})
        (map-set UserCalculations
          {user: tx-sender}
          {calculation-ids: (list calculation-id)}))
      
      (var-set next-calculation-id (+ calculation-id u1))
      
      (print {
        action: "duty-calculated",
        calculation-id: calculation-id,
        total-amount: (+ total-duty total-tax total-fees)
      })
      
      (ok calculation-id)
    )
  )
)

;; Apply Tax Exemption
(define-public (apply-exemption (calculation-id uint) (exemption-id uint))
  (let (
    (calculation (unwrap! (map-get? DutyCalculations {calculation-id: calculation-id}) ERR_INVALID_CALCULATION))
    (exemption (unwrap! (map-get? TaxExemptions {exemption-id: exemption-id}) ERR_EXEMPTION_NOT_VALID))
  )
    (asserts! (is-eq (get importer calculation) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get commodity-code calculation) (get commodity-code exemption)) ERR_EXEMPTION_NOT_VALID)
    
    (asserts! (<= (get valid-from exemption) stacks-block-height) ERR_EXEMPTION_NOT_VALID)
    (asserts! (> (get valid-until exemption) stacks-block-height) ERR_EXEMPTION_NOT_VALID)
    
    (let (
      (discounted-duty (apply-exemption-discount (get total-duty calculation) (get percentage exemption)))
      (discounted-tax (apply-exemption-discount (get total-tax calculation) (get percentage exemption)))
    )
      (map-set DutyCalculations
        {calculation-id: calculation-id}
        (merge calculation {
          total-duty: discounted-duty,
          total-tax: discounted-tax,
          exemption-applied: (some exemption-id)
        })
      )
      
      (print {
        action: "exemption-applied",
        calculation-id: calculation-id,
        exemption-id: exemption-id,
        discount-percentage: (get percentage exemption)
      })
      
      (ok true)
    )
  )
)

;; Payment Processing
(define-public (process-duty-payment (calculation-id uint) (payment-method (string-ascii 50)))
  (let (
    (calculation (unwrap! (map-get? DutyCalculations {calculation-id: calculation-id}) ERR_INVALID_CALCULATION))
    (payment-id (var-get next-payment-id))
    (total-amount (+ (get total-duty calculation) (get total-tax calculation) (get total-fees calculation)))
  )
    (asserts! (is-eq (get importer calculation) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status calculation) PAYMENT_STATUS_PENDING) ERR_PAYMENT_FAILED)
    (asserts! (> total-amount u0) ERR_INVALID_CALCULATION)
    
    (map-set TaxPayments
      {payment-id: payment-id}
      {
        calculation-id: calculation-id,
        payer: tx-sender,
        amount-due: total-amount,
        amount-paid: total-amount,
        payment-date: stacks-block-height,
        payment-method: payment-method,
        status: PAYMENT_STATUS_PAID
      }
    )
    
    (map-set DutyCalculations
      {calculation-id: calculation-id}
      (merge calculation {
        status: PAYMENT_STATUS_PAID,
        payment-reference: (some payment-id)
      })
    )
    
    (var-set next-payment-id (+ payment-id u1))
    (var-set total-duty-collected (+ (var-get total-duty-collected) total-amount))
    
    (print {
      action: "payment-processed",
      calculation-id: calculation-id,
      payment-id: payment-id,
      amount: total-amount
    })
    
    (ok payment-id)
  )
)

;; Tax Exemption Management
(define-public (create-tax-exemption (beneficiary principal) (commodity-code (string-ascii 20)))
  (let ((exemption-id (var-get next-exemption-id)))
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    
    (map-set TaxExemptions
      {exemption-id: exemption-id}
      {
        beneficiary: beneficiary,
        commodity-code: commodity-code,
        exemption-type: u1,
        percentage: u50,
        valid-from: stacks-block-height,
        valid-until: (+ stacks-block-height u26280),
        authority: "customs-authority",
        conditions: "Standard exemption conditions apply"
      }
    )
    
    (var-set next-exemption-id (+ exemption-id u1))
    
    (print {
      action: "exemption-created",
      exemption-id: exemption-id,
      beneficiary: beneficiary
    })
    
    (ok exemption-id)
  )
)

;; Query Functions
(define-read-only (get-tax-rates (commodity-code (string-ascii 20)) (country-origin (string-ascii 50)))
  (map-get? TaxRates {commodity-code: commodity-code, country-origin: country-origin})
)

(define-read-only (get-duty-calculation (calculation-id uint))
  (map-get? DutyCalculations {calculation-id: calculation-id})
)

(define-read-only (get-payment-details (payment-id uint))
  (map-get? TaxPayments {payment-id: payment-id})
)

(define-read-only (get-tax-exemption (exemption-id uint))
  (map-get? TaxExemptions {exemption-id: exemption-id})
)

(define-read-only (get-user-calculations (user principal))
  (map-get? UserCalculations {user: user})
)

(define-read-only (get-total-duty-collected)
  (var-get total-duty-collected)
)

(define-read-only (estimate-duties
    (commodity-code (string-ascii 20))
    (country-origin (string-ascii 50))
    (declared-value uint))
  
  (match (map-get? TaxRates {commodity-code: commodity-code, country-origin: country-origin})
    tax-rates (let (
                (import-duty (if (> (calculate-percentage declared-value (get import-duty-rate tax-rates)) (get minimum-duty tax-rates))
                             (calculate-percentage declared-value (get import-duty-rate tax-rates))
                             (get minimum-duty tax-rates)))
                (vat-amount (calculate-percentage (+ declared-value import-duty) (get vat-rate tax-rates)))
                (excise-amount (calculate-percentage declared-value (get excise-rate tax-rates)))
                (anti-dumping-amount (calculate-percentage declared-value (get anti-dumping-rate tax-rates)))
                (customs-fee (var-get processing-fee))
              )
              (ok {
                total-duty: import-duty,
                total-tax: (+ vat-amount excise-amount anti-dumping-amount),
                total-fees: customs-fee,
                grand-total: (+ import-duty vat-amount excise-amount anti-dumping-amount customs-fee)
              }))
    ERR_TAX_NOT_FOUND)
)

;; Administrative Functions
(define-public (update-processing-fee (new-fee uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (var-set processing-fee new-fee)
    (print {action: "processing-fee-updated", new-fee: new-fee})
    (ok true)
  )
)
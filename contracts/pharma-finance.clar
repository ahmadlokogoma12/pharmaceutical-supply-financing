;; Pharmaceutical Supply Chain Financing Smart Contract
;; Trade finance platform for pharmaceutical supply chains with automated invoice factoring
;; and drug authenticity verification to reduce financing costs and ensure drug safety

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_INVOICE_NOT_FOUND (err u102))
(define-constant ERR_SHIPMENT_NOT_FOUND (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_INVALID_STATUS (err u105))
(define-constant ERR_CONTRACT_PAUSED (err u106))
(define-constant ERR_INVALID_VERIFICATION (err u107))
(define-constant ERR_DUPLICATE_INVOICE (err u108))
(define-constant ERR_EXPIRED_INVOICE (err u109))

;; Invoice status constants
(define-constant STATUS_SUBMITTED u0)
(define-constant STATUS_VERIFIED u1)
(define-constant STATUS_APPROVED u2)
(define-constant STATUS_FUNDED u3)
(define-constant STATUS_PAID u4)
(define-constant STATUS_REJECTED u5)

;; Shipment status constants
(define-constant SHIPMENT_PENDING u0)
(define-constant SHIPMENT_IN_TRANSIT u1)
(define-constant SHIPMENT_DELIVERED u2)
(define-constant SHIPMENT_VERIFIED u3)
(define-constant SHIPMENT_COUNTERFEIT u4)

;; Financing parameters
(define-constant MIN_INVOICE_AMOUNT u1000000000) ;; $1,000 with 6 decimals
(define-constant MAX_INVOICE_AMOUNT u100000000000) ;; $100,000 with 6 decimals
(define-constant BASE_FACTORING_RATE u200) ;; 2% base rate
(define-constant MAX_FACTORING_RATE u1000) ;; 10% maximum rate
(define-constant VERIFICATION_REWARD u50000000) ;; $50 reward for successful verification

;; data variables
(define-data-var contract-paused bool false)
(define-data-var total-invoices uint u0)
(define-data-var total-funded uint u0)
(define-data-var next-invoice-id uint u1)
(define-data-var next-shipment-id uint u1)
(define-data-var financing-pool-balance uint u0)
(define-data-var total-verified-shipments uint u0)

;; Invoice records for factoring
(define-map invoices
  { invoice-id: uint }
  {
    supplier: principal,
    distributor: principal,
    amount: uint,
    due-date: uint,
    factoring-rate: uint,
    status: uint,
    shipment-id: uint,
    created-at: uint,
    funded-at: (optional uint),
    verification-hash: (string-ascii 64)
  }
)

;; Pharmaceutical shipment tracking
(define-map shipments
  { shipment-id: uint }
  {
    manufacturer: principal,
    distributor: principal,
    drug-name: (string-ascii 100),
    batch-number: (string-ascii 50),
    quantity: uint,
    manufacturing-date: uint,
    expiry-date: uint,
    current-location: (string-ascii 100),
    status: uint,
    authenticity-verified: bool,
    temperature-compliance: bool,
    chain-of-custody: (list 10 principal)
  }
)

;; Supplier profiles and credit ratings
(define-map supplier-profiles
  { supplier: principal }
  {
    company-name: (string-ascii 100),
    credit-rating: uint, ;; 1-10 scale
    total-invoices: uint,
    successful-deliveries: uint,
    default-count: uint,
    average-delivery-time: uint,
    verified-manufacturer: bool
  }
)

;; Distributor profiles
(define-map distributor-profiles
  { distributor: principal }
  {
    company-name: (string-ascii 100),
    payment-history: uint, ;; 1-10 scale
    total-purchases: uint,
    on-time-payments: uint,
    credit-limit: uint,
    compliance-score: uint
  }
)

;; Drug authenticity database
(define-map drug-registry
  { drug-id: (string-ascii 100) }
  {
    approved-name: (string-ascii 100),
    manufacturer: principal,
    active-ingredients: (string-ascii 200),
    dosage-form: (string-ascii 50),
    regulatory-approval: bool,
    counterfeit-reports: uint
  }
)

;; Financing providers (factoring companies, banks)
(define-map financing-providers
  { provider: principal }
  {
    company-name: (string-ascii 100),
    available-capital: uint,
    interest-rate: uint,
    risk-appetite: uint, ;; 1-10 scale
    active-deals: uint
  }
)

;; Working capital analytics
(define-map working-capital-metrics
  { company: principal }
  {
    current-receivables: uint,
    current-payables: uint,
    average-collection-period: uint,
    cash-conversion-cycle: uint,
    financing-cost-savings: uint
  }
)

;; Supply chain checkpoints
(define-map supply-chain-checkpoints
  { checkpoint-id: uint }
  {
    shipment-id: uint,
    location: (string-ascii 100),
    timestamp: uint,
    verifier: principal,
    temperature-reading: uint,
    integrity-check: bool
  }
)

;; private functions

;; Calculate factoring rate based on supplier creditworthiness
(define-private (calculate-factoring-rate (supplier principal) (amount uint))
  (let
    (
      (supplier-profile (default-to
        { company-name: "", credit-rating: u5, total-invoices: u0, successful-deliveries: u0, default-count: u0, average-delivery-time: u30, verified-manufacturer: false }
        (map-get? supplier-profiles { supplier: supplier })
      ))
      (credit-rating (get credit-rating supplier-profile))
      (risk-multiplier (if (>= credit-rating u8) u1 ;; Low risk
                          (if (>= credit-rating u5) u2 ;; Medium risk
                              u3))) ;; High risk
      (amount-factor (if (> amount u10000000000) u1 ;; Large amount gets better rate
                         (if (> amount u5000000000) u2
                             u3)))
      (calculated-rate (* BASE_FACTORING_RATE (+ risk-multiplier amount-factor)))
    )
    (if (> calculated-rate MAX_FACTORING_RATE) MAX_FACTORING_RATE calculated-rate)
  )
)

;; Verify drug authenticity based on batch and manufacturer data
(define-private (verify-drug-authenticity (drug-name (string-ascii 100)) (manufacturer principal) (batch (string-ascii 50)))
  (let
    (
      (drug-data (map-get? drug-registry { drug-id: drug-name }))
    )
    (match drug-data
      drug-info (and (is-eq (get manufacturer drug-info) manufacturer)
                    (get regulatory-approval drug-info)
                    (< (get counterfeit-reports drug-info) u5))
      false
    )
  )
)

;; Calculate working capital impact
(define-private (update-working-capital-metrics (company principal) (invoice-amount uint) (days-saved uint))
  (let
    (
      (current-metrics (default-to
        { current-receivables: u0, current-payables: u0, average-collection-period: u45, cash-conversion-cycle: u60, financing-cost-savings: u0 }
        (map-get? working-capital-metrics { company: company })
      ))
      (daily-carrying-cost (/ (* invoice-amount u15) u36500)) ;; 1.5% annual carrying cost
      (cost-savings (* daily-carrying-cost days-saved))
    )
    (map-set working-capital-metrics
      { company: company }
      {
        current-receivables: (+ (get current-receivables current-metrics) invoice-amount),
        current-payables: (get current-payables current-metrics),
        average-collection-period: (if (> days-saved u0) 
                                     (- (get average-collection-period current-metrics) days-saved)
                                     (get average-collection-period current-metrics)),
        cash-conversion-cycle: (get cash-conversion-cycle current-metrics),
        financing-cost-savings: (+ (get financing-cost-savings current-metrics) cost-savings)
      }
    )
  )
)

;; public functions

;; Register supplier profile
(define-public (register-supplier (company-name (string-ascii 100)) (verified-manufacturer bool))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (ok (map-set supplier-profiles
      { supplier: tx-sender }
      {
        company-name: company-name,
        credit-rating: u5, ;; Default rating
        total-invoices: u0,
        successful-deliveries: u0,
        default-count: u0,
        average-delivery-time: u30,
        verified-manufacturer: verified-manufacturer
      }
    ))
  )
)

;; Register distributor profile  
(define-public (register-distributor (company-name (string-ascii 100)) (credit-limit uint))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (ok (map-set distributor-profiles
      { distributor: tx-sender }
      {
        company-name: company-name,
        payment-history: u5, ;; Default rating
        total-purchases: u0,
        on-time-payments: u0,
        credit-limit: credit-limit,
        compliance-score: u5
      }
    ))
  )
)

;; Submit invoice for factoring
(define-public (submit-invoice (distributor principal) (amount uint) (due-date uint) 
                              (shipment-id uint) (verification-hash (string-ascii 64)))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (and (>= amount MIN_INVOICE_AMOUNT) (<= amount MAX_INVOICE_AMOUNT)) ERR_INVALID_AMOUNT)
    (asserts! (> due-date stacks-block-height) ERR_EXPIRED_INVOICE)
    
    (let
      (
        (invoice-id (var-get next-invoice-id))
        (factoring-rate (calculate-factoring-rate tx-sender amount))
      )
      ;; Create invoice record
      (map-set invoices
        { invoice-id: invoice-id }
        {
          supplier: tx-sender,
          distributor: distributor,
          amount: amount,
          due-date: due-date,
          factoring-rate: factoring-rate,
          status: STATUS_SUBMITTED,
          shipment-id: shipment-id,
          created-at: stacks-block-height,
          funded-at: none,
          verification-hash: verification-hash
        }
      )
      
      ;; Update counters
      (var-set next-invoice-id (+ invoice-id u1))
      (var-set total-invoices (+ (var-get total-invoices) u1))
      
      (ok {
        invoice-id: invoice-id,
        factoring-rate: factoring-rate,
        estimated-funding: (- amount (/ (* amount factoring-rate) u10000))
      })
    )
  )
)

;; Track pharmaceutical shipment
(define-public (track-shipment (drug-name (string-ascii 100)) (batch-number (string-ascii 50))
                              (quantity uint) (manufacturing-date uint) (expiry-date uint)
                              (distributor principal))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
    (asserts! (> expiry-date stacks-block-height) ERR_INVALID_VERIFICATION)
    
    (let
      (
        (shipment-id (var-get next-shipment-id))
        (is-authentic (verify-drug-authenticity drug-name tx-sender batch-number))
      )
      ;; Create shipment record
      (map-set shipments
        { shipment-id: shipment-id }
        {
          manufacturer: tx-sender,
          distributor: distributor,
          drug-name: drug-name,
          batch-number: batch-number,
          quantity: quantity,
          manufacturing-date: manufacturing-date,
          expiry-date: expiry-date,
          current-location: "Manufacturing Facility",
          status: SHIPMENT_PENDING,
          authenticity-verified: is-authentic,
          temperature-compliance: true,
          chain-of-custody: (list tx-sender)
        }
      )
      
      ;; Update shipment counter
      (var-set next-shipment-id (+ shipment-id u1))
      
      (ok {
        shipment-id: shipment-id,
        authenticity-verified: is-authentic,
        status: "pending-shipment"
      })
    )
  )
)

;; Update shipment location and verify authenticity
(define-public (update-shipment-location (shipment-id uint) (new-location (string-ascii 100)) 
                                        (temperature-compliant bool))
  (let
    (
      (shipment-data (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (or (is-eq (get manufacturer shipment-data) tx-sender)
                 (is-eq (get distributor shipment-data) tx-sender)) ERR_NOT_AUTHORIZED)
    
    ;; Update shipment record
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment-data {
        current-location: new-location,
        status: SHIPMENT_IN_TRANSIT,
        temperature-compliance: (and (get temperature-compliance shipment-data) temperature-compliant),
        chain-of-custody: (unwrap-panic (as-max-len? (append (get chain-of-custody shipment-data) tx-sender) u10))
      })
    )
    
    (ok {
      shipment-id: shipment-id,
      current-location: new-location,
      temperature-compliant: temperature-compliant
    })
  )
)

;; Approve invoice for factoring (financing provider)
(define-public (approve-invoice-factoring (invoice-id uint))
  (let
    (
      (invoice-data (unwrap! (map-get? invoices { invoice-id: invoice-id }) ERR_INVOICE_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get status invoice-data) STATUS_SUBMITTED) ERR_INVALID_STATUS)
    
    (let
      (
        (funding-amount (- (get amount invoice-data) (/ (* (get amount invoice-data) (get factoring-rate invoice-data)) u10000)))
      )
      (asserts! (>= (var-get financing-pool-balance) funding-amount) ERR_INSUFFICIENT_FUNDS)
      
      ;; Update invoice status
      (map-set invoices
        { invoice-id: invoice-id }
        (merge invoice-data {
          status: STATUS_FUNDED,
          funded-at: (some stacks-block-height)
        })
      )
      
      ;; Update pool balance and metrics
      (var-set financing-pool-balance (- (var-get financing-pool-balance) funding-amount))
      (var-set total-funded (+ (var-get total-funded) funding-amount))
      
      ;; Update working capital metrics
      (update-working-capital-metrics (get supplier invoice-data) (get amount invoice-data) u15)
      
      (ok {
        invoice-id: invoice-id,
        funded-amount: funding-amount,
        factoring-fee: (/ (* (get amount invoice-data) (get factoring-rate invoice-data)) u10000)
      })
    )
  )
)

;; Verify shipment delivery and authenticity
(define-public (verify-delivery (shipment-id uint) (authenticity-confirmed bool))
  (let
    (
      (shipment-data (unwrap! (map-get? shipments { shipment-id: shipment-id }) ERR_SHIPMENT_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get distributor shipment-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status shipment-data) SHIPMENT_IN_TRANSIT) ERR_INVALID_STATUS)
    
    ;; Update shipment status
    (map-set shipments
      { shipment-id: shipment-id }
      (merge shipment-data {
        status: (if authenticity-confirmed SHIPMENT_VERIFIED SHIPMENT_COUNTERFEIT),
        authenticity-verified: authenticity-confirmed
      })
    )
    
    ;; Update verification counter and reward verifier if authentic
    (if authenticity-confirmed
      (begin
        (var-set total-verified-shipments (+ (var-get total-verified-shipments) u1))
        (var-set financing-pool-balance (- (var-get financing-pool-balance) VERIFICATION_REWARD))
      )
      true
    )
    
    (ok {
      shipment-id: shipment-id,
      authenticity-verified: authenticity-confirmed,
      verification-reward: (if authenticity-confirmed VERIFICATION_REWARD u0)
    })
  )
)

;; Add funds to financing pool (for factoring providers)
(define-public (fund-financing-pool (amount uint))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    ;; Update pool balance
    (var-set financing-pool-balance (+ (var-get financing-pool-balance) amount))
    
    (ok {
      pool-balance: (var-get financing-pool-balance),
      contribution: amount,
      contributor: tx-sender
    })
  )
)

;; Get invoice information
(define-read-only (get-invoice-info (invoice-id uint))
  (map-get? invoices { invoice-id: invoice-id })
)

;; Get shipment tracking information
(define-read-only (get-shipment-info (shipment-id uint))
  (map-get? shipments { shipment-id: shipment-id })
)

;; Get supplier profile
(define-read-only (get-supplier-profile (supplier principal))
  (map-get? supplier-profiles { supplier: supplier })
)

;; Get working capital metrics
(define-read-only (get-working-capital-metrics (company principal))
  (map-get? working-capital-metrics { company: company })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-invoices: (var-get total-invoices),
    total-funded: (var-get total-funded),
    pool-balance: (var-get financing-pool-balance),
    verified-shipments: (var-get total-verified-shipments),
    contract-paused: (var-get contract-paused)
  }
)

;; Emergency pause (owner only)
(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused true)
    (ok true)
  )
)

;; Resume contract (owner only)
(define-public (resume-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused false)
    (ok true)
  )
)


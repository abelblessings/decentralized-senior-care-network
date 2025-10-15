;; Care Payment Coordinator Contract
;; Manages automated payments, insurance claims, and billing for senior care services

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_INSUFFICIENT_BALANCE (err u201))
(define-constant ERR_INVALID_AMOUNT (err u202))
(define-constant ERR_PAYMENT_NOT_FOUND (err u203))
(define-constant ERR_ALREADY_PROCESSED (err u204))
(define-constant ERR_INVALID_TIMESHEET (err u205))
(define-constant ERR_CLAIM_DENIED (err u206))
(define-constant ERR_INVALID_INSURANCE (err u207))
(define-constant ERR_PAYMENT_OVERDUE (err u208))
(define-constant ERR_DISPUTE_ACTIVE (err u209))

;; Payment status constants
(define-constant PAYMENT_PENDING u1)
(define-constant PAYMENT_PROCESSED u2)
(define-constant PAYMENT_FAILED u3)
(define-constant PAYMENT_DISPUTED u4)
(define-constant PAYMENT_REFUNDED u5)

;; Insurance claim status
(define-constant CLAIM_SUBMITTED u1)
(define-constant CLAIM_APPROVED u2)
(define-constant CLAIM_DENIED u3)
(define-constant CLAIM_UNDER_REVIEW u4)

;; Data structures
(define-map payment-records
  { payment-id: uint }
  {
    match-id: uint,
    caregiver-id: principal,
    senior-id: principal,
    service-date: uint,
    hours-worked: uint,
    hourly-rate: uint,
    base-amount: uint,
    bonus-amount: uint,
    total-amount: uint,
    payment-sources: (list 5 { source: (string-ascii 32), amount: uint, percentage: uint }),
    payment-status: uint,
    payment-date: uint,
    created-date: uint
  }
)

(define-map insurance-claims
  { claim-id: uint }
  {
    payment-id: uint,
    policy-holder: principal,
    insurance-provider: (string-ascii 64),
    policy-number: (string-ascii 32),
    claim-amount: uint,
    service-codes: (list 10 (string-ascii 16)),
    claim-status: uint,
    submission-date: uint,
    approval-date: (optional uint),
    denial-reason: (optional (string-ascii 128)),
    reimbursement-amount: uint
  }
)

(define-map family-contributions
  { contribution-id: uint }
  {
    senior-id: principal,
    contributor: principal,
    monthly-commitment: uint,
    total-contributed: uint,
    last-payment: uint,
    payment-method: (string-ascii 32),
    auto-pay-enabled: bool,
    contribution-percentage: uint
  }
)

(define-map caregiver-timesheets
  { timesheet-id: uint }
  {
    caregiver-id: principal,
    senior-id: principal,
    service-period: uint,
    total-hours: uint,
    regular-hours: uint,
    overtime-hours: uint,
    services-provided: (list 20 { service: (string-ascii 32), duration: uint, rate: uint }),
    mileage: uint,
    expenses: uint,
    timesheet-status: uint,
    submitted-date: uint,
    approved-by: (optional principal),
    approval-date: (optional uint)
  }
)

(define-map payment-disputes
  { dispute-id: uint }
  {
    payment-id: uint,
    disputing-party: principal,
    dispute-reason: (string-ascii 256),
    disputed-amount: uint,
    supporting-documents: (list 5 (string-ascii 128)),
    filing-date: uint,
    resolution-date: (optional uint),
    mediator: (optional principal),
    resolution: (optional (string-ascii 256)),
    dispute-status: uint
  }
)

(define-map billing-accounts
  { account-id: principal }
  {
    account-holder: principal,
    balance: uint,
    credit-limit: uint,
    payment-methods: (list 3 (string-ascii 64)),
    billing-address: (string-ascii 128),
    auto-pay-enabled: bool,
    last-payment: uint,
    payment-history: (list 12 uint),
    account-status: uint
  }
)

;; Data variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var next-payment-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-contribution-id uint u1)
(define-data-var next-timesheet-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5%
(define-data-var overtime-multiplier uint u150) ;; 1.5x for overtime
(define-data-var mileage-rate uint u55) ;; $0.55 per mile
(define-data-var payment-processing-fee uint u300) ;; 3%

;; Helper functions
(define-private (is-authorized (user principal))
  (or 
    (is-eq user (var-get contract-admin))
    (is-eq user CONTRACT_OWNER)
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (calculate-overtime-pay (regular-hours uint) (overtime-hours uint) (hourly-rate uint))
  (let
    (
      (regular-pay (* regular-hours hourly-rate))
      (overtime-pay (* overtime-hours (/ (* hourly-rate (var-get overtime-multiplier)) u100)))
    )
    (+ regular-pay overtime-pay)
  )
)

;; Timesheet management
(define-public (submit-timesheet
    (senior-id principal)
    (service-period uint)
    (total-hours uint)
    (regular-hours uint)
    (overtime-hours uint)
    (services-provided (list 20 { service: (string-ascii 32), duration: uint, rate: uint }))
    (mileage uint)
    (expenses uint)
  )
  (let
    (
      (timesheet-id (var-get next-timesheet-id))
    )
    (asserts! (is-eq (+ regular-hours overtime-hours) total-hours) ERR_INVALID_TIMESHEET)
    (asserts! (> total-hours u0) ERR_INVALID_TIMESHEET)
    (asserts! (>= expenses u0) ERR_INVALID_AMOUNT)
    
    (map-set caregiver-timesheets
      { timesheet-id: timesheet-id }
      {
        caregiver-id: tx-sender,
        senior-id: senior-id,
        service-period: service-period,
        total-hours: total-hours,
        regular-hours: regular-hours,
        overtime-hours: overtime-hours,
        services-provided: services-provided,
        mileage: mileage,
        expenses: expenses,
        timesheet-status: PAYMENT_PENDING,
        submitted-date: block-height,
        approved-by: none,
        approval-date: none
      }
    )
    
    (var-set next-timesheet-id (+ timesheet-id u1))
    (ok timesheet-id)
  )
)

;; Approve timesheet and create payment
(define-public (approve-timesheet-and-create-payment
    (timesheet-id uint)
    (hourly-rate uint)
    (bonus-amount uint)
  )
  (let
    (
      (timesheet (unwrap! (map-get? caregiver-timesheets { timesheet-id: timesheet-id }) ERR_PAYMENT_NOT_FOUND))
      (base-pay (calculate-overtime-pay (get regular-hours timesheet) (get overtime-hours timesheet) hourly-rate))
      (mileage-pay (* (get mileage timesheet) (var-get mileage-rate)))
      (total-amount (+ base-pay bonus-amount mileage-pay (get expenses timesheet)))
      (payment-id (var-get next-payment-id))
    )
    (asserts! (is-eq (get timesheet-status timesheet) PAYMENT_PENDING) ERR_ALREADY_PROCESSED)
    (asserts! (or (is-eq tx-sender (get senior-id timesheet))
                  (is-authorized tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (> hourly-rate u0) ERR_INVALID_AMOUNT)
    
    ;; Update timesheet status
    (map-set caregiver-timesheets
      { timesheet-id: timesheet-id }
      (merge timesheet {
        timesheet-status: PAYMENT_PROCESSED,
        approved-by: (some tx-sender),
        approval-date: (some block-height)
      })
    )
    
    ;; Create payment record
    (map-set payment-records
      { payment-id: payment-id }
      {
        match-id: u0, ;; Would be linked to actual match
        caregiver-id: (get caregiver-id timesheet),
        senior-id: (get senior-id timesheet),
        service-date: (get service-period timesheet),
        hours-worked: (get total-hours timesheet),
        hourly-rate: hourly-rate,
        base-amount: base-pay,
        bonus-amount: bonus-amount,
        total-amount: total-amount,
        payment-sources: (list),
        payment-status: PAYMENT_PENDING,
        payment-date: u0,
        created-date: block-height
      }
    )
    
    (var-set next-payment-id (+ payment-id u1))
    (ok payment-id)
  )
)

;; Process payment to caregiver
(define-public (process-caregiver-payment (payment-id uint))
  (let
    (
      (payment-record (unwrap! (map-get? payment-records { payment-id: payment-id }) ERR_PAYMENT_NOT_FOUND))
      (platform-fee (calculate-platform-fee (get total-amount payment-record)))
      (net-payment (- (get total-amount payment-record) platform-fee))
    )
    (asserts! (is-eq (get payment-status payment-record) PAYMENT_PENDING) ERR_ALREADY_PROCESSED)
    (asserts! (or (is-eq tx-sender (get senior-id payment-record))
                  (is-authorized tx-sender)) ERR_NOT_AUTHORIZED)
    
    ;; In a real implementation, this would transfer tokens to the caregiver
    ;; For now, just update the payment status
    (map-set payment-records
      { payment-id: payment-id }
      (merge payment-record {
        payment-status: PAYMENT_PROCESSED,
        payment-date: block-height
      })
    )
    
    (ok net-payment)
  )
)

;; Family contribution management
(define-public (setup-family-contribution
    (senior-id principal)
    (monthly-commitment uint)
    (payment-method (string-ascii 32))
    (auto-pay-enabled bool)
    (contribution-percentage uint)
  )
  (let
    (
      (contribution-id (var-get next-contribution-id))
    )
    (asserts! (> monthly-commitment u0) ERR_INVALID_AMOUNT)
    (asserts! (and (>= contribution-percentage u0) (<= contribution-percentage u100)) ERR_INVALID_AMOUNT)
    
    (map-set family-contributions
      { contribution-id: contribution-id }
      {
        senior-id: senior-id,
        contributor: tx-sender,
        monthly-commitment: monthly-commitment,
        total-contributed: u0,
        last-payment: u0,
        payment-method: payment-method,
        auto-pay-enabled: auto-pay-enabled,
        contribution-percentage: contribution-percentage
      }
    )
    
    (var-set next-contribution-id (+ contribution-id u1))
    (ok contribution-id)
  )
)

;; Insurance claim submission
(define-public (submit-insurance-claim
    (payment-id uint)
    (insurance-provider (string-ascii 64))
    (policy-number (string-ascii 32))
    (service-codes (list 10 (string-ascii 16)))
  )
  (let
    (
      (payment-record (unwrap! (map-get? payment-records { payment-id: payment-id }) ERR_PAYMENT_NOT_FOUND))
      (claim-id (var-get next-claim-id))
    )
    (asserts! (or (is-eq tx-sender (get senior-id payment-record))
                  (is-authorized tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (> (len service-codes) u0) ERR_INVALID_INSURANCE)
    
    (map-set insurance-claims
      { claim-id: claim-id }
      {
        payment-id: payment-id,
        policy-holder: (get senior-id payment-record),
        insurance-provider: insurance-provider,
        policy-number: policy-number,
        claim-amount: (get total-amount payment-record),
        service-codes: service-codes,
        claim-status: CLAIM_SUBMITTED,
        submission-date: block-height,
        approval-date: none,
        denial-reason: none,
        reimbursement-amount: u0
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

;; Process insurance claim decision
(define-public (process-insurance-claim
    (claim-id uint)
    (claim-decision (string-ascii 16))
    (reimbursement-amount uint)
    (decision-notes (optional (string-ascii 128)))
  )
  (let
    (
      (claim-record (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR_PAYMENT_NOT_FOUND))
      (new-status (if (is-eq claim-decision "approved") CLAIM_APPROVED CLAIM_DENIED))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get claim-status claim-record) CLAIM_SUBMITTED) ERR_ALREADY_PROCESSED)
    
    (map-set insurance-claims
      { claim-id: claim-id }
      (merge claim-record {
        claim-status: new-status,
        approval-date: (some block-height),
        denial-reason: decision-notes,
        reimbursement-amount: reimbursement-amount
      })
    )
    
    (ok { claim-id: claim-id, status: new-status, amount: reimbursement-amount })
  )
)

;; Payment dispute management
(define-public (file-payment-dispute
    (payment-id uint)
    (dispute-reason (string-ascii 256))
    (disputed-amount uint)
    (supporting-documents (list 5 (string-ascii 128)))
  )
  (let
    (
      (payment-record (unwrap! (map-get? payment-records { payment-id: payment-id }) ERR_PAYMENT_NOT_FOUND))
      (dispute-id (var-get next-dispute-id))
    )
    (asserts! (or (is-eq tx-sender (get caregiver-id payment-record))
                  (is-eq tx-sender (get senior-id payment-record))) ERR_NOT_AUTHORIZED)
    (asserts! (<= disputed-amount (get total-amount payment-record)) ERR_INVALID_AMOUNT)
    
    (map-set payment-disputes
      { dispute-id: dispute-id }
      {
        payment-id: payment-id,
        disputing-party: tx-sender,
        dispute-reason: dispute-reason,
        disputed-amount: disputed-amount,
        supporting-documents: supporting-documents,
        filing-date: block-height,
        resolution-date: none,
        mediator: none,
        resolution: none,
        dispute-status: PAYMENT_PENDING
      }
    )
    
    ;; Update payment status to disputed
    (map-set payment-records
      { payment-id: payment-id }
      (merge payment-record { payment-status: PAYMENT_DISPUTED })
    )
    
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

;; Calculate care costs based on complexity and services
(define-public (calculate-care-costs
    (base-hours uint)
    (care-level uint)
    (special-services (list 10 (string-ascii 32)))
    (geographic-multiplier uint)
  )
  (let
    (
      (base-cost (* base-hours u2500)) ;; $25/hour base rate
      (complexity-multiplier (+ u100 (* care-level u20))) ;; +20% per care level
      (adjusted-cost (/ (* base-cost complexity-multiplier) u100))
      (geographic-adjustment (/ (* adjusted-cost geographic-multiplier) u100))
      (service-upcharge (* (len special-services) u500)) ;; $5 per special service
    )
    (ok (+ geographic-adjustment service-upcharge))
  )
)

;; Read-only functions
(define-read-only (get-payment-record (payment-id uint))
  (map-get? payment-records { payment-id: payment-id })
)

(define-read-only (get-insurance-claim (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-family-contribution (contribution-id uint))
  (map-get? family-contributions { contribution-id: contribution-id })
)

(define-read-only (get-timesheet (timesheet-id uint))
  (map-get? caregiver-timesheets { timesheet-id: timesheet-id })
)

(define-read-only (get-payment-dispute (dispute-id uint))
  (map-get? payment-disputes { dispute-id: dispute-id })
)

(define-read-only (get-billing-account (account-id principal))
  (map-get? billing-accounts { account-id: account-id })
)

(define-read-only (get-contract-stats)
  {
    total-payments: (- (var-get next-payment-id) u1),
    total-claims: (- (var-get next-claim-id) u1),
    total-contributions: (- (var-get next-contribution-id) u1),
    total-timesheets: (- (var-get next-timesheet-id) u1),
    total-disputes: (- (var-get next-dispute-id) u1),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

;; Admin functions
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_AMOUNT) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok new-rate)
  )
)

(define-public (set-overtime-multiplier (new-multiplier uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= new-multiplier u100) (<= new-multiplier u200)) ERR_INVALID_AMOUNT)
    (var-set overtime-multiplier new-multiplier)
    (ok new-multiplier)
  )
)

(define-public (set-mileage-rate (new-rate uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (var-set mileage-rate new-rate)
    (ok new-rate)
  )
)

(define-public (emergency-payment-freeze (payment-id uint))
  (let
    (
      (payment-record (unwrap! (map-get? payment-records { payment-id: payment-id }) ERR_PAYMENT_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set payment-records
      { payment-id: payment-id }
      (merge payment-record { payment-status: PAYMENT_DISPUTED })
    )
    
    (ok payment-id)
  )
)


;; title: care-payment-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;


;; Licensing Royalty Distributor Contract
;; Manages patent licensing agreements and automated royalty distribution

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_LICENSE_NOT_FOUND (err u201))
(define-constant ERR_INVALID_AMOUNT (err u202))
(define-constant ERR_LICENSE_EXPIRED (err u203))
(define-constant ERR_PAYMENT_FAILED (err u204))
(define-constant ERR_INVALID_TERMS (err u205))
(define-constant ERR_ALREADY_LICENSED (err u206))
(define-constant ERR_INSUFFICIENT_BALANCE (err u207))
(define-constant ERR_DISTRIBUTION_FAILED (err u208))
(define-constant ERR_INVALID_PERCENTAGE (err u209))

;; License status constants
(define-constant LICENSE_ACTIVE u1)
(define-constant LICENSE_SUSPENDED u2)
(define-constant LICENSE_TERMINATED u3)
(define-constant LICENSE_EXPIRED u4)

;; Data structures
(define-map license-agreements
  { license-id: uint }
  {
    patent-id: uint,
    licensor: principal,
    licensee: principal,
    exclusive: bool,
    royalty-rate: uint,
    minimum-payment: uint,
    upfront-payment: uint,
    territory: (string-ascii 64),
    field-of-use: (string-ascii 128),
    start-date: uint,
    end-date: uint,
    license-status: uint,
    total-payments: uint,
    last-payment: uint
  }
)

(define-map royalty-distributions
  { distribution-id: uint }
  {
    license-id: uint,
    period-start: uint,
    period-end: uint,
    gross-revenue: uint,
    royalty-amount: uint,
    distribution-date: uint,
    stakeholders: (list 10 { recipient: principal, percentage: uint, amount: uint }),
    distributed: bool
  }
)

(define-map revenue-reports
  { report-id: uint }
  {
    license-id: uint,
    reporting-period: uint,
    gross-sales: uint,
    net-sales: uint,
    units-sold: uint,
    territory: (string-ascii 64),
    product-category: (string-ascii 64),
    reporter: principal,
    verified: bool,
    report-date: uint
  }
)

(define-map patent-stakeholders
  { patent-id: uint }
  {
    inventor: principal,
    assignee: principal,
    co-inventors: (list 5 { inventor: principal, share: uint }),
    licensing-agent: (optional principal),
    revenue-split: (list 10 { recipient: principal, percentage: uint })
  }
)

(define-map licensing-compliance
  { license-id: uint, period: uint }
  {
    revenue-reported: bool,
    payment-made: bool,
    payment-amount: uint,
    due-date: uint,
    penalty-applied: bool,
    compliance-score: uint
  }
)

(define-map licensing-disputes
  { dispute-id: uint }
  {
    license-id: uint,
    complainant: principal,
    respondent: principal,
    dispute-type: (string-ascii 64),
    description: (string-ascii 256),
    filing-date: uint,
    resolution-date: (optional uint),
    arbitrator: (optional principal),
    resolution: (optional (string-ascii 256)),
    dispute-status: uint
  }
)

;; Data variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var next-license-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var next-report-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% platform fee
(define-data-var minimum-royalty-rate uint u100) ;; 1% minimum
(define-data-var maximum-royalty-rate uint u5000) ;; 50% maximum
(define-data-var payment-grace-period uint u720) ;; ~5 days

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

(define-private (validate-percentage-total (percentages (list 10 uint)))
  (let
    (
      (total (fold + percentages u0))
    )
    (is-eq total u10000) ;; Should equal 100%
  )
)

;; License creation and management
(define-public (create-license-agreement
    (patent-id uint)
    (licensee principal)
    (exclusive bool)
    (royalty-rate uint)
    (minimum-payment uint)
    (upfront-payment uint)
    (territory (string-ascii 64))
    (field-of-use (string-ascii 128))
    (duration uint)
  )
  (let
    (
      (license-id (var-get next-license-id))
      (start-date block-height)
      (end-date (+ start-date duration))
    )
    (asserts! (and (>= royalty-rate (var-get minimum-royalty-rate)) 
                   (<= royalty-rate (var-get maximum-royalty-rate))) ERR_INVALID_TERMS)
    (asserts! (> duration u0) ERR_INVALID_TERMS)
    (asserts! (> minimum-payment u0) ERR_INVALID_TERMS)
    
    ;; Check if patent is already exclusively licensed
    ;; (This would require integration with patent registry)
    
    (map-set license-agreements
      { license-id: license-id }
      {
        patent-id: patent-id,
        licensor: tx-sender,
        licensee: licensee,
        exclusive: exclusive,
        royalty-rate: royalty-rate,
        minimum-payment: minimum-payment,
        upfront-payment: upfront-payment,
        territory: territory,
        field-of-use: field-of-use,
        start-date: start-date,
        end-date: end-date,
        license-status: LICENSE_ACTIVE,
        total-payments: upfront-payment,
        last-payment: start-date
      }
    )
    
    (var-set next-license-id (+ license-id u1))
    (ok license-id)
  )
)

;; Revenue reporting by licensees
(define-public (report-revenue
    (license-id uint)
    (reporting-period uint)
    (gross-sales uint)
    (net-sales uint)
    (units-sold uint)
    (product-category (string-ascii 64))
  )
  (let
    (
      (license-info (unwrap! (map-get? license-agreements { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (report-id (var-get next-report-id))
    )
    (asserts! (is-eq tx-sender (get licensee license-info)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get license-status license-info) LICENSE_ACTIVE) ERR_LICENSE_EXPIRED)
    (asserts! (and (< (get start-date license-info) block-height)
                   (> (get end-date license-info) block-height)) ERR_LICENSE_EXPIRED)
    (asserts! (>= net-sales u0) ERR_INVALID_AMOUNT)
    (asserts! (>= gross-sales net-sales) ERR_INVALID_AMOUNT)
    
    (map-set revenue-reports
      { report-id: report-id }
      {
        license-id: license-id,
        reporting-period: reporting-period,
        gross-sales: gross-sales,
        net-sales: net-sales,
        units-sold: units-sold,
        territory: (get territory license-info),
        product-category: product-category,
        reporter: tx-sender,
        verified: false,
        report-date: block-height
      }
    )
    
    (var-set next-report-id (+ report-id u1))
    
    ;; Calculate and trigger royalty payment
    (calculate-royalty-payment license-id net-sales)
  )
)

;; Calculate royalty payment based on revenue
(define-private (calculate-royalty-payment (license-id uint) (net-sales uint))
  (let
    (
      (license-info (unwrap! (map-get? license-agreements { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (royalty-amount (/ (* net-sales (get royalty-rate license-info)) u10000))
      (minimum-payment (get minimum-payment license-info))
      (payment-amount (if (> royalty-amount minimum-payment) royalty-amount minimum-payment))
    )
    (process-royalty-payment license-id payment-amount)
  )
)

;; Process royalty payment and distribution
(define-private (process-royalty-payment (license-id uint) (payment-amount uint))
  (let
    (
      (license-info (unwrap! (map-get? license-agreements { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (distribution-id (var-get next-distribution-id))
      (platform-fee (calculate-platform-fee payment-amount))
      (net-payment (- payment-amount platform-fee))
    )
    ;; Create distribution record
    (map-set royalty-distributions
      { distribution-id: distribution-id }
      {
        license-id: license-id,
        period-start: (- block-height u720), ;; Approximate period
        period-end: block-height,
        gross-revenue: payment-amount,
        royalty-amount: net-payment,
        distribution-date: block-height,
        stakeholders: (list), ;; Would be populated from patent-stakeholders
        distributed: false
      }
    )
    
    ;; Update license payment tracking
    (map-set license-agreements
      { license-id: license-id }
      (merge license-info {
        total-payments: (+ (get total-payments license-info) payment-amount),
        last-payment: block-height
      })
    )
    
    (var-set next-distribution-id (+ distribution-id u1))
    (ok distribution-id)
  )
)

;; Set patent stakeholders and revenue distribution
(define-public (set-patent-stakeholders
    (patent-id uint)
    (inventor principal)
    (assignee principal)
    (co-inventors (list 5 { inventor: principal, share: uint }))
    (revenue-split (list 10 { recipient: principal, percentage: uint }))
  )
  (let
    (
      (total-percentage (fold calculate-total-percentage revenue-split u0))
    )
    ;; Only patent owner can set stakeholders (would need patent registry integration)
    (asserts! (is-eq tx-sender assignee) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq total-percentage u10000) ERR_INVALID_PERCENTAGE) ;; Must equal 100%
    
    (map-set patent-stakeholders
      { patent-id: patent-id }
      {
        inventor: inventor,
        assignee: assignee,
        co-inventors: co-inventors,
        licensing-agent: none,
        revenue-split: revenue-split
      }
    )
    
    (ok patent-id)
  )
)

;; Helper function for percentage calculation
(define-private (calculate-total-percentage 
    (stakeholder { recipient: principal, percentage: uint })
    (accumulator uint)
  )
  (+ accumulator (get percentage stakeholder))
)

;; Distribute royalties to stakeholders
(define-public (distribute-royalties (distribution-id uint))
  (let
    (
      (distribution-info (unwrap! (map-get? royalty-distributions { distribution-id: distribution-id }) ERR_LICENSE_NOT_FOUND))
      (license-info (unwrap! (map-get? license-agreements { license-id: (get license-id distribution-info) }) ERR_LICENSE_NOT_FOUND))
      (stakeholder-info (map-get? patent-stakeholders { patent-id: (get patent-id license-info) }))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (get distributed distribution-info)) ERR_DISTRIBUTION_FAILED)
    
    ;; Mark as distributed
    (map-set royalty-distributions
      { distribution-id: distribution-id }
      (merge distribution-info { distributed: true })
    )
    
    ;; In a real implementation, this would distribute payments to stakeholders
    ;; For now, just mark as completed
    (ok (get royalty-amount distribution-info))
  )
)

;; License compliance tracking
(define-public (update-compliance-status
    (license-id uint)
    (period uint)
    (revenue-reported bool)
    (payment-made bool)
    (payment-amount uint)
  )
  (let
    (
      (license-info (unwrap! (map-get? license-agreements { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (due-date (+ period (var-get payment-grace-period)))
      (compliance-score (if (and revenue-reported payment-made) u100 u0))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set licensing-compliance
      { license-id: license-id, period: period }
      {
        revenue-reported: revenue-reported,
        payment-made: payment-made,
        payment-amount: payment-amount,
        due-date: due-date,
        penalty-applied: false,
        compliance-score: compliance-score
      }
    )
    
    (ok compliance-score)
  )
)

;; Dispute management
(define-public (file-licensing-dispute
    (license-id uint)
    (respondent principal)
    (dispute-type (string-ascii 64))
    (description (string-ascii 256))
  )
  (let
    (
      (license-info (unwrap! (map-get? license-agreements { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
      (dispute-id (var-get next-dispute-id))
    )
    (asserts! (or (is-eq tx-sender (get licensor license-info))
                  (is-eq tx-sender (get licensee license-info))) ERR_NOT_AUTHORIZED)
    
    (map-set licensing-disputes
      { dispute-id: dispute-id }
      {
        license-id: license-id,
        complainant: tx-sender,
        respondent: respondent,
        dispute-type: dispute-type,
        description: description,
        filing-date: block-height,
        resolution-date: none,
        arbitrator: none,
        resolution: none,
        dispute-status: u0 ;; Pending
      }
    )
    
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

;; License termination
(define-public (terminate-license
    (license-id uint)
    (termination-reason (string-ascii 128))
  )
  (let
    (
      (license-info (unwrap! (map-get? license-agreements { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get licensor license-info))
                  (is-eq tx-sender (get licensee license-info))
                  (is-authorized tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get license-status license-info) LICENSE_ACTIVE) ERR_INVALID_TERMS)
    
    (map-set license-agreements
      { license-id: license-id }
      (merge license-info { license-status: LICENSE_TERMINATED })
    )
    
    (ok license-id)
  )
)

;; Read-only functions
(define-read-only (get-license-agreement (license-id uint))
  (map-get? license-agreements { license-id: license-id })
)

(define-read-only (get-royalty-distribution (distribution-id uint))
  (map-get? royalty-distributions { distribution-id: distribution-id })
)

(define-read-only (get-revenue-report (report-id uint))
  (map-get? revenue-reports { report-id: report-id })
)

(define-read-only (get-patent-stakeholders (patent-id uint))
  (map-get? patent-stakeholders { patent-id: patent-id })
)

(define-read-only (get-compliance-status (license-id uint) (period uint))
  (map-get? licensing-compliance { license-id: license-id, period: period })
)

(define-read-only (get-dispute-info (dispute-id uint))
  (map-get? licensing-disputes { dispute-id: dispute-id })
)

(define-read-only (calculate-royalty-estimate (net-sales uint) (royalty-rate uint))
  (/ (* net-sales royalty-rate) u10000)
)

(define-read-only (get-contract-stats)
  {
    total-licenses: (- (var-get next-license-id) u1),
    total-distributions: (- (var-get next-distribution-id) u1),
    total-reports: (- (var-get next-report-id) u1),
    total-disputes: (- (var-get next-dispute-id) u1),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

;; Admin functions
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_PERCENTAGE) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok new-rate)
  )
)

(define-public (set-royalty-rate-limits (min-rate uint) (max-rate uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (< min-rate max-rate) ERR_INVALID_TERMS)
    (asserts! (<= max-rate u10000) ERR_INVALID_PERCENTAGE)
    (var-set minimum-royalty-rate min-rate)
    (var-set maximum-royalty-rate max-rate)
    (ok { min: min-rate, max: max-rate })
  )
)

(define-public (suspend-license (license-id uint))
  (let
    (
      (license-info (unwrap! (map-get? license-agreements { license-id: license-id }) ERR_LICENSE_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set license-agreements
      { license-id: license-id }
      (merge license-info { license-status: LICENSE_SUSPENDED })
    )
    
    (ok license-id)
  )
)

(define-public (verify-revenue-report (report-id uint) (verified bool))
  (let
    (
      (report-info (unwrap! (map-get? revenue-reports { report-id: report-id }) ERR_LICENSE_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set revenue-reports
      { report-id: report-id }
      (merge report-info { verified: verified })
    )
    
    (ok report-id)
  )
)


;; title: licensing-royalty-distributor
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


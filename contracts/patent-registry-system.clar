;; Patent Registry System Contract
;; Manages patent applications, prior art verification, and ownership tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PATENT_EXISTS (err u101))
(define-constant ERR_PATENT_NOT_FOUND (err u102))
(define-constant ERR_INVALID_DATA (err u103))
(define-constant ERR_PRIOR_ART_EXISTS (err u104))
(define-constant ERR_PATENT_EXPIRED (err u105))
(define-constant ERR_TRANSFER_FAILED (err u106))
(define-constant ERR_INVALID_STATUS (err u107))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u108))

;; Patent status constants
(define-constant STATUS_PENDING u0)
(define-constant STATUS_APPROVED u1)
(define-constant STATUS_REJECTED u2)
(define-constant STATUS_EXPIRED u3)
(define-constant STATUS_PUBLIC_DOMAIN u4)

;; Data structures
(define-map patents
  { patent-id: uint }
  {
    title: (string-ascii 128),
    description: (string-ascii 512),
    inventor: principal,
    assignee: principal,
    filing-date: uint,
    grant-date: uint,
    expiration-date: uint,
    patent-status: uint,
    patent-class: (string-ascii 32),
    country-code: (string-ascii 3),
    licensing-available: bool,
    prior-art-verified: bool
  }
)

(define-map patent-ownership
  { patent-id: uint }
  {
    owner: principal,
    ownership-percentage: uint,
    transfer-date: uint,
    transfer-value: uint
  }
)

(define-map prior-art-database
  { art-hash: (buff 32) }
  {
    title: (string-ascii 128),
    publication-date: uint,
    author: principal,
    patent-id: (optional uint),
    verified: bool,
    similarity-score: uint
  }
)

(define-map patent-applications
  { application-id: uint }
  {
    applicant: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    filing-date: uint,
    examination-status: uint,
    examiner: (optional principal),
    fees-paid: uint,
    priority-claim: (optional uint)
  }
)

(define-map licensing-terms
  { patent-id: uint }
  {
    exclusive: bool,
    royalty-rate: uint,
    minimum-payment: uint,
    territory: (string-ascii 64),
    field-of-use: (string-ascii 128),
    duration: uint
  }
)

(define-map patent-citations
  { citing-patent: uint, cited-patent: uint }
  {
    citation-type: (string-ascii 32),
    relevance-score: uint,
    examiner-added: bool
  }
)

;; Data variables
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var next-patent-id uint u1)
(define-data-var next-application-id uint u1)
(define-data-var registration-fee uint u1000000) ;; 1 token
(define-data-var examination-fee uint u2000000) ;; 2 tokens
(define-data-var patent-term uint u1051200) ;; ~20 years in blocks
(define-data-var maintenance-fee uint u500000) ;; 0.5 tokens

;; Helper functions
(define-private (is-authorized (user principal))
  (or 
    (is-eq user (var-get contract-admin))
    (is-eq user CONTRACT_OWNER)
  )
)

(define-private (calculate-art-hash (title (string-ascii 128)) (description (string-ascii 512)))
  (keccak256 (unwrap-panic (to-consensus-buff? (+ (len title) (len description)))))
)

;; Patent application functions
(define-public (file-patent-application
    (title (string-ascii 128))
    (description (string-ascii 512))
    (patent-class (string-ascii 32))
    (country-code (string-ascii 3))
    (priority-claim (optional uint))
  )
  (let
    (
      (application-id (var-get next-application-id))
      (art-hash (calculate-art-hash title description))
    )
    (asserts! (> (len title) u0) ERR_INVALID_DATA)
    (asserts! (> (len description) u50) ERR_INVALID_DATA)
    
    ;; Check for prior art
    (asserts! (is-none (map-get? prior-art-database { art-hash: art-hash })) ERR_PRIOR_ART_EXISTS)
    
    ;; Store application
    (map-set patent-applications
      { application-id: application-id }
      {
        applicant: tx-sender,
        title: title,
        description: description,
        filing-date: block-height,
        examination-status: STATUS_PENDING,
        examiner: none,
        fees-paid: (var-get registration-fee),
        priority-claim: priority-claim
      }
    )
    
    ;; Add to prior art database
    (map-set prior-art-database
      { art-hash: art-hash }
      {
        title: title,
        publication-date: block-height,
        author: tx-sender,
        patent-id: none,
        verified: false,
        similarity-score: u0
      }
    )
    
    (var-set next-application-id (+ application-id u1))
    (ok application-id)
  )
)

;; Patent examination and approval
(define-public (examine-application
    (application-id uint)
    (examiner principal)
    (approval-status uint)
    (examination-notes (string-ascii 256))
  )
  (let
    (
      (application (unwrap! (map-get? patent-applications { application-id: application-id }) ERR_PATENT_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get examination-status application) STATUS_PENDING) ERR_INVALID_STATUS)
    (asserts! (or (is-eq approval-status STATUS_APPROVED) (is-eq approval-status STATUS_REJECTED)) ERR_INVALID_STATUS)
    
    ;; Update application status
    (map-set patent-applications
      { application-id: application-id }
      (merge application { 
        examination-status: approval-status, 
        examiner: (some examiner)
      })
    )
    
    ;; If approved, create patent
    (if (is-eq approval-status STATUS_APPROVED)
      (grant-patent application-id)
      (ok application-id)
    )
  )
)

;; Grant patent after approval
(define-private (grant-patent (application-id uint))
  (let
    (
      (application (unwrap! (map-get? patent-applications { application-id: application-id }) ERR_PATENT_NOT_FOUND))
      (patent-id (var-get next-patent-id))
      (grant-date block-height)
      (expiration-date (+ grant-date (var-get patent-term)))
    )
    ;; Create patent record
    (map-set patents
      { patent-id: patent-id }
      {
        title: (get title application),
        description: (get description application),
        inventor: (get applicant application),
        assignee: (get applicant application),
        filing-date: (get filing-date application),
        grant-date: grant-date,
        expiration-date: expiration-date,
        patent-status: STATUS_APPROVED,
        patent-class: "",
        country-code: "",
        licensing-available: true,
        prior-art-verified: true
      }
    )
    
    ;; Set initial ownership
    (map-set patent-ownership
      { patent-id: patent-id }
      {
        owner: (get applicant application),
        ownership-percentage: u100,
        transfer-date: grant-date,
        transfer-value: u0
      }
    )
    
    ;; Update prior art database
    (let
      (
        (art-hash (calculate-art-hash (get title application) (get description application)))
      )
      (map-set prior-art-database
        { art-hash: art-hash }
        {
          title: (get title application),
          publication-date: (get filing-date application),
          author: (get applicant application),
          patent-id: (some patent-id),
          verified: true,
          similarity-score: u100
        }
      )
    )
    
    (var-set next-patent-id (+ patent-id u1))
    (ok patent-id)
  )
)

;; Patent transfer functions
(define-public (transfer-patent
    (patent-id uint)
    (new-owner principal)
    (transfer-value uint)
  )
  (let
    (
      (patent-info (unwrap! (map-get? patents { patent-id: patent-id }) ERR_PATENT_NOT_FOUND))
      (ownership-info (unwrap! (map-get? patent-ownership { patent-id: patent-id }) ERR_PATENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner ownership-info)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get patent-status patent-info) STATUS_APPROVED) ERR_INVALID_STATUS)
    (asserts! (< block-height (get expiration-date patent-info)) ERR_PATENT_EXPIRED)
    
    ;; Update ownership
    (map-set patent-ownership
      { patent-id: patent-id }
      {
        owner: new-owner,
        ownership-percentage: u100,
        transfer-date: block-height,
        transfer-value: transfer-value
      }
    )
    
    ;; Update patent assignee
    (map-set patents
      { patent-id: patent-id }
      (merge patent-info { assignee: new-owner })
    )
    
    (ok patent-id)
  )
)

;; Set licensing terms
(define-public (set-licensing-terms
    (patent-id uint)
    (exclusive bool)
    (royalty-rate uint)
    (minimum-payment uint)
    (territory (string-ascii 64))
    (field-of-use (string-ascii 128))
    (duration uint)
  )
  (let
    (
      (patent-info (unwrap! (map-get? patents { patent-id: patent-id }) ERR_PATENT_NOT_FOUND))
      (ownership-info (unwrap! (map-get? patent-ownership { patent-id: patent-id }) ERR_PATENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner ownership-info)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get patent-status patent-info) STATUS_APPROVED) ERR_INVALID_STATUS)
    (asserts! (<= royalty-rate u10000) ERR_INVALID_DATA) ;; Max 100% royalty
    
    (map-set licensing-terms
      { patent-id: patent-id }
      {
        exclusive: exclusive,
        royalty-rate: royalty-rate,
        minimum-payment: minimum-payment,
        territory: territory,
        field-of-use: field-of-use,
        duration: duration
      }
    )
    
    ;; Mark patent as available for licensing
    (map-set patents
      { patent-id: patent-id }
      (merge patent-info { licensing-available: true })
    )
    
    (ok patent-id)
  )
)

;; Prior art verification
(define-public (verify-prior-art
    (art-hash (buff 32))
    (similarity-score uint)
    (verifier principal)
  )
  (let
    (
      (art-info (unwrap! (map-get? prior-art-database { art-hash: art-hash }) ERR_PATENT_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= similarity-score u100) ERR_INVALID_DATA)
    
    (map-set prior-art-database
      { art-hash: art-hash }
      (merge art-info { 
        verified: true, 
        similarity-score: similarity-score 
      })
    )
    
    (ok art-hash)
  )
)

;; Add patent citation
(define-public (add-patent-citation
    (citing-patent uint)
    (cited-patent uint)
    (citation-type (string-ascii 32))
    (relevance-score uint)
    (examiner-added bool)
  )
  (let
    (
      (citing-info (unwrap! (map-get? patents { patent-id: citing-patent }) ERR_PATENT_NOT_FOUND))
      (cited-info (unwrap! (map-get? patents { patent-id: cited-patent }) ERR_PATENT_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= relevance-score u100) ERR_INVALID_DATA)
    (asserts! (not (is-eq citing-patent cited-patent)) ERR_INVALID_DATA)
    
    (map-set patent-citations
      { citing-patent: citing-patent, cited-patent: cited-patent }
      {
        citation-type: citation-type,
        relevance-score: relevance-score,
        examiner-added: examiner-added
      }
    )
    
    (ok { citing: citing-patent, cited: cited-patent })
  )
)

;; Maintenance and renewal
(define-public (pay-maintenance-fee (patent-id uint))
  (let
    (
      (patent-info (unwrap! (map-get? patents { patent-id: patent-id }) ERR_PATENT_NOT_FOUND))
      (ownership-info (unwrap! (map-get? patent-ownership { patent-id: patent-id }) ERR_PATENT_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner ownership-info)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get patent-status patent-info) STATUS_APPROVED) ERR_INVALID_STATUS)
    (asserts! (< block-height (get expiration-date patent-info)) ERR_PATENT_EXPIRED)
    
    ;; Payment would be handled by separate token contract
    ;; For now, just mark as paid
    (ok (var-get maintenance-fee))
  )
)

;; Read-only functions
(define-read-only (get-patent-info (patent-id uint))
  (map-get? patents { patent-id: patent-id })
)

(define-read-only (get-patent-ownership (patent-id uint))
  (map-get? patent-ownership { patent-id: patent-id })
)

(define-read-only (get-application-info (application-id uint))
  (map-get? patent-applications { application-id: application-id })
)

(define-read-only (get-prior-art-info (art-hash (buff 32)))
  (map-get? prior-art-database { art-hash: art-hash })
)

(define-read-only (get-licensing-terms (patent-id uint))
  (map-get? licensing-terms { patent-id: patent-id })
)

(define-read-only (get-patent-citation (citing-patent uint) (cited-patent uint))
  (map-get? patent-citations { citing-patent: citing-patent, cited-patent: cited-patent })
)

(define-read-only (search-patents-by-class (patent-class (string-ascii 32)))
  ;; This would return a list of patents matching the class
  ;; For simplicity, returning current patent count
  (var-get next-patent-id)
)

(define-read-only (get-contract-stats)
  {
    total-patents: (- (var-get next-patent-id) u1),
    total-applications: (- (var-get next-application-id) u1),
    registration-fee: (var-get registration-fee),
    examination-fee: (var-get examination-fee),
    patent-term: (var-get patent-term)
  }
)

;; Admin functions
(define-public (set-registration-fee (new-fee uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (var-set registration-fee new-fee)
    (ok new-fee)
  )
)

(define-public (set-patent-term (new-term uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> new-term u0) ERR_INVALID_DATA)
    (var-set patent-term new-term)
    (ok new-term)
  )
)

(define-public (expire-patent (patent-id uint))
  (let
    (
      (patent-info (unwrap! (map-get? patents { patent-id: patent-id }) ERR_PATENT_NOT_FOUND))
    )
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (>= block-height (get expiration-date patent-info)) ERR_INVALID_STATUS)
    
    (map-set patents
      { patent-id: patent-id }
      (merge patent-info { patent-status: STATUS_EXPIRED })
    )
    
    (ok patent-id)
  )
)


;; title: patent-registry-system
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


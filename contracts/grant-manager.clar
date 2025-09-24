;; Educational Grant Administration Contract
;; Funding distribution system with application processing, award management, compliance monitoring, and outcome reporting

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-deadline-passed (err u105))
(define-constant err-already-awarded (err u106))

;; Data Maps
(define-map grant-programs
  { program-id: uint }
  {
    program-name: (string-ascii 200),
    funding-agency: (string-ascii 100),
    total-budget: uint,
    allocated-funds: uint,
    application-deadline: uint,
    award-date: uint,
    program-type: (string-ascii 50),
    eligibility-criteria: (string-ascii 500),
    status: (string-ascii 20)
  }
)

(define-map applications
  { application-id: uint }
  {
    program-id: uint,
    applicant: principal,
    organization-name: (string-ascii 200),
    project-title: (string-ascii 300),
    requested-amount: uint,
    project-duration: uint,
    submission-date: uint,
    review-score: uint,
    reviewer-notes: (string-ascii 1000),
    status: (string-ascii 20)
  }
)

(define-map awards
  { award-id: uint }
  {
    application-id: uint,
    program-id: uint,
    recipient: principal,
    awarded-amount: uint,
    award-date: uint,
    project-start: uint,
    project-end: uint,
    disbursement-schedule: (string-ascii 200),
    compliance-status: (string-ascii 20)
  }
)

(define-map disbursements
  { award-id: uint, disbursement-id: uint }
  {
    amount: uint,
    disbursement-date: uint,
    milestone: (string-ascii 200),
    approval-status: (string-ascii 20),
    approved-by: principal
  }
)

(define-map compliance-reports
  { award-id: uint, report-id: uint }
  {
    reporting-period: (string-ascii 50),
    expenditure-amount: uint,
    project-progress: uint,
    outcomes-achieved: (string-ascii 1000),
    next-milestone: (string-ascii 300),
    submitted-by: principal,
    submission-date: uint,
    review-status: (string-ascii 20)
  }
)

(define-map reviewers
  { reviewer: principal }
  {
    name: (string-ascii 100),
    expertise-area: (string-ascii 100),
    institution: (string-ascii 200),
    certification-date: uint,
    total-reviews: uint,
    active-status: bool
  }
)

;; Data Variables
(define-data-var next-program-id uint u1)
(define-data-var next-application-id uint u1)
(define-data-var next-award-id uint u1)
(define-data-var next-disbursement-id uint u1)
(define-data-var next-report-id uint u1)
(define-data-var total-programs uint u0)
(define-data-var total-applications uint u0)
(define-data-var total-awards uint u0)
(define-data-var system-balance uint u0)

;; Grant Program Management Functions
(define-public (create-grant-program (program-name (string-ascii 200)) (funding-agency (string-ascii 100))
                                    (total-budget uint) (application-deadline uint)
                                    (program-type (string-ascii 50)) (eligibility-criteria (string-ascii 500)))
  (let ((program-id (var-get next-program-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> total-budget u0) err-invalid-data)
    (asserts! (> application-deadline stacks-block-height) err-invalid-data)
    
    (map-set grant-programs
      { program-id: program-id }
      {
        program-name: program-name,
        funding-agency: funding-agency,
        total-budget: total-budget,
        allocated-funds: u0,
        application-deadline: application-deadline,
        award-date: (+ application-deadline u5000),
        program-type: program-type,
        eligibility-criteria: eligibility-criteria,
        status: "open"
      }
    )
    
    (var-set next-program-id (+ program-id u1))
    (var-set total-programs (+ (var-get total-programs) u1))
    (ok program-id)
  )
)

(define-public (fund-program (program-id uint) (funding-amount uint))
  (let ((program-data (unwrap! (map-get? grant-programs { program-id: program-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> funding-amount u0) err-invalid-data)
    (asserts! (<= funding-amount (get total-budget program-data)) err-insufficient-funds)
    
    (var-set system-balance (+ (var-get system-balance) funding-amount))
    (ok funding-amount)
  )
)

;; Application Processing Functions
(define-public (submit-application (program-id uint) (organization-name (string-ascii 200))
                                  (project-title (string-ascii 300)) (requested-amount uint)
                                  (project-duration uint))
  (let ((application-id (var-get next-application-id))
        (program-data (unwrap! (map-get? grant-programs { program-id: program-id }) err-not-found)))
    (asserts! (is-eq (get status program-data) "open") err-invalid-data)
    (asserts! (< stacks-block-height (get application-deadline program-data)) err-deadline-passed)
    (asserts! (> requested-amount u0) err-invalid-data)
    (asserts! (<= requested-amount (get total-budget program-data)) err-insufficient-funds)
    
    (map-set applications
      { application-id: application-id }
      {
        program-id: program-id,
        applicant: tx-sender,
        organization-name: organization-name,
        project-title: project-title,
        requested-amount: requested-amount,
        project-duration: project-duration,
        submission-date: stacks-block-height,
        review-score: u0,
        reviewer-notes: "",
        status: "submitted"
      }
    )
    
    (var-set next-application-id (+ application-id u1))
    (var-set total-applications (+ (var-get total-applications) u1))
    (ok application-id)
  )
)

(define-public (review-application (application-id uint) (score uint) (notes (string-ascii 1000)))
  (let ((application-data (unwrap! (map-get? applications { application-id: application-id }) err-not-found)))
    (asserts! (or (is-eq tx-sender contract-owner)
                  (default-to false (get active-status (map-get? reviewers { reviewer: tx-sender })))) err-unauthorized)
    (asserts! (is-eq (get status application-data) "submitted") err-invalid-data)
    (asserts! (<= score u100) err-invalid-data)
    
    (map-set applications
      { application-id: application-id }
      (merge application-data {
        review-score: score,
        reviewer-notes: notes,
        status: "reviewed"
      })
    )
    
    ;; Update reviewer stats
    (let ((reviewer-data (default-to 
            { name: "", expertise-area: "", institution: "", certification-date: u0, total-reviews: u0, active-status: false }
            (map-get? reviewers { reviewer: tx-sender }))))
      (if (get active-status reviewer-data)
        (map-set reviewers
          { reviewer: tx-sender }
          (merge reviewer-data { total-reviews: (+ (get total-reviews reviewer-data) u1) })
        )
        true
      )
    )
    
    (ok true)
  )
)

;; Award Management Functions
(define-public (award-grant (application-id uint) (awarded-amount uint) (project-start uint) (project-end uint))
  (let ((application-data (unwrap! (map-get? applications { application-id: application-id }) err-not-found))
        (program-data (unwrap! (map-get? grant-programs { program-id: (get program-id application-data) }) err-not-found))
        (award-id (var-get next-award-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status application-data) "reviewed") err-invalid-data)
    (asserts! (> awarded-amount u0) err-invalid-data)
    (asserts! (<= awarded-amount (get requested-amount application-data)) err-insufficient-funds)
    (asserts! (>= (var-get system-balance) awarded-amount) err-insufficient-funds)
    (asserts! (> project-end project-start) err-invalid-data)
    
    (map-set awards
      { award-id: award-id }
      {
        application-id: application-id,
        program-id: (get program-id application-data),
        recipient: (get applicant application-data),
        awarded-amount: awarded-amount,
        award-date: stacks-block-height,
        project-start: project-start,
        project-end: project-end,
        disbursement-schedule: "quarterly",
        compliance-status: "pending"
      }
    )
    
    (map-set applications
      { application-id: application-id }
      (merge application-data { status: "awarded" })
    )
    
    ;; Update program allocated funds
    (map-set grant-programs
      { program-id: (get program-id application-data) }
      (merge program-data {
        allocated-funds: (+ (get allocated-funds program-data) awarded-amount)
      })
    )
    
    (var-set next-award-id (+ award-id u1))
    (var-set total-awards (+ (var-get total-awards) u1))
    (ok award-id)
  )
)

;; Disbursement Functions
(define-public (process-disbursement (award-id uint) (amount uint) (milestone (string-ascii 200)))
  (let ((award-data (unwrap! (map-get? awards { award-id: award-id }) err-not-found))
        (disbursement-id (var-get next-disbursement-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-data)
    (asserts! (<= amount (get awarded-amount award-data)) err-insufficient-funds)
    (asserts! (>= (var-get system-balance) amount) err-insufficient-funds)
    
    (map-set disbursements
      { award-id: award-id, disbursement-id: disbursement-id }
      {
        amount: amount,
        disbursement-date: stacks-block-height,
        milestone: milestone,
        approval-status: "approved",
        approved-by: tx-sender
      }
    )
    
    (var-set system-balance (- (var-get system-balance) amount))
    (var-set next-disbursement-id (+ disbursement-id u1))
    (ok disbursement-id)
  )
)

;; Compliance and Reporting Functions
(define-public (submit-compliance-report (award-id uint) (reporting-period (string-ascii 50))
                                        (expenditure-amount uint) (project-progress uint)
                                        (outcomes-achieved (string-ascii 1000)) (next-milestone (string-ascii 300)))
  (let ((award-data (unwrap! (map-get? awards { award-id: award-id }) err-not-found))
        (report-id (var-get next-report-id)))
    (asserts! (is-eq tx-sender (get recipient award-data)) err-unauthorized)
    (asserts! (<= project-progress u100) err-invalid-data)
    
    (map-set compliance-reports
      { award-id: award-id, report-id: report-id }
      {
        reporting-period: reporting-period,
        expenditure-amount: expenditure-amount,
        project-progress: project-progress,
        outcomes-achieved: outcomes-achieved,
        next-milestone: next-milestone,
        submitted-by: tx-sender,
        submission-date: stacks-block-height,
        review-status: "submitted"
      }
    )
    
    (var-set next-report-id (+ report-id u1))
    (ok report-id)
  )
)

(define-public (register-reviewer (reviewer principal) (name (string-ascii 100))
                                 (expertise-area (string-ascii 100)) (institution (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set reviewers
      { reviewer: reviewer }
      {
        name: name,
        expertise-area: expertise-area,
        institution: institution,
        certification-date: stacks-block-height,
        total-reviews: u0,
        active-status: true
      }
    )
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-grant-program (program-id uint))
  (map-get? grant-programs { program-id: program-id })
)

(define-read-only (get-application (application-id uint))
  (map-get? applications { application-id: application-id })
)

(define-read-only (get-award (award-id uint))
  (map-get? awards { award-id: award-id })
)

(define-read-only (get-disbursement (award-id uint) (disbursement-id uint))
  (map-get? disbursements { award-id: award-id, disbursement-id: disbursement-id })
)

(define-read-only (get-compliance-report (award-id uint) (report-id uint))
  (map-get? compliance-reports { award-id: award-id, report-id: report-id })
)

(define-read-only (get-reviewer (reviewer principal))
  (map-get? reviewers { reviewer: reviewer })
)

(define-read-only (get-system-stats)
  {
    total-programs: (var-get total-programs),
    total-applications: (var-get total-applications),
    total-awards: (var-get total-awards),
    system-balance: (var-get system-balance)
  }
)

(define-read-only (check-program-eligibility (program-id uint))
  (let ((program-data (unwrap! (map-get? grant-programs { program-id: program-id }) err-not-found)))
    (ok (and (is-eq (get status program-data) "open")
             (< stacks-block-height (get application-deadline program-data))))
  )
)


;; title: grant-manager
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


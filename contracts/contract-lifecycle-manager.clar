;; Contract Lifecycle Manager Contract
;; Manage legal contract lifecycles and document workflows
;; Track contract terms, coordinate reviews and approvals, ensure compliance, and automate contract administration

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u300))
(define-constant ERR-CONTRACT-NOT-FOUND (err u301))
(define-constant ERR-INVALID-STATUS (err u302))
(define-constant ERR-ALREADY-APPROVED (err u303))
(define-constant ERR-NOT-READY-FOR-APPROVAL (err u304))
(define-constant ERR-AMENDMENT-NOT-FOUND (err u305))
(define-constant ERR-INVALID-PARTY (err u306))

;; Data Variables
(define-data-var contract-id-counter uint u0)
(define-data-var amendment-id-counter uint u0)
(define-data-var review-id-counter uint u0)

;; Data Maps
(define-map contracts
  { contract-id: uint }
  {
    title: (string-ascii 200),
    contract-type: (string-ascii 100),
    parties: (list 10 principal),
    creator: principal,
    creation-date: uint,
    effective-date: uint,
    expiration-date: uint,
    status: (string-ascii 50),
    document-hash: (string-ascii 64),
    terms-summary: (string-ascii 500),
    jurisdiction: (string-ascii 100),
    governing-law: (string-ascii 100),
    is-template: bool,
    requires-signatures: bool,
    auto-renewal: bool,
    renewal-period: uint,
    last-updated: uint
  }
)

(define-map contract-parties
  { contract-id: uint, party: principal }
  {
    role: (string-ascii 100),
    signature-required: bool,
    signed: bool,
    sign-date: (optional uint),
    authorized-by: principal
  }
)

(define-map contract-amendments
  { amendment-id: uint }
  {
    contract-id: uint,
    amendment-type: (string-ascii 100),
    description: (string-ascii 500),
    proposed-by: principal,
    proposal-date: uint,
    effective-date: (optional uint),
    status: (string-ascii 50),
    document-hash: (string-ascii 64),
    approvals-required: uint,
    approvals-received: uint
  }
)

(define-map amendment-approvals
  { amendment-id: uint, approver: principal }
  {
    approved: bool,
    approval-date: uint,
    comments: (string-ascii 300)
  }
)

(define-map contract-reviews
  { review-id: uint }
  {
    contract-id: uint,
    review-type: (string-ascii 50),
    scheduled-date: uint,
    completed-date: (optional uint),
    reviewer: principal,
    status: (string-ascii 50),
    findings: (string-ascii 500),
    recommendations: (string-ascii 500),
    compliance-status: bool
  }
)

(define-map contract-milestones
  { contract-id: uint, milestone-id: uint }
  {
    title: (string-ascii 200),
    description: (string-ascii 300),
    due-date: uint,
    responsible-party: principal,
    status: (string-ascii 50),
    completion-date: (optional uint),
    deliverables: (string-ascii 300)
  }
)

(define-map authorized-managers
  { manager: principal }
  { is-authorized: bool }
)

;; Private Functions
(define-private (is-authorized-manager (manager principal))
  (or (is-eq manager CONTRACT-OWNER)
      (default-to false (get is-authorized (map-get? authorized-managers { manager: manager }))))
)

(define-private (increment-contract-id)
  (let ((current-id (var-get contract-id-counter)))
    (var-set contract-id-counter (+ current-id u1))
    current-id
  )
)

(define-private (increment-amendment-id)
  (let ((current-id (var-get amendment-id-counter)))
    (var-set amendment-id-counter (+ current-id u1))
    current-id
  )
)

(define-private (increment-review-id)
  (let ((current-id (var-get review-id-counter)))
    (var-set review-id-counter (+ current-id u1))
    current-id
  )
)

(define-private (is-contract-party (contract-id uint) (party principal))
  (is-some (map-get? contract-parties { contract-id: contract-id, party: party }))
)

(define-private (validate-contract-status (status (string-ascii 50)))
  (or (is-eq status "draft")
      (is-eq status "review")
      (is-eq status "approved")
      (is-eq status "executed")
      (is-eq status "active")
      (is-eq status "completed")
      (is-eq status "terminated")
      (is-eq status "suspended"))
)

;; Public Functions

;; Create a new legal contract
(define-public (create-contract
    (title (string-ascii 200))
    (contract-type (string-ascii 100))
    (parties (list 10 principal))
    (effective-date uint)
    (expiration-date uint)
    (document-hash (string-ascii 64))
    (terms-summary (string-ascii 500))
    (jurisdiction (string-ascii 100))
    (governing-law (string-ascii 100))
  )
  (let ((new-contract-id (increment-contract-id)))
    (asserts! (is-authorized-manager tx-sender) ERR-NOT-AUTHORIZED)
    (map-set contracts
      { contract-id: new-contract-id }
      {
        title: title,
        contract-type: contract-type,
        parties: parties,
        creator: tx-sender,
        creation-date: stacks-block-height,
        effective-date: effective-date,
        expiration-date: expiration-date,
        status: "draft",
        document-hash: document-hash,
        terms-summary: terms-summary,
        jurisdiction: jurisdiction,
        governing-law: governing-law,
        is-template: false,
        requires-signatures: true,
        auto-renewal: false,
        renewal-period: u0,
        last-updated: stacks-block-height
      }
    )
    ;; Add parties to contract-parties map
    (fold add-party-to-contract parties { contract-id: new-contract-id, success: true })
    (ok new-contract-id)
  )
)

;; Helper function to add parties to contract
(define-private (add-party-to-contract (party principal) (data { contract-id: uint, success: bool }))
  (begin
    (map-set contract-parties
      { contract-id: (get contract-id data), party: party }
      {
        role: "party",
        signature-required: true,
        signed: false,
        sign-date: none,
        authorized-by: tx-sender
      }
    )
    data
  )
)

;; Update contract status
(define-public (update-contract-status (contract-id uint) (new-status (string-ascii 50)))
  (match (map-get? contracts { contract-id: contract-id })
    contract-data
    (begin
      (asserts! (or (is-authorized-manager tx-sender)
                    (is-contract-party contract-id tx-sender)) ERR-NOT-AUTHORIZED)
      (asserts! (validate-contract-status new-status) ERR-INVALID-STATUS)
      (map-set contracts
        { contract-id: contract-id }
        (merge contract-data {
          status: new-status,
          last-updated: stacks-block-height
        })
      )
      (ok true)
    )
    ERR-CONTRACT-NOT-FOUND
  )
)

;; Add contract amendment
(define-public (add-contract-amendment
    (contract-id uint)
    (amendment-type (string-ascii 100))
    (description (string-ascii 500))
    (document-hash (string-ascii 64))
    (approvals-required uint)
  )
  (let ((amendment-id (increment-amendment-id)))
    (asserts! (is-some (map-get? contracts { contract-id: contract-id })) ERR-CONTRACT-NOT-FOUND)
    (asserts! (or (is-authorized-manager tx-sender)
                  (is-contract-party contract-id tx-sender)) ERR-NOT-AUTHORIZED)
    (map-set contract-amendments
      { amendment-id: amendment-id }
      {
        contract-id: contract-id,
        amendment-type: amendment-type,
        description: description,
        proposed-by: tx-sender,
        proposal-date: stacks-block-height,
        effective-date: none,
        status: "proposed",
        document-hash: document-hash,
        approvals-required: approvals-required,
        approvals-received: u0
      }
    )
    (ok amendment-id)
  )
)

;; Approve contract amendment
(define-public (approve-amendment (amendment-id uint) (comments (string-ascii 300)))
  (match (map-get? contract-amendments { amendment-id: amendment-id })
    amendment-data
    (let (
      (contract-id (get contract-id amendment-data))
      (current-approvals (get approvals-received amendment-data))
      (required-approvals (get approvals-required amendment-data))
    )
      (asserts! (or (is-authorized-manager tx-sender)
                    (is-contract-party contract-id tx-sender)) ERR-NOT-AUTHORIZED)
      (asserts! (is-none (map-get? amendment-approvals { amendment-id: amendment-id, approver: tx-sender }))
                ERR-ALREADY-APPROVED)
      
      ;; Record the approval
      (map-set amendment-approvals
        { amendment-id: amendment-id, approver: tx-sender }
        {
          approved: true,
          approval-date: stacks-block-height,
          comments: comments
        }
      )
      
      ;; Update amendment with new approval count
      (let ((new-approval-count (+ current-approvals u1)))
        (map-set contract-amendments
          { amendment-id: amendment-id }
          (merge amendment-data {
            approvals-received: new-approval-count,
            status: (if (>= new-approval-count required-approvals) "approved" "pending"),
            effective-date: (if (>= new-approval-count required-approvals) 
                               (some stacks-block-height) 
                               (get effective-date amendment-data))
          })
        )
        (ok new-approval-count)
      )
    )
    ERR-AMENDMENT-NOT-FOUND
  )
)

;; Schedule contract review
(define-public (schedule-review
    (contract-id uint)
    (review-type (string-ascii 50))
    (scheduled-date uint)
    (reviewer principal)
  )
  (let ((review-id (increment-review-id)))
    (asserts! (is-some (map-get? contracts { contract-id: contract-id })) ERR-CONTRACT-NOT-FOUND)
    (asserts! (is-authorized-manager tx-sender) ERR-NOT-AUTHORIZED)
    (map-set contract-reviews
      { review-id: review-id }
      {
        contract-id: contract-id,
        review-type: review-type,
        scheduled-date: scheduled-date,
        completed-date: none,
        reviewer: reviewer,
        status: "scheduled",
        findings: "",
        recommendations: "",
        compliance-status: true
      }
    )
    (ok review-id)
  )
)

;; Complete contract review
(define-public (complete-review
    (review-id uint)
    (findings (string-ascii 500))
    (recommendations (string-ascii 500))
    (compliance-status bool)
  )
  (match (map-get? contract-reviews { review-id: review-id })
    review-data
    (begin
      (asserts! (is-eq tx-sender (get reviewer review-data)) ERR-NOT-AUTHORIZED)
      (map-set contract-reviews
        { review-id: review-id }
        (merge review-data {
          completed-date: (some stacks-block-height),
          status: "completed",
          findings: findings,
          recommendations: recommendations,
          compliance-status: compliance-status
        })
      )
      (ok true)
    )
    ERR-CONTRACT-NOT-FOUND
  )
)

;; Authorize contract manager
(define-public (authorize-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set authorized-managers
      { manager: manager }
      { is-authorized: true }
    )
    (ok true)
  )
)

;; Read-only functions

;; Get contract details
(define-read-only (get-contract-details (contract-id uint))
  (map-get? contracts { contract-id: contract-id })
)

;; Get contract party information
(define-read-only (get-contract-party (contract-id uint) (party principal))
  (map-get? contract-parties { contract-id: contract-id, party: party })
)

;; Get amendment details
(define-read-only (get-amendment-details (amendment-id uint))
  (map-get? contract-amendments { amendment-id: amendment-id })
)

;; Get review details
(define-read-only (get-review-details (review-id uint))
  (map-get? contract-reviews { review-id: review-id })
)

;; Get amendment approval
(define-read-only (get-amendment-approval (amendment-id uint) (approver principal))
  (map-get? amendment-approvals { amendment-id: amendment-id, approver: approver })
)

;; Get contract counters
(define-read-only (get-contract-counter)
  (var-get contract-id-counter)
)

(define-read-only (get-amendment-counter)
  (var-get amendment-id-counter)
)

(define-read-only (get-review-counter)
  (var-get review-id-counter)
)

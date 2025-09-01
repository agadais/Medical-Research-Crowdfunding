;; Medical Research Crowdfunding Smart Contract
;; Enables transparent funding for specific health research projects

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROJECT_NOT_FOUND (err u101))
(define-constant ERR_PROJECT_ENDED (err u102))
(define-constant ERR_PROJECT_NOT_FUNDED (err u103))
(define-constant ERR_ALREADY_REFUNDED (err u104))
(define-constant ERR_INSUFFICIENT_FUNDS (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_PROJECT_ACTIVE (err u107))
(define-constant ERR_INVALID_DURATION (err u108))

;; Data Variables
(define-data-var project-counter uint u0)

;; Project status enumeration
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_FUNDED u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)

;; Data Maps
(define-map projects 
  uint 
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    researcher: principal,
    funding-goal: uint,
    current-funding: uint,
    end-block: uint,
    status: uint,
    institution: (string-ascii 100),
    research-category: (string-ascii 50)
  }
)

(define-map contributions 
  {project-id: uint, contributor: principal}
  {amount: uint, refunded: bool}
)

(define-map contributor-projects
  principal
  (list 50 uint)
)

(define-map project-milestones
  {project-id: uint, milestone-id: uint}
  {
    description: (string-ascii 200),
    target-amount: uint,
    completed: bool,
    completion-block: (optional uint)
  }
)

(define-map milestone-counter uint uint)

;; Public Functions

;; Create a new research project
(define-public (create-project 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (funding-goal uint)
  (duration-blocks uint)
  (institution (string-ascii 100))
  (research-category (string-ascii 50))
)
  (let 
    (
      (project-id (+ (var-get project-counter) u1))
      (end-block (+ block-height duration-blocks))
    )
    (asserts! (> funding-goal u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration-blocks u0) ERR_INVALID_DURATION)
    
    (map-set projects project-id {
      title: title,
      description: description,
      researcher: tx-sender,
      funding-goal: funding-goal,
      current-funding: u0,
      end-block: end-block,
      status: STATUS_ACTIVE,
      institution: institution,
      research-category: research-category
    })
    
    (map-set milestone-counter project-id u0)
    (var-set project-counter project-id)
    (ok project-id)
  )
)

;; Add milestone to a project
(define-public (add-milestone
  (project-id uint)
  (description (string-ascii 200))
  (target-amount uint)
)
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
      (current-milestones (default-to u0 (map-get? milestone-counter project-id)))
      (milestone-id (+ current-milestones u1))
    )
    (asserts! (is-eq (get researcher project) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> target-amount u0) ERR_INVALID_AMOUNT)
    
    (map-set project-milestones {project-id: project-id, milestone-id: milestone-id} {
      description: description,
      target-amount: target-amount,
      completed: false,
      completion-block: none
    })
    
    (map-set milestone-counter project-id milestone-id)
    (ok milestone-id)
  )
)

;; Complete a milestone
(define-public (complete-milestone
  (project-id uint)
  (milestone-id uint)
)
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
      (milestone (unwrap! (map-get? project-milestones {project-id: project-id, milestone-id: milestone-id}) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq (get researcher project) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (get completed milestone)) ERR_PROJECT_ENDED)
    
    (map-set project-milestones {project-id: project-id, milestone-id: milestone-id}
      (merge milestone {
        completed: true,
        completion-block: (some block-height)
      })
    )
    (ok true)
  )
)

;; Fund a research project
(define-public (fund-project (project-id uint) (amount uint))
  (let 
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
      (current-contribution (default-to {amount: u0, refunded: false} 
        (map-get? contributions {project-id: project-id, contributor: tx-sender})))
      (new-total-funding (+ (get current-funding project) amount))
      (contributor-list (default-to (list) (map-get? contributor-projects tx-sender)))
    )
    
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-eq (get status project) STATUS_ACTIVE) ERR_PROJECT_ENDED)
    (asserts! (<= block-height (get end-block project)) ERR_PROJECT_ENDED)
    
    ;; Transfer STX from contributor to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update project funding
    (map-set projects project-id 
      (merge project {
        current-funding: new-total-funding,
        status: (if (>= new-total-funding (get funding-goal project)) STATUS_FUNDED STATUS_ACTIVE)
      })
    )
    
    ;; Update contribution record
    (map-set contributions {project-id: project-id, contributor: tx-sender}
      {amount: (+ (get amount current-contribution) amount), refunded: false}
    )
    
    ;; Add project to contributor's list if not already present
    (if (is-none (index-of contributor-list project-id))
      (map-set contributor-projects tx-sender 
        (unwrap! (as-max-len? (append contributor-list project-id) u50) (ok true)))
      true
    )
    
    (ok true)
  )
)

;; Withdraw funds (only by researcher when project is funded)
(define-public (withdraw-funds (project-id uint) (amount uint))
  (let 
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq (get researcher project) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_FUNDED) ERR_PROJECT_NOT_FUNDED)
    (asserts! (<= amount (get current-funding project)) ERR_INSUFFICIENT_FUNDS)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    ;; Transfer funds to researcher
    (try! (as-contract (stx-transfer? amount tx-sender (get researcher project))))
    
    ;; Update project funding
    (map-set projects project-id 
      (merge project {current-funding: (- (get current-funding project) amount)})
    )
    
    (ok true)
  )
)

;; Request refund (only if project failed or cancelled)
(define-public (request-refund (project-id uint))
  (let 
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
      (contribution (unwrap! (map-get? contributions {project-id: project-id, contributor: tx-sender}) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (not (get refunded contribution)) ERR_ALREADY_REFUNDED)
    (asserts! (or 
      (and (> block-height (get end-block project)) (< (get current-funding project) (get funding-goal project)))
      (is-eq (get status project) STATUS_CANCELLED)
    ) ERR_PROJECT_ACTIVE)
    
    ;; Transfer refund to contributor
    (try! (as-contract (stx-transfer? (get amount contribution) tx-sender tx-sender)))
    
    ;; Mark as refunded
    (map-set contributions {project-id: project-id, contributor: tx-sender}
      (merge contribution {refunded: true})
    )
    
    (ok true)
  )
)

;; Cancel project (only by researcher before funding goal is reached)
(define-public (cancel-project (project-id uint))
  (let 
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq (get researcher project) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_ACTIVE) ERR_PROJECT_ENDED)
    
    (map-set projects project-id 
      (merge project {status: STATUS_CANCELLED})
    )
    (ok true)
  )
)

;; Mark project as completed (only by researcher)
(define-public (complete-project (project-id uint))
  (let 
    (
      (project (unwrap! (map-get? projects project-id) ERR_PROJECT_NOT_FOUND))
    )
    (asserts! (is-eq (get researcher project) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS_FUNDED) ERR_PROJECT_NOT_FUNDED)
    
    (map-set projects project-id 
      (merge project {status: STATUS_COMPLETED})
    )
    (ok true)
  )
)

;; Read-only functions

;; Get project details
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

;; Get contribution details
(define-read-only (get-contribution (project-id uint) (contributor principal))
  (map-get? contributions {project-id: project-id, contributor: contributor})
)

;; Get contributor's projects
(define-read-only (get-contributor-projects (contributor principal))
  (map-get? contributor-projects contributor)
)

;; Get milestone details
(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones {project-id: project-id, milestone-id: milestone-id})
)

;; Get total number of projects
(define-read-only (get-total-projects)
  (var-get project-counter)
)

;; Check if project is active and accepting funds
(define-read-only (is-project-active (project-id uint))
  (match (map-get? projects project-id)
    project (and 
      (is-eq (get status project) STATUS_ACTIVE)
      (<= block-height (get end-block project))
    )
    false
  )
)

;; Get project funding progress
(define-read-only (get-funding-progress (project-id uint))
  (match (map-get? projects project-id)
    project (some {
      current: (get current-funding project),
      goal: (get funding-goal project),
      percentage: (/ (* (get current-funding project) u100) (get funding-goal project))
    })
    none
  )
)
;; SocialGood - Decentralized Social Impact Platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-project-inactive (err u106))

;; Data Variables
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee
(define-data-var total-projects uint u0)
(define-data-var total-impact-tokens uint u0)

;; Project Status
(define-constant status-active u1)
(define-constant status-completed u2)
(define-constant status-verified u3)
(define-constant status-inactive u4)

;; Impact Categories
(define-constant category-environmental u1)
(define-constant category-education u2)
(define-constant category-healthcare u3)
(define-constant category-economic u4)

;; Data Maps
(define-map projects
  { project-id: uint }
  {
    creator: principal,
    name: (string-ascii 100),
    category: uint,
    target-amount: uint,
    raised-amount: uint,
    impact-score: uint,
    status: uint,
    created-at: uint,
    verified: bool
  }
)

(define-map project-donations
  { project-id: uint, donor: principal }
  { amount: uint, timestamp: uint }
)

(define-map impact-tokens
  { holder: principal, project-id: uint }
  { amount: uint, earned-at: uint }
)

(define-map user-reputation
  { user: principal }
  { 
    total-donated: uint,
    total-impact-tokens: uint,
    projects-supported: uint,
    reputation-score: uint
  }
)

(define-map validators
  { validator: principal }
  { 
    is-active: bool,
    validations-completed: uint,
    reputation: uint
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-donation (project-id uint) (donor principal))
  (map-get? project-donations { project-id: project-id, donor: donor })
)

(define-read-only (get-impact-tokens (holder principal) (project-id uint))
  (map-get? impact-tokens { holder: holder, project-id: project-id })
)

(define-read-only (get-user-reputation (user principal))
  (default-to 
    { total-donated: u0, total-impact-tokens: u0, projects-supported: u0, reputation-score: u0 }
    (map-get? user-reputation { user: user })
  )
)

(define-read-only (get-validator (validator principal))
  (map-get? validators { validator: validator })
)

(define-read-only (get-total-projects)
  (var-get total-projects)
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

(define-read-only (calculate-impact-tokens (donation-amount uint) (impact-score uint))
  ;; Calculate impact tokens based on donation and project impact score
  ;; Formula: (donation-amount * impact-score) / 100
  (/ (* donation-amount impact-score) u100)
)

;; Public functions

;; Create a new social impact project
(define-public (create-project 
  (name (string-ascii 100))
  (category uint)
  (target-amount uint)
)
  (let
    (
      (project-id (+ (var-get total-projects) u1))
    )
    (asserts! (> target-amount u0) err-invalid-amount)
    (asserts! (<= category category-economic) err-invalid-amount)
    (asserts! (>= category category-environmental) err-invalid-amount)
    
    (map-set projects
      { project-id: project-id }
      {
        creator: tx-sender,
        name: name,
        category: category,
        target-amount: target-amount,
        raised-amount: u0,
        impact-score: u100,
        status: status-active,
        created-at: block-height,
        verified: false
      }
    )
    
    (var-set total-projects project-id)
    (ok project-id)
  )
)

;; Donate to a project
(define-public (donate (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (platform-fee (/ (* amount (var-get platform-fee-percentage)) u100))
      (project-amount (- amount platform-fee))
      (current-donation (default-to { amount: u0, timestamp: u0 } 
        (get-donation project-id tx-sender)))
      (user-rep (get-user-reputation tx-sender))
      (impact-tokens-earned (calculate-impact-tokens amount (get impact-score project)))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-eq (get status project) status-active) err-project-inactive)
    
    ;; Transfer STX from donor to contract (simplified - in production would use actual STX transfer)
    ;; (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update project
    (map-set projects
      { project-id: project-id }
      (merge project { 
        raised-amount: (+ (get raised-amount project) project-amount)
      })
    )
    
    ;; Record donation
    (map-set project-donations
      { project-id: project-id, donor: tx-sender }
      { 
        amount: (+ (get amount current-donation) amount),
        timestamp: block-height
      }
    )
    
    ;; Award impact tokens
    (mint-impact-tokens-internal tx-sender project-id impact-tokens-earned)
    
    ;; Update user reputation
    (map-set user-reputation
      { user: tx-sender }
      {
        total-donated: (+ (get total-donated user-rep) amount),
        total-impact-tokens: (+ (get total-impact-tokens user-rep) impact-tokens-earned),
        projects-supported: (+ (get projects-supported user-rep) u1),
        reputation-score: (+ (get reputation-score user-rep) u10)
      }
    )
    
    (ok true)
  )
)

;; Mint impact tokens for contributors (internal)
(define-private (mint-impact-tokens-internal (recipient principal) (project-id uint) (amount uint))
  (let
    (
      (current-tokens (default-to { amount: u0, earned-at: u0 }
        (get-impact-tokens recipient project-id)))
    )
    (map-set impact-tokens
      { holder: recipient, project-id: project-id }
      {
        amount: (+ (get amount current-tokens) amount),
        earned-at: block-height
      }
    )
    
    (var-set total-impact-tokens (+ (var-get total-impact-tokens) amount))
    true
  )
)

;; Mint impact tokens - public wrapper
(define-public (mint-impact-tokens (recipient principal) (project-id uint) (amount uint))
  (begin
    (mint-impact-tokens-internal recipient project-id amount)
    (ok true)
  )
)

;; Verify project impact (validator only)
(define-public (verify-impact (project-id uint) (new-impact-score uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (validator-info (unwrap! (get-validator tx-sender) err-unauthorized))
    )
    (asserts! (get is-active validator-info) err-unauthorized)
    (asserts! (<= new-impact-score u200) err-invalid-amount)
    
    ;; Update project with verified impact score
    (map-set projects
      { project-id: project-id }
      (merge project { 
        impact-score: new-impact-score,
        verified: true,
        status: status-verified
      })
    )
    
    ;; Update validator stats
    (map-set validators
      { validator: tx-sender }
      (merge validator-info {
        validations-completed: (+ (get validations-completed validator-info) u1),
        reputation: (+ (get reputation validator-info) u5)
      })
    )
    
    (ok true)
  )
)

;; Register as a validator
(define-public (register-validator)
  (begin
    (asserts! (is-none (get-validator tx-sender)) err-already-exists)
    
    (map-set validators
      { validator: tx-sender }
      {
        is-active: true,
        validations-completed: u0,
        reputation: u0
      }
    )
    (ok true)
  )
)

;; Complete a project
(define-public (complete-project (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status project) status-active) err-project-inactive)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: status-completed })
    )
    (ok true)
  )
)

;; Withdraw funds (project creator only)
(define-public (withdraw-funds (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq (get creator project) tx-sender) err-unauthorized)
    (asserts! (<= amount (get raised-amount project)) err-insufficient-balance)
    (asserts! (get verified project) err-unauthorized)
    
    ;; Transfer funds to project creator (simplified)
    ;; (try! (as-contract (stx-transfer? amount tx-sender (get creator project))))
    
    (map-set projects
      { project-id: project-id }
      (merge project { 
        raised-amount: (- (get raised-amount project) amount)
      })
    )
    (ok true)
  )
)

;; Admin functions

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-amount) ;; Max 20% fee
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Deactivate validator (owner only)
(define-public (deactivate-validator (validator principal))
  (let
    (
      (validator-info (unwrap! (get-validator validator) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set validators
      { validator: validator }
      (merge validator-info { is-active: false })
    )
    (ok true)
  )
)

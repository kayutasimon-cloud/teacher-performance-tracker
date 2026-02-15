;; Teacher Performance Tracking System
;; A transparent evaluation and incentive platform for educators

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-not-active (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-invalid-score (err u107))
(define-constant err-evaluation-exists (err u108))
(define-constant err-claim-failed (err u109))

;; Score boundaries
(define-constant min-score u0)
(define-constant max-score u100)

;; Metric weights (sum to 100)
(define-constant weight-student-feedback u30)
(define-constant weight-attendance u20)
(define-constant weight-assessment-results u25)
(define-constant weight-professional-development u15)
(define-constant weight-peer-review u10)

;; Data Variables
(define-data-var total-teachers uint u0)
(define-data-var total-evaluations uint u0)
(define-data-var total-incentive-pool uint u0)
(define-data-var evaluation-period-counter uint u0)
(define-data-var current-period-active bool true)
(define-data-var min-evaluations-for-incentive uint u2)

;; Data Maps

;; Teacher profiles
(define-map teachers
  principal
  {
    teacher-id: uint,
    full-name: (string-ascii 100),
    subject-area: (string-ascii 50),
    institution: (string-ascii 100),
    years-experience: uint,
    active: bool,
    registration-block: uint,
    total-evaluations: uint,
    average-score: uint,
    total-incentives-earned: uint
  }
)

;; Administrator roles
(define-map administrators principal bool)

;; Evaluator roles
(define-map evaluators principal bool)

;; Performance evaluations
(define-map evaluations
  { teacher: principal, period: uint }
  {
    evaluation-id: uint,
    evaluator: principal,
    student-feedback-score: uint,
    attendance-score: uint,
    assessment-results-score: uint,
    professional-development-score: uint,
    peer-review-score: uint,
    weighted-total-score: uint,
    evaluation-block: uint,
    approved: bool,
    comments: (string-ascii 500)
  }
)

;; Incentive allocations
(define-map incentive-allocations
  { teacher: principal, period: uint }
  {
    amount: uint,
    claimed: bool,
    allocation-block: uint
  }
)

;; Period configurations
(define-map evaluation-periods
  uint
  {
    start-block: uint,
    end-block: uint,
    total-pool: uint,
    distributed: uint,
    active: bool
  }
)

;; Teacher credentials
(define-map teacher-credentials
  principal
  {
    degree: (string-ascii 50),
    certifications: (string-ascii 200),
    specializations: (string-ascii 200),
    verified: bool
  }
)

;; Administrative Functions

;; Initialize contract owner as administrator
(map-set administrators contract-owner true)

;; Add administrator
(define-public (add-administrator (admin principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set administrators admin true))
  )
)

;; Remove administrator
(define-public (remove-administrator (admin principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (is-eq admin contract-owner)) err-unauthorized)
    (ok (map-set administrators admin false))
  )
)

;; Add evaluator
(define-public (add-evaluator (evaluator principal))
  (begin
    (asserts! (is-admin tx-sender) err-unauthorized)
    (ok (map-set evaluators evaluator true))
  )
)

;; Remove evaluator
(define-public (remove-evaluator (evaluator principal))
  (begin
    (asserts! (is-admin tx-sender) err-unauthorized)
    (ok (map-set evaluators evaluator false))
  )
)

;; Teacher Registration Functions

;; Register a new teacher
(define-public (register-teacher 
    (full-name (string-ascii 100))
    (subject-area (string-ascii 50))
    (institution (string-ascii 100))
    (years-experience uint)
  )
  (let
    (
      (teacher-exists (map-get? teachers tx-sender))
      (new-id (+ (var-get total-teachers) u1))
    )
    (asserts! (is-none teacher-exists) err-already-exists)
    (asserts! (> (len full-name) u0) err-invalid-input)
    (asserts! (> (len subject-area) u0) err-invalid-input)
    (asserts! (> (len institution) u0) err-invalid-input)
    
    (map-set teachers tx-sender {
      teacher-id: new-id,
      full-name: full-name,
      subject-area: subject-area,
      institution: institution,
      years-experience: years-experience,
      active: true,
      registration-block: stacks-block-height,
      total-evaluations: u0,
      average-score: u0,
      total-incentives-earned: u0
    })
    
    (var-set total-teachers new-id)
    (ok new-id)
  )
)

;; Update teacher profile
(define-public (update-teacher-profile
    (subject-area (string-ascii 50))
    (institution (string-ascii 100))
    (years-experience uint)
  )
  (let
    (
      (teacher-data (unwrap! (map-get? teachers tx-sender) err-not-found))
    )
    (asserts! (get active teacher-data) err-not-active)
    
    (ok (map-set teachers tx-sender
      (merge teacher-data {
        subject-area: subject-area,
        institution: institution,
        years-experience: years-experience
      })
    ))
  )
)

;; Set teacher credentials
(define-public (set-teacher-credentials
    (teacher principal)
    (degree (string-ascii 50))
    (certifications (string-ascii 200))
    (specializations (string-ascii 200))
  )
  (begin
    (asserts! (is-admin tx-sender) err-unauthorized)
    (asserts! (is-some (map-get? teachers teacher)) err-not-found)
    
    (ok (map-set teacher-credentials teacher {
      degree: degree,
      certifications: certifications,
      specializations: specializations,
      verified: true
    }))
  )
)

;; Deactivate teacher
(define-public (deactivate-teacher (teacher principal))
  (let
    (
      (teacher-data (unwrap! (map-get? teachers teacher) err-not-found))
    )
    (asserts! (is-admin tx-sender) err-unauthorized)
    
    (ok (map-set teachers teacher
      (merge teacher-data { active: false })
    ))
  )
)

;; Reactivate teacher
(define-public (reactivate-teacher (teacher principal))
  (let
    (
      (teacher-data (unwrap! (map-get? teachers teacher) err-not-found))
    )
    (asserts! (is-admin tx-sender) err-unauthorized)
    
    (ok (map-set teachers teacher
      (merge teacher-data { active: true })
    ))
  )
)

;; Evaluation Functions

;; Submit performance evaluation
(define-public (submit-evaluation
    (teacher principal)
    (student-feedback uint)
    (attendance uint)
    (assessment-results uint)
    (professional-development uint)
    (peer-review uint)
    (comments (string-ascii 500))
  )
  (let
    (
      (teacher-data (unwrap! (map-get? teachers teacher) err-not-found))
      (current-period (var-get evaluation-period-counter))
      (existing-eval (map-get? evaluations { teacher: teacher, period: current-period }))
      (eval-id (+ (var-get total-evaluations) u1))
      (weighted-score (calculate-weighted-score 
        student-feedback 
        attendance 
        assessment-results 
        professional-development 
        peer-review))
    )
    (asserts! (is-evaluator tx-sender) err-unauthorized)
    (asserts! (get active teacher-data) err-not-active)
    (asserts! (is-none existing-eval) err-evaluation-exists)
    (asserts! (and (>= student-feedback min-score) (<= student-feedback max-score)) err-invalid-score)
    (asserts! (and (>= attendance min-score) (<= attendance max-score)) err-invalid-score)
    (asserts! (and (>= assessment-results min-score) (<= assessment-results max-score)) err-invalid-score)
    (asserts! (and (>= professional-development min-score) (<= professional-development max-score)) err-invalid-score)
    (asserts! (and (>= peer-review min-score) (<= peer-review max-score)) err-invalid-score)
    
    (map-set evaluations { teacher: teacher, period: current-period } {
      evaluation-id: eval-id,
      evaluator: tx-sender,
      student-feedback-score: student-feedback,
      attendance-score: attendance,
      assessment-results-score: assessment-results,
      professional-development-score: professional-development,
      peer-review-score: peer-review,
      weighted-total-score: weighted-score,
      evaluation-block: stacks-block-height,
      approved: false,
      comments: comments
    })
    
    (map-set teachers teacher
      (merge teacher-data {
        total-evaluations: (+ (get total-evaluations teacher-data) u1)
      })
    )
    
    (var-set total-evaluations eval-id)
    (ok eval-id)
  )
)

;; Approve evaluation
(define-public (approve-evaluation (teacher principal) (period uint))
  (let
    (
      (eval-data (unwrap! (map-get? evaluations { teacher: teacher, period: period }) err-not-found))
      (teacher-data (unwrap! (map-get? teachers teacher) err-not-found))
      (current-avg (get average-score teacher-data))
      (total-evals (get total-evaluations teacher-data))
      (new-score (get weighted-total-score eval-data))
      (new-avg (if (is-eq total-evals u0)
                   new-score
                   (/ (+ (* current-avg (- total-evals u1)) new-score) total-evals)))
    )
    (asserts! (is-admin tx-sender) err-unauthorized)
    (asserts! (not (get approved eval-data)) err-already-exists)
    
    (map-set evaluations { teacher: teacher, period: period }
      (merge eval-data { approved: true })
    )
    
    (map-set teachers teacher
      (merge teacher-data { average-score: new-avg })
    )
    
    (ok true)
  )
)

;; Incentive Management Functions

;; Fund incentive pool
(define-public (fund-incentive-pool (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-input)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-incentive-pool (+ (var-get total-incentive-pool) amount))
    (ok true)
  )
)

;; Allocate incentive to teacher
(define-public (allocate-incentive (teacher principal) (amount uint))
  (let
    (
      (teacher-data (unwrap! (map-get? teachers teacher) err-not-found))
      (current-period (var-get evaluation-period-counter))
      (existing-allocation (map-get? incentive-allocations { teacher: teacher, period: current-period }))
      (current-pool (var-get total-incentive-pool))
    )
    (asserts! (is-admin tx-sender) err-unauthorized)
    (asserts! (get active teacher-data) err-not-active)
    (asserts! (is-none existing-allocation) err-already-exists)
    (asserts! (>= current-pool amount) err-insufficient-balance)
    
    (map-set incentive-allocations { teacher: teacher, period: current-period } {
      amount: amount,
      claimed: false,
      allocation-block: stacks-block-height
    })
    
    (ok true)
  )
)

;; Claim incentive
(define-public (claim-incentive (period uint))
  (let
    (
      (teacher-data (unwrap! (map-get? teachers tx-sender) err-not-found))
      (allocation (unwrap! (map-get? incentive-allocations { teacher: tx-sender, period: period }) err-not-found))
      (amount (get amount allocation))
    )
    (asserts! (get active teacher-data) err-not-active)
    (asserts! (not (get claimed allocation)) err-already-exists)
    (asserts! (>= (var-get total-incentive-pool) amount) err-insufficient-balance)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    (map-set incentive-allocations { teacher: tx-sender, period: period }
      (merge allocation { claimed: true })
    )
    
    (map-set teachers tx-sender
      (merge teacher-data {
        total-incentives-earned: (+ (get total-incentives-earned teacher-data) amount)
      })
    )
    
    (var-set total-incentive-pool (- (var-get total-incentive-pool) amount))
    (ok amount)
  )
)

;; Period Management

;; Start new evaluation period
(define-public (start-evaluation-period (duration-blocks uint) (pool-amount uint))
  (let
    (
      (new-period (+ (var-get evaluation-period-counter) u1))
    )
    (asserts! (is-admin tx-sender) err-unauthorized)
    (asserts! (> duration-blocks u0) err-invalid-input)
    
    (map-set evaluation-periods new-period {
      start-block: stacks-block-height,
      end-block: (+ stacks-block-height duration-blocks),
      total-pool: pool-amount,
      distributed: u0,
      active: true
    })
    
    (var-set evaluation-period-counter new-period)
    (var-set current-period-active true)
    (ok new-period)
  )
)

;; Close evaluation period
(define-public (close-evaluation-period (period uint))
  (let
    (
      (period-data (unwrap! (map-get? evaluation-periods period) err-not-found))
    )
    (asserts! (is-admin tx-sender) err-unauthorized)
    (asserts! (get active period-data) err-not-active)
    
    (ok (map-set evaluation-periods period
      (merge period-data { active: false })
    ))
  )
)

;; Read-Only Functions

;; Get teacher profile
(define-read-only (get-teacher-profile (teacher principal))
  (ok (map-get? teachers teacher))
)

;; Get teacher credentials
(define-read-only (get-teacher-credentials (teacher principal))
  (ok (map-get? teacher-credentials teacher))
)

;; Get evaluation
(define-read-only (get-evaluation (teacher principal) (period uint))
  (ok (map-get? evaluations { teacher: teacher, period: period }))
)

;; Get incentive allocation
(define-read-only (get-incentive-allocation (teacher principal) (period uint))
  (ok (map-get? incentive-allocations { teacher: teacher, period: period }))
)

;; Get evaluation period details
(define-read-only (get-evaluation-period (period uint))
  (ok (map-get? evaluation-periods period))
)

;; Get total teachers count
(define-read-only (get-total-teachers)
  (ok (var-get total-teachers))
)

;; Get total evaluations count
(define-read-only (get-total-evaluations)
  (ok (var-get total-evaluations))
)

;; Get total incentive pool
(define-read-only (get-total-incentive-pool)
  (ok (var-get total-incentive-pool))
)

;; Get current evaluation period
(define-read-only (get-current-period)
  (ok (var-get evaluation-period-counter))
)

;; Check if address is administrator
(define-read-only (is-admin (address principal))
  (default-to false (map-get? administrators address))
)

;; Check if address is evaluator
(define-read-only (is-evaluator (address principal))
  (default-to false (map-get? evaluators address))
)

;; Private Helper Functions

;; Calculate weighted score
(define-private (calculate-weighted-score
    (student-feedback uint)
    (attendance uint)
    (assessment-results uint)
    (professional-development uint)
    (peer-review uint)
  )
  (/
    (+
      (* student-feedback weight-student-feedback)
      (* attendance weight-attendance)
      (* assessment-results weight-assessment-results)
      (* professional-development weight-professional-development)
      (* peer-review weight-peer-review)
    )
    u100
  )
)

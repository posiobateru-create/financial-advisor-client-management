;; Wealth Manager Contract
;; Manages wealth management platform with portfolio tracking, goal planning,
;; compliance monitoring, and client communication for independent financial advisors

;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-CLIENT-NOT-FOUND (err u102))
(define-constant ERR-GOAL-NOT-FOUND (err u103))
(define-constant ERR-INVALID-PERCENTAGE (err u104))
(define-constant ERR-COMPLIANCE-VIOLATION (err u105))
(define-constant ERR-INVALID-RISK-LEVEL (err u106))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-PERCENTAGE u100)
(define-constant RISK-LEVEL-CONSERVATIVE u1)
(define-constant RISK-LEVEL-MODERATE u2)
(define-constant RISK-LEVEL-AGGRESSIVE u3)
(define-constant GOAL-STATUS-ACTIVE u1)
(define-constant GOAL-STATUS-ACHIEVED u2)
(define-constant GOAL-STATUS-DEFERRED u3)

;; Data Variables
(define-data-var client-counter uint u0)
(define-data-var goal-counter uint u0)
(define-data-var communication-counter uint u0)

;; Data Maps
(define-map client-profiles
  { client-id: uint }
  {
    advisor: principal,
    client-address: principal,
    client-name: (string-ascii 50),
    risk-tolerance: uint,
    total-portfolio-value: uint,
    onboarded-date: uint,
    last-review-date: uint,
    compliance-status: bool,
    is-active: bool
  }
)

(define-map portfolio-allocations
  { client-id: uint }
  {
    stocks-percentage: uint,
    bonds-percentage: uint,
    cash-percentage: uint,
    alternatives-percentage: uint,
    last-rebalanced: uint,
    target-return: uint
  }
)

(define-map financial-goals
  { goal-id: uint }
  {
    client-id: uint,
    goal-name: (string-ascii 100),
    target-amount: uint,
    current-amount: uint,
    target-date: uint,
    created-date: uint,
    status: uint,
    priority-level: uint
  }
)

(define-map compliance-records
  { client-id: uint, record-id: uint }
  {
    compliance-type: (string-ascii 50),
    check-date: uint,
    status: bool,
    notes: (string-ascii 200),
    next-review-date: uint
  }
)

(define-map client-communications
  { communication-id: uint }
  {
    client-id: uint,
    advisor: principal,
    communication-type: (string-ascii 30),
    subject: (string-ascii 100),
    content-hash: (string-ascii 64),
    date-sent: uint,
    is-read: bool
  }
)

(define-map authorized-advisors
  { advisor: principal }
  { is-authorized: bool, license-number: (string-ascii 20) }
)

(define-map compliance-counters
  { client-id: uint }
  { counter: uint }
)

;; Read-only functions
(define-read-only (get-client-profile (client-id uint))
  (map-get? client-profiles { client-id: client-id })
)

(define-read-only (get-portfolio-allocation (client-id uint))
  (map-get? portfolio-allocations { client-id: client-id })
)

(define-read-only (get-financial-goal (goal-id uint))
  (map-get? financial-goals { goal-id: goal-id })
)

(define-read-only (get-compliance-record (client-id uint) (record-id uint))
  (map-get? compliance-records { client-id: client-id, record-id: record-id })
)

(define-read-only (get-communication (communication-id uint))
  (map-get? client-communications { communication-id: communication-id })
)

(define-read-only (is-authorized-advisor (advisor principal))
  (default-to false (get is-authorized (map-get? authorized-advisors { advisor: advisor })))
)

(define-read-only (calculate-goal-progress (goal-id uint))
  (let (
    (goal (unwrap! (get-financial-goal goal-id) (err ERR-GOAL-NOT-FOUND)))
    (current (get current-amount goal))
    (target (get target-amount goal))
  )
  (if (> target u0)
    (ok (/ (* current u100) target))
    (ok u0)
  )
  )
)

(define-read-only (get-portfolio-risk-score (client-id uint))
  (let (
    (allocation (unwrap! (get-portfolio-allocation client-id) (err ERR-CLIENT-NOT-FOUND)))
    (stocks-weight (* (get stocks-percentage allocation) u3))
    (alts-weight (* (get alternatives-percentage allocation) u2))
    (bonds-weight (* (get bonds-percentage allocation) u1))
    (cash-weight (* (get cash-percentage allocation) u0))
  )
  (ok (/ (+ stocks-weight (+ alts-weight (+ bonds-weight cash-weight))) u100))
  )
)

;; Public functions
(define-public (authorize-advisor (advisor principal) (license-number (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set authorized-advisors
      { advisor: advisor }
      { is-authorized: true, license-number: license-number }
    )
    (ok true)
  )
)

(define-public (onboard-client
  (client-address principal)
  (client-name (string-ascii 50))
  (risk-tolerance uint)
  (initial-portfolio-value uint)
)
  (let (
    (new-client-id (+ (var-get client-counter) u1))
  )
  (asserts! (is-authorized-advisor tx-sender) ERR-UNAUTHORIZED)
  (asserts! (<= risk-tolerance RISK-LEVEL-AGGRESSIVE) ERR-INVALID-RISK-LEVEL)
  (asserts! (>= risk-tolerance RISK-LEVEL-CONSERVATIVE) ERR-INVALID-RISK-LEVEL)
  
  (map-set client-profiles
    { client-id: new-client-id }
    {
      advisor: tx-sender,
      client-address: client-address,
      client-name: client-name,
      risk-tolerance: risk-tolerance,
      total-portfolio-value: initial-portfolio-value,
      onboarded-date: stacks-block-height,
      last-review-date: stacks-block-height,
      compliance-status: true,
      is-active: true
    }
  )
  
  ;; Set default allocation based on risk tolerance
  (let (
    (default-stocks (if (is-eq risk-tolerance RISK-LEVEL-CONSERVATIVE) u30
                    (if (is-eq risk-tolerance RISK-LEVEL-MODERATE) u60 u80)))
    (default-bonds (if (is-eq risk-tolerance RISK-LEVEL-CONSERVATIVE) u50
                   (if (is-eq risk-tolerance RISK-LEVEL-MODERATE) u25 u10)))
    (default-cash (if (is-eq risk-tolerance RISK-LEVEL-CONSERVATIVE) u15
                  (if (is-eq risk-tolerance RISK-LEVEL-MODERATE) u10 u5)))
    (default-alts (if (is-eq risk-tolerance RISK-LEVEL-CONSERVATIVE) u5
                  (if (is-eq risk-tolerance RISK-LEVEL-MODERATE) u5 u5)))
  )
  (map-set portfolio-allocations
    { client-id: new-client-id }
    {
      stocks-percentage: default-stocks,
      bonds-percentage: default-bonds,
      cash-percentage: default-cash,
      alternatives-percentage: default-alts,
      last-rebalanced: stacks-block-height,
      target-return: (+ u5 (* risk-tolerance u3))
    }
  )
  )
  
  (map-set compliance-counters
    { client-id: new-client-id }
    { counter: u0 }
  )
  
  (var-set client-counter new-client-id)
  (ok new-client-id)
  )
)

(define-public (update-portfolio-allocation
  (client-id uint)
  (stocks-percentage uint)
  (bonds-percentage uint)
  (cash-percentage uint)
  (alternatives-percentage uint)
)
  (let (
    (client (unwrap! (get-client-profile client-id) ERR-CLIENT-NOT-FOUND))
    (current-allocation (unwrap! (get-portfolio-allocation client-id) ERR-CLIENT-NOT-FOUND))
    (total-percentage (+ stocks-percentage (+ bonds-percentage (+ cash-percentage alternatives-percentage))))
  )
  (asserts! (is-eq tx-sender (get advisor client)) ERR-UNAUTHORIZED)
  (asserts! (is-eq total-percentage MAX-PERCENTAGE) ERR-INVALID-PERCENTAGE)
  (asserts! (get is-active client) ERR-CLIENT-NOT-FOUND)
  
  (map-set portfolio-allocations
    { client-id: client-id }
    (merge current-allocation {
      stocks-percentage: stocks-percentage,
      bonds-percentage: bonds-percentage,
      cash-percentage: cash-percentage,
      alternatives-percentage: alternatives-percentage,
      last-rebalanced: stacks-block-height
    })
  )
  
  (ok true)
  )
)

(define-public (create-financial-goal
  (client-id uint)
  (goal-name (string-ascii 100))
  (target-amount uint)
  (target-date uint)
  (priority-level uint)
)
  (let (
    (client (unwrap! (get-client-profile client-id) ERR-CLIENT-NOT-FOUND))
    (new-goal-id (+ (var-get goal-counter) u1))
  )
  (asserts! (is-eq tx-sender (get advisor client)) ERR-UNAUTHORIZED)
  (asserts! (> target-amount u0) ERR-INVALID-AMOUNT)
  (asserts! (> target-date stacks-block-height) ERR-INVALID-AMOUNT)
  
  (map-set financial-goals
    { goal-id: new-goal-id }
    {
      client-id: client-id,
      goal-name: goal-name,
      target-amount: target-amount,
      current-amount: u0,
      target-date: target-date,
      created-date: stacks-block-height,
      status: GOAL-STATUS-ACTIVE,
      priority-level: priority-level
    }
  )
  
  (var-set goal-counter new-goal-id)
  (ok new-goal-id)
  )
)

(define-public (update-goal-progress (goal-id uint) (new-amount uint))
  (let (
    (goal (unwrap! (get-financial-goal goal-id) ERR-GOAL-NOT-FOUND))
    (client (unwrap! (get-client-profile (get client-id goal)) ERR-CLIENT-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender (get advisor client)) ERR-UNAUTHORIZED)
  
  (let (
    (new-status (if (>= new-amount (get target-amount goal)) GOAL-STATUS-ACHIEVED GOAL-STATUS-ACTIVE))
  )
  (map-set financial-goals
    { goal-id: goal-id }
    (merge goal {
      current-amount: new-amount,
      status: new-status
    })
  )
  )
  
  (ok true)
  )
)

(define-public (record-compliance-check
  (client-id uint)
  (compliance-type (string-ascii 50))
  (status bool)
  (notes (string-ascii 200))
  (next-review-date uint)
)
  (let (
    (client (unwrap! (get-client-profile client-id) ERR-CLIENT-NOT-FOUND))
    (compliance-counter (default-to u0 (get counter (map-get? compliance-counters { client-id: client-id }))))
    (new-record-id (+ compliance-counter u1))
  )
  (asserts! (is-eq tx-sender (get advisor client)) ERR-UNAUTHORIZED)
  
  (map-set compliance-records
    { client-id: client-id, record-id: new-record-id }
    {
      compliance-type: compliance-type,
      check-date: stacks-block-height,
      status: status,
      notes: notes,
      next-review-date: next-review-date
    }
  )
  
  ;; Update client compliance status
  (map-set client-profiles
    { client-id: client-id }
    (merge client {
      compliance-status: status,
      last-review-date: stacks-block-height
    })
  )
  
  (map-set compliance-counters
    { client-id: client-id }
    { counter: new-record-id }
  )
  
  (ok new-record-id)
  )
)

(define-public (send-client-communication
  (client-id uint)
  (communication-type (string-ascii 30))
  (subject (string-ascii 100))
  (content-hash (string-ascii 64))
)
  (let (
    (client (unwrap! (get-client-profile client-id) ERR-CLIENT-NOT-FOUND))
    (new-communication-id (+ (var-get communication-counter) u1))
  )
  (asserts! (is-eq tx-sender (get advisor client)) ERR-UNAUTHORIZED)
  (asserts! (get is-active client) ERR-CLIENT-NOT-FOUND)
  
  (map-set client-communications
    { communication-id: new-communication-id }
    {
      client-id: client-id,
      advisor: tx-sender,
      communication-type: communication-type,
      subject: subject,
      content-hash: content-hash,
      date-sent: stacks-block-height,
      is-read: false
    }
  )
  
  (var-set communication-counter new-communication-id)
  (ok new-communication-id)
  )
)

(define-public (mark-communication-read (communication-id uint))
  (let (
    (communication (unwrap! (get-communication communication-id) ERR-CLIENT-NOT-FOUND))
    (client (unwrap! (get-client-profile (get client-id communication)) ERR-CLIENT-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender (get client-address client)) ERR-UNAUTHORIZED)
  
  (map-set client-communications
    { communication-id: communication-id }
    (merge communication { is-read: true })
  )
  
  (ok true)
  )
)

(define-public (update-portfolio-value (client-id uint) (new-value uint))
  (let (
    (client (unwrap! (get-client-profile client-id) ERR-CLIENT-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender (get advisor client)) ERR-UNAUTHORIZED)
  (asserts! (> new-value u0) ERR-INVALID-AMOUNT)
  
  (map-set client-profiles
    { client-id: client-id }
    (merge client { total-portfolio-value: new-value })
  )
  
  (ok true)
  )
)

(define-public (deactivate-client (client-id uint))
  (let (
    (client (unwrap! (get-client-profile client-id) ERR-CLIENT-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender (get advisor client)) ERR-UNAUTHORIZED)
  
  (map-set client-profiles
    { client-id: client-id }
    (merge client { is-active: false })
  )
  
  (ok true)
  )
)

(define-public (get-client-summary (client-id uint))
  (let (
    (client (unwrap! (get-client-profile client-id) ERR-CLIENT-NOT-FOUND))
    (allocation (unwrap! (get-portfolio-allocation client-id) ERR-CLIENT-NOT-FOUND))
    (risk-score (unwrap! (get-portfolio-risk-score client-id) ERR-CLIENT-NOT-FOUND))
  )
  (ok {
    client-name: (get client-name client),
    portfolio-value: (get total-portfolio-value client),
    risk-tolerance: (get risk-tolerance client),
    portfolio-risk-score: risk-score,
    compliance-status: (get compliance-status client),
    last-review: (get last-review-date client),
    is-active: (get is-active client)
  })
  )
)


;; title: wealth-manager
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


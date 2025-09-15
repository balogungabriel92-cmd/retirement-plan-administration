;; Pension Manager Contract
;; Manages retirement plan administration with contribution tracking, 
;; investment allocation, vesting schedules, and distribution planning

;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-PLAN-NOT-FOUND (err u102))
(define-constant ERR-NOT-VESTED (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-INVALID-PERCENTAGE (err u105))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-PERCENTAGE u100)

;; Data Variables
(define-data-var plan-counter uint u0)

;; Data Maps
(define-map retirement-plans
  { plan-id: uint }
  {
    owner: principal,
    plan-name: (string-ascii 50),
    total-balance: uint,
    vesting-period: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map participant-accounts
  { plan-id: uint, participant: principal }
  {
    employee-contributions: uint,
    employer-contributions: uint,
    investment-balance: uint,
    vested-amount: uint,
    join-date: uint,
    allocation-equity: uint,
    allocation-bonds: uint,
    allocation-cash: uint
  }
)

(define-map plan-managers
  { plan-id: uint, manager: principal }
  { is-authorized: bool }
)

;; Read-only functions
(define-read-only (get-plan (plan-id uint))
  (map-get? retirement-plans { plan-id: plan-id })
)

(define-read-only (get-participant-account (plan-id uint) (participant principal))
  (map-get? participant-accounts { plan-id: plan-id, participant: participant })
)

(define-read-only (is-plan-manager (plan-id uint) (manager principal))
  (default-to false (get is-authorized (map-get? plan-managers { plan-id: plan-id, manager: manager })))
)

(define-read-only (calculate-vested-amount (plan-id uint) (participant principal))
  (let (
    (account (unwrap! (get-participant-account plan-id participant) (err ERR-PLAN-NOT-FOUND)))
    (plan (unwrap! (get-plan plan-id) (err ERR-PLAN-NOT-FOUND)))
    (time-employed (- stacks-block-height (get join-date account)))
    (vesting-period (get vesting-period plan))
  )
  (if (>= time-employed vesting-period)
    (ok (+ (get employee-contributions account) (get employer-contributions account)))
    (ok (+ (get employee-contributions account) 
           (/ (* (get employer-contributions account) time-employed) vesting-period)))
  ))
)

(define-read-only (get-total-balance (plan-id uint) (participant principal))
  (let (
    (account (unwrap! (get-participant-account plan-id participant) (err ERR-PLAN-NOT-FOUND)))
  )
  (ok (+ (get employee-contributions account) 
         (get employer-contributions account) 
         (get investment-balance account)))
  )
)

;; Public functions
(define-public (create-retirement-plan 
  (plan-name (string-ascii 50))
  (vesting-period uint)
)
  (let (
    (new-plan-id (+ (var-get plan-counter) u1))
  )
  (map-set retirement-plans
    { plan-id: new-plan-id }
    {
      owner: tx-sender,
      plan-name: plan-name,
      total-balance: u0,
      vesting-period: vesting-period,
      created-at: stacks-block-height,
      is-active: true
    }
  )
  (map-set plan-managers
    { plan-id: new-plan-id, manager: tx-sender }
    { is-authorized: true }
  )
  (var-set plan-counter new-plan-id)
  (ok new-plan-id)
  )
)

(define-public (add-plan-manager (plan-id uint) (manager principal))
  (let (
    (plan (unwrap! (get-plan plan-id) ERR-PLAN-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender (get owner plan)) ERR-UNAUTHORIZED)
  (map-set plan-managers
    { plan-id: plan-id, manager: manager }
    { is-authorized: true }
  )
  (ok true)
  )
)

(define-public (join-plan 
  (plan-id uint)
  (allocation-equity uint)
  (allocation-bonds uint)
  (allocation-cash uint)
)
  (let (
    (plan (unwrap! (get-plan plan-id) ERR-PLAN-NOT-FOUND))
    (total-allocation (+ allocation-equity (+ allocation-bonds allocation-cash)))
  )
  (asserts! (get is-active plan) ERR-PLAN-NOT-FOUND)
  (asserts! (is-eq total-allocation MAX-PERCENTAGE) ERR-INVALID-PERCENTAGE)
  (map-set participant-accounts
    { plan-id: plan-id, participant: tx-sender }
    {
      employee-contributions: u0,
      employer-contributions: u0,
      investment-balance: u0,
      vested-amount: u0,
      join-date: stacks-block-height,
      allocation-equity: allocation-equity,
      allocation-bonds: allocation-bonds,
      allocation-cash: allocation-cash
    }
  )
  (ok true)
  )
)

(define-public (make-employee-contribution (plan-id uint) (amount uint))
  (let (
    (plan (unwrap! (get-plan plan-id) ERR-PLAN-NOT-FOUND))
    (account (unwrap! (get-participant-account plan-id tx-sender) ERR-PLAN-NOT-FOUND))
  )
  (asserts! (> amount u0) ERR-INVALID-AMOUNT)
  (asserts! (get is-active plan) ERR-PLAN-NOT-FOUND)
  (map-set participant-accounts
    { plan-id: plan-id, participant: tx-sender }
    (merge account { employee-contributions: (+ (get employee-contributions account) amount) })
  )
  (map-set retirement-plans
    { plan-id: plan-id }
    (merge plan { total-balance: (+ (get total-balance plan) amount) })
  )
  (ok true)
  )
)

(define-public (make-employer-contribution (plan-id uint) (participant principal) (amount uint))
  (let (
    (plan (unwrap! (get-plan plan-id) ERR-PLAN-NOT-FOUND))
    (account (unwrap! (get-participant-account plan-id participant) ERR-PLAN-NOT-FOUND))
  )
  (asserts! (is-plan-manager plan-id tx-sender) ERR-UNAUTHORIZED)
  (asserts! (> amount u0) ERR-INVALID-AMOUNT)
  (asserts! (get is-active plan) ERR-PLAN-NOT-FOUND)
  (map-set participant-accounts
    { plan-id: plan-id, participant: participant }
    (merge account { employer-contributions: (+ (get employer-contributions account) amount) })
  )
  (map-set retirement-plans
    { plan-id: plan-id }
    (merge plan { total-balance: (+ (get total-balance plan) amount) })
  )
  (ok true)
  )
)

(define-public (update-investment-balance (plan-id uint) (participant principal) (new-balance uint))
  (let (
    (plan (unwrap! (get-plan plan-id) ERR-PLAN-NOT-FOUND))
    (account (unwrap! (get-participant-account plan-id participant) ERR-PLAN-NOT-FOUND))
  )
  (asserts! (is-plan-manager plan-id tx-sender) ERR-UNAUTHORIZED)
  (map-set participant-accounts
    { plan-id: plan-id, participant: participant }
    (merge account { investment-balance: new-balance })
  )
  (ok true)
  )
)

(define-public (update-allocation 
  (plan-id uint)
  (allocation-equity uint)
  (allocation-bonds uint) 
  (allocation-cash uint)
)
  (let (
    (account (unwrap! (get-participant-account plan-id tx-sender) ERR-PLAN-NOT-FOUND))
    (total-allocation (+ allocation-equity (+ allocation-bonds allocation-cash)))
  )
  (asserts! (is-eq total-allocation MAX-PERCENTAGE) ERR-INVALID-PERCENTAGE)
  (map-set participant-accounts
    { plan-id: plan-id, participant: tx-sender }
    (merge account { 
      allocation-equity: allocation-equity,
      allocation-bonds: allocation-bonds,
      allocation-cash: allocation-cash 
    })
  )
  (ok true)
  )
)

(define-public (request-distribution (plan-id uint) (amount uint))
  (let (
    (plan (unwrap! (get-plan plan-id) ERR-PLAN-NOT-FOUND))
    (account (unwrap! (get-participant-account plan-id tx-sender) ERR-PLAN-NOT-FOUND))
    (vested-amount (unwrap! (calculate-vested-amount plan-id tx-sender) ERR-PLAN-NOT-FOUND))
  )
  (asserts! (> amount u0) ERR-INVALID-AMOUNT)
  (asserts! (<= amount vested-amount) ERR-NOT-VESTED)
  (asserts! (get is-active plan) ERR-PLAN-NOT-FOUND)
  ;; In a real implementation, this would transfer funds
  ;; For now, we just update the vested amount
  (map-set participant-accounts
    { plan-id: plan-id, participant: tx-sender }
    (merge account { vested-amount: (+ (get vested-amount account) amount) })
  )
  (ok true)
  )
)

(define-public (deactivate-plan (plan-id uint))
  (let (
    (plan (unwrap! (get-plan plan-id) ERR-PLAN-NOT-FOUND))
  )
  (asserts! (is-eq tx-sender (get owner plan)) ERR-UNAUTHORIZED)
  (map-set retirement-plans
    { plan-id: plan-id }
    (merge plan { is-active: false })
  )
  (ok true)
  )
)


;; title: pension-manager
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


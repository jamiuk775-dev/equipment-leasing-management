;; Lease Manager Contract
;; Manages equipment leasing with lease origination, payment processing,
;; maintenance coordination, and end-of-lease disposition

;; Constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-LEASE-NOT-FOUND (err u102))
(define-constant ERR-LEASE-NOT-ACTIVE (err u103))
(define-constant ERR-PAYMENT-OVERDUE (err u104))
(define-constant ERR-ALREADY-RETURNED (err u105))
(define-constant ERR-INVALID-STATUS (err u106))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant LEASE-STATUS-ACTIVE u1)
(define-constant LEASE-STATUS-COMPLETED u2)
(define-constant LEASE-STATUS-TERMINATED u3)
(define-constant LEASE-STATUS-MAINTENANCE u4)

;; Data Variables
(define-data-var lease-counter uint u0)
(define-data-var maintenance-request-counter uint u0)

;; Data Maps
(define-map lease-agreements
  { lease-id: uint }
  {
    lessor: principal,
    lessee: principal,
    equipment-description: (string-ascii 100),
    monthly-payment: uint,
    lease-term-months: uint,
    start-date: uint,
    end-date: uint,
    status: uint,
    total-paid: uint,
    security-deposit: uint,
    equipment-value: uint
  }
)

(define-map payment-records
  { lease-id: uint, payment-id: uint }
  {
    amount: uint,
    payment-date: uint,
    due-date: uint,
    is-late: bool,
    late-fee: uint
  }
)

(define-map maintenance-requests
  { request-id: uint }
  {
    lease-id: uint,
    requested-by: principal,
    description: (string-ascii 200),
    requested-date: uint,
    estimated-cost: uint,
    is-completed: bool,
    completion-date: (optional uint),
    actual-cost: (optional uint)
  }
)

(define-map lease-managers
  { manager: principal }
  { is-authorized: bool }
)

(define-map payment-counters
  { lease-id: uint }
  { counter: uint }
)

;; Read-only functions
(define-read-only (get-lease (lease-id uint))
  (map-get? lease-agreements { lease-id: lease-id })
)

(define-read-only (get-payment-record (lease-id uint) (payment-id uint))
  (map-get? payment-records { lease-id: lease-id, payment-id: payment-id })
)

(define-read-only (get-maintenance-request (request-id uint))
  (map-get? maintenance-requests { request-id: request-id })
)

(define-read-only (is-lease-manager (manager principal))
  (default-to false (get is-authorized (map-get? lease-managers { manager: manager })))
)

(define-read-only (calculate-total-payments (lease-id uint))
  (let (
    (lease (unwrap! (get-lease lease-id) (err ERR-LEASE-NOT-FOUND)))
    (monthly-payment (get monthly-payment lease))
    (lease-term (get lease-term-months lease))
  )
  (ok (* monthly-payment lease-term))
  )
)

(define-read-only (get-remaining-payments (lease-id uint))
  (let (
    (lease (unwrap! (get-lease lease-id) (err ERR-LEASE-NOT-FOUND)))
    (total-expected (unwrap! (calculate-total-payments lease-id) (err ERR-LEASE-NOT-FOUND)))
    (total-paid (get total-paid lease))
  )
  (ok (- total-expected total-paid))
  )
)

(define-read-only (is-lease-current (lease-id uint))
  (let (
    (lease (unwrap! (get-lease lease-id) (err ERR-LEASE-NOT-FOUND)))
    (months-elapsed (/ (- stacks-block-height (get start-date lease)) u144))
    (expected-paid (* months-elapsed (get monthly-payment lease)))
    (actual-paid (get total-paid lease))
  )
  (ok (>= actual-paid expected-paid))
  )
)

;; Public functions
(define-public (add-lease-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set lease-managers
      { manager: manager }
      { is-authorized: true }
    )
    (ok true)
  )
)

(define-public (create-lease
  (lessee principal)
  (equipment-description (string-ascii 100))
  (monthly-payment uint)
  (lease-term-months uint)
  (security-deposit uint)
  (equipment-value uint)
)
  (let (
    (new-lease-id (+ (var-get lease-counter) u1))
    (end-date (+ stacks-block-height (* lease-term-months u144)))
  )
  (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-lease-manager tx-sender)) ERR-UNAUTHORIZED)
  (asserts! (> monthly-payment u0) ERR-INVALID-AMOUNT)
  (asserts! (> lease-term-months u0) ERR-INVALID-AMOUNT)
  (map-set lease-agreements
    { lease-id: new-lease-id }
    {
      lessor: tx-sender,
      lessee: lessee,
      equipment-description: equipment-description,
      monthly-payment: monthly-payment,
      lease-term-months: lease-term-months,
      start-date: stacks-block-height,
      end-date: end-date,
      status: LEASE-STATUS-ACTIVE,
      total-paid: u0,
      security-deposit: security-deposit,
      equipment-value: equipment-value
    }
  )
  (map-set payment-counters
    { lease-id: new-lease-id }
    { counter: u0 }
  )
  (var-set lease-counter new-lease-id)
  (ok new-lease-id)
  )
)

(define-public (make-payment (lease-id uint) (amount uint))
  (let (
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
    (payment-counter (default-to u0 (get counter (map-get? payment-counters { lease-id: lease-id }))))
    (new-payment-id (+ payment-counter u1))
    (monthly-payment (get monthly-payment lease))
    (is-late (< amount monthly-payment))
    (late-fee (if is-late u50 u0))
  )
  (asserts! (is-eq tx-sender (get lessee lease)) ERR-UNAUTHORIZED)
  (asserts! (is-eq (get status lease) LEASE-STATUS-ACTIVE) ERR-LEASE-NOT-ACTIVE)
  (asserts! (> amount u0) ERR-INVALID-AMOUNT)
  
  ;; Record payment
  (map-set payment-records
    { lease-id: lease-id, payment-id: new-payment-id }
    {
      amount: amount,
      payment-date: stacks-block-height,
      due-date: (+ (get start-date lease) (* new-payment-id u144)),
      is-late: is-late,
      late-fee: late-fee
    }
  )
  
  ;; Update lease total paid
  (map-set lease-agreements
    { lease-id: lease-id }
    (merge lease { total-paid: (+ (get total-paid lease) amount) })
  )
  
  ;; Update payment counter
  (map-set payment-counters
    { lease-id: lease-id }
    { counter: new-payment-id }
  )
  
  (ok new-payment-id)
  )
)

(define-public (request-maintenance
  (lease-id uint)
  (description (string-ascii 200))
  (estimated-cost uint)
)
  (let (
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
    (new-request-id (+ (var-get maintenance-request-counter) u1))
  )
  (asserts! (is-eq tx-sender (get lessee lease)) ERR-UNAUTHORIZED)
  (asserts! (is-eq (get status lease) LEASE-STATUS-ACTIVE) ERR-LEASE-NOT-ACTIVE)
  
  (map-set maintenance-requests
    { request-id: new-request-id }
    {
      lease-id: lease-id,
      requested-by: tx-sender,
      description: description,
      requested-date: stacks-block-height,
      estimated-cost: estimated-cost,
      is-completed: false,
      completion-date: none,
      actual-cost: none
    }
  )
  
  (var-set maintenance-request-counter new-request-id)
  (ok new-request-id)
  )
)

(define-public (complete-maintenance
  (request-id uint)
  (actual-cost uint)
)
  (let (
    (request (unwrap! (get-maintenance-request request-id) ERR-LEASE-NOT-FOUND))
    (lease-id (get lease-id request))
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
  )
  (asserts! (or (is-eq tx-sender (get lessor lease)) (is-lease-manager tx-sender)) ERR-UNAUTHORIZED)
  
  (map-set maintenance-requests
    { request-id: request-id }
    (merge request {
      is-completed: true,
      completion-date: (some stacks-block-height),
      actual-cost: (some actual-cost)
    })
  )
  
  (ok true)
  )
)

(define-public (set-lease-maintenance-status (lease-id uint))
  (let (
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
  )
  (asserts! (or (is-eq tx-sender (get lessor lease)) (is-lease-manager tx-sender)) ERR-UNAUTHORIZED)
  (asserts! (is-eq (get status lease) LEASE-STATUS-ACTIVE) ERR-LEASE-NOT-ACTIVE)
  
  (map-set lease-agreements
    { lease-id: lease-id }
    (merge lease { status: LEASE-STATUS-MAINTENANCE })
  )
  
  (ok true)
  )
)

(define-public (reactivate-lease (lease-id uint))
  (let (
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
  )
  (asserts! (or (is-eq tx-sender (get lessor lease)) (is-lease-manager tx-sender)) ERR-UNAUTHORIZED)
  (asserts! (is-eq (get status lease) LEASE-STATUS-MAINTENANCE) ERR-INVALID-STATUS)
  
  (map-set lease-agreements
    { lease-id: lease-id }
    (merge lease { status: LEASE-STATUS-ACTIVE })
  )
  
  (ok true)
  )
)

(define-public (terminate-lease (lease-id uint))
  (let (
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
  )
  (asserts! (or (is-eq tx-sender (get lessor lease)) (is-eq tx-sender (get lessee lease))) ERR-UNAUTHORIZED)
  (asserts! (not (is-eq (get status lease) LEASE-STATUS-COMPLETED)) ERR-INVALID-STATUS)
  
  (map-set lease-agreements
    { lease-id: lease-id }
    (merge lease { status: LEASE-STATUS-TERMINATED })
  )
  
  (ok true)
  )
)

(define-public (complete-lease (lease-id uint) (disposition (string-ascii 50)))
  (let (
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
  )
  (asserts! (or (is-eq tx-sender (get lessor lease)) (is-lease-manager tx-sender)) ERR-UNAUTHORIZED)
  (asserts! (>= stacks-block-height (get end-date lease)) ERR-LEASE-NOT-ACTIVE)
  
  (map-set lease-agreements
    { lease-id: lease-id }
    (merge lease { status: LEASE-STATUS-COMPLETED })
  )
  
  ;; In a real implementation, this would handle equipment return/purchase/renewal
  (ok disposition)
  )
)

(define-public (get-lease-status-summary (lease-id uint))
  (let (
    (lease (unwrap! (get-lease lease-id) ERR-LEASE-NOT-FOUND))
    (remaining (unwrap! (get-remaining-payments lease-id) ERR-LEASE-NOT-FOUND))
    (is-current (unwrap! (is-lease-current lease-id) ERR-LEASE-NOT-FOUND))
  )
  (ok {
    status: (get status lease),
    total-paid: (get total-paid lease),
    remaining-balance: remaining,
    is-current: is-current,
    end-date: (get end-date lease)
  })
  )
)


;; title: lease-manager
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


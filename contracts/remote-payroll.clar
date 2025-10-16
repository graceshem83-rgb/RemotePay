;; Remote Payroll Contract
;; Manages employee registration, stipend schedules, and automated payments

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-input (err u203))
(define-constant err-insufficient-balance (err u204))
(define-constant err-payment-not-due (err u205))
(define-constant err-already-exists (err u206))
(define-constant err-invalid-schedule (err u207))
(define-constant err-employee-inactive (err u208))
(define-constant err-employer-inactive (err u209))

;; Status constants
(define-constant status-active u1)
(define-constant status-inactive u0)
(define-constant status-pending u2)

;; Payment constants
(define-constant min-payment-interval u86400) ;; 1 day in seconds
(define-constant max-employees-per-employer u1000)
(define-constant max-stipend-types u10)

;; Data variables
(define-data-var total-employers uint u0)
(define-data-var total-employees uint u0)
(define-data-var total-payments uint u0)
(define-data-var contract-paused bool false)

;; Data structures
(define-map employers
  principal
  {
    company-name: (string-utf8 100),
    currency: (string-utf8 10),
    total-budget: uint,
    available-budget: uint,
    employee-count: uint,
    status: uint,
    registered-at: uint
  }
)

(define-map employees
  principal
  {
    name: (string-utf8 100),
    role: (string-utf8 50),
    country: (string-utf8 50),
    employer: principal,
    status: uint,
    total-received: uint,
    registered-at: uint,
    last-payment: uint
  }
)

(define-map stipend-schedules
  {employee: principal, stipend-type: (string-utf8 20)}
  {
    amount: uint,
    interval: uint, ;; seconds between payments
    last-payment: uint,
    next-payment: uint,
    total-paid: uint,
    active: bool
  }
)

(define-map payment-history
  uint ;; payment-id
  {
    employee: principal,
    employer: principal,
    stipend-type: (string-utf8 20),
    amount: uint,
    timestamp: uint,
    tx-hash: (optional (buff 32))
  }
)

(define-map employer-employees
  {employer: principal, employee-index: uint}
  principal
)

(define-map employee-stipend-types
  {employee: principal, type-index: uint}
  (string-utf8 20)
)

;; Administrative functions
(define-public (pause-contract (paused bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused paused)
    (ok true)
  )
)

(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

;; Employer functions
(define-public (register-employer 
  (company-name (string-utf8 100))
  (currency (string-utf8 10))
  (initial-budget uint)
)
  (begin
    (asserts! (not (var-get contract-paused)) (err u210))
    (asserts! (> (len company-name) u0) err-invalid-input)
    (asserts! (> initial-budget u0) err-invalid-input)
    (asserts! (is-none (map-get? employers tx-sender)) err-already-exists)
    
    (map-set employers tx-sender
      {
        company-name: company-name,
        currency: currency,
        total-budget: initial-budget,
        available-budget: initial-budget,
        employee-count: u0,
        status: status-active,
        registered-at: stacks-block-height
      }
    )
    
    (var-set total-employers (+ (var-get total-employers) u1))
    
    (print {
      action: "employer-registered",
      employer: tx-sender,
      company: company-name,
      budget: initial-budget
    })
    
    (ok true)
  )
)

(define-public (update-employer-budget (additional-budget uint))
  (let ((employer-info (unwrap! (map-get? employers tx-sender) err-not-found)))
    (asserts! (not (var-get contract-paused)) (err u210))
    (asserts! (is-eq (get status employer-info) status-active) err-employer-inactive)
    (asserts! (> additional-budget u0) err-invalid-input)
    
    (map-set employers tx-sender
      (merge employer-info {
        total-budget: (+ (get total-budget employer-info) additional-budget),
        available-budget: (+ (get available-budget employer-info) additional-budget)
      })
    )
    
    (print {
      action: "budget-updated",
      employer: tx-sender,
      additional: additional-budget
    })
    
    (ok true)
  )
)

;; Employee functions
(define-public (register-employee
  (employee principal)
  (name (string-utf8 100))
  (role (string-utf8 50))
  (country (string-utf8 50))
)
  (let ((employer-info (unwrap! (map-get? employers tx-sender) err-not-found)))
    (asserts! (not (var-get contract-paused)) (err u210))
    (asserts! (is-eq (get status employer-info) status-active) err-employer-inactive)
    (asserts! (< (get employee-count employer-info) max-employees-per-employer) (err u211))
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (is-none (map-get? employees employee)) err-already-exists)
    
    ;; Register employee
    (map-set employees employee
      {
        name: name,
        role: role,
        country: country,
        employer: tx-sender,
        status: status-active,
        total-received: u0,
        registered-at: stacks-block-height,
        last-payment: u0
      }
    )
    
    ;; Update employer employee count
    (map-set employers tx-sender
      (merge employer-info {
        employee-count: (+ (get employee-count employer-info) u1)
      })
    )
    
    ;; Add employee to employer's list
    (map-set employer-employees 
      {employer: tx-sender, employee-index: (get employee-count employer-info)}
      employee
    )
    
    (var-set total-employees (+ (var-get total-employees) u1))
    
    (print {
      action: "employee-registered",
      employer: tx-sender,
      employee: employee,
      name: name,
      role: role
    })
    
    (ok true)
  )
)

(define-public (update-employee-status (employee principal) (new-status uint))
  (let 
    (
      (employee-info (unwrap! (map-get? employees employee) err-not-found))
      (employer-info (unwrap! (map-get? employers tx-sender) err-not-found))
    )
    (asserts! (not (var-get contract-paused)) (err u210))
    (asserts! (is-eq (get employer employee-info) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status employer-info) status-active) err-employer-inactive)
    (asserts! (or (is-eq new-status status-active) (is-eq new-status status-inactive)) err-invalid-input)
    
    (map-set employees employee
      (merge employee-info {status: new-status})
    )
    
    (print {
      action: "employee-status-updated",
      employer: tx-sender,
      employee: employee,
      status: new-status
    })
    
    (ok true)
  )
)

;; Stipend management functions
(define-public (set-stipend-schedule
  (employee principal)
  (stipend-type (string-utf8 20))
  (amount uint)
  (interval uint)
)
  (let 
    (
      (employee-info (unwrap! (map-get? employees employee) err-not-found))
      (employer-info (unwrap! (map-get? employers tx-sender) err-not-found))
    )
    (asserts! (not (var-get contract-paused)) (err u210))
    (asserts! (is-eq (get employer employee-info) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status employer-info) status-active) err-employer-inactive)
    (asserts! (is-eq (get status employee-info) status-active) err-employee-inactive)
    (asserts! (> amount u0) err-invalid-input)
    (asserts! (>= interval min-payment-interval) err-invalid-schedule)
    (asserts! (> (len stipend-type) u0) err-invalid-input)
    
    ;; Check if employer has sufficient budget for at least one payment
    (asserts! (>= (get available-budget employer-info) amount) err-insufficient-balance)
    
    (map-set stipend-schedules {employee: employee, stipend-type: stipend-type}
      {
        amount: amount,
        interval: interval,
        last-payment: u0,
        next-payment: (+ stacks-block-height u1), ;; Next block
        total-paid: u0,
        active: true
      }
    )
    
    (print {
      action: "stipend-schedule-set",
      employer: tx-sender,
      employee: employee,
      stipend-type: stipend-type,
      amount: amount,
      interval: interval
    })
    
    (ok true)
  )
)

;; Payment processing functions
(define-public (process-single-payment 
  (employee principal) 
  (stipend-type (string-utf8 20))
)
  (let 
    (
      (schedule (unwrap! (map-get? stipend-schedules {employee: employee, stipend-type: stipend-type}) err-not-found))
      (employee-info (unwrap! (map-get? employees employee) err-not-found))
      (employer-info (unwrap! (map-get? employers (get employer employee-info)) err-not-found))
      (payment-id (var-get total-payments))
    )
    (asserts! (not (var-get contract-paused)) (err u210))
    (asserts! (get active schedule) (err u212))
    (asserts! (is-eq (get status employee-info) status-active) err-employee-inactive)
    (asserts! (is-eq (get status employer-info) status-active) err-employer-inactive)
    (asserts! (>= stacks-block-height (get next-payment schedule)) err-payment-not-due)
    (asserts! (>= (get available-budget employer-info) (get amount schedule)) err-insufficient-balance)
    
    ;; Update schedule
    (map-set stipend-schedules {employee: employee, stipend-type: stipend-type}
      (merge schedule {
        last-payment: stacks-block-height,
        next-payment: (+ stacks-block-height (get interval schedule)),
        total-paid: (+ (get total-paid schedule) (get amount schedule))
      })
    )
    
    ;; Update employer budget
    (map-set employers (get employer employee-info)
      (merge employer-info {
        available-budget: (- (get available-budget employer-info) (get amount schedule))
      })
    )
    
    ;; Update employee total received
    (map-set employees employee
      (merge employee-info {
        total-received: (+ (get total-received employee-info) (get amount schedule)),
        last-payment: stacks-block-height
      })
    )
    
    ;; Record payment history
    (map-set payment-history payment-id
      {
        employee: employee,
        employer: (get employer employee-info),
        stipend-type: stipend-type,
        amount: (get amount schedule),
        timestamp: stacks-block-height,
        tx-hash: none
      }
    )
    
    (var-set total-payments (+ payment-id u1))
    
    (print {
      action: "payment-processed",
      payment-id: payment-id,
      employee: employee,
      employer: (get employer employee-info),
      stipend-type: stipend-type,
      amount: (get amount schedule)
    })
    
    (ok payment-id)
  )
)

;; Read-only functions
(define-read-only (get-employer-info (employer principal))
  (map-get? employers employer)
)

(define-read-only (get-employee-info (employee principal))
  (map-get? employees employee)
)

(define-read-only (get-stipend-schedule (employee principal) (stipend-type (string-utf8 20)))
  (map-get? stipend-schedules {employee: employee, stipend-type: stipend-type})
)

(define-read-only (get-payment-info (payment-id uint))
  (map-get? payment-history payment-id)
)

(define-read-only (get-contract-stats)
  {
    total-employers: (var-get total-employers),
    total-employees: (var-get total-employees),
    total-payments: (var-get total-payments),
    paused: (var-get contract-paused)
  }
)

(define-read-only (is-payment-due (employee principal) (stipend-type (string-utf8 20)))
  (match (map-get? stipend-schedules {employee: employee, stipend-type: stipend-type})
    schedule (and 
              (get active schedule)
              (>= stacks-block-height (get next-payment schedule))
            )
    false
  )
)

(define-read-only (get-employee-by-employer (employer principal) (employee-index uint))
  (map-get? employer-employees {employer: employer, employee-index: employee-index})
)

;; Utility functions for checking employment relationship
(define-read-only (is-employee-of-employer (employee principal) (employer principal))
  (match (map-get? employees employee)
    employee-info (is-eq (get employer employee-info) employer)
    false
  )
)

(define-read-only (can-process-payment (employee principal) (stipend-type (string-utf8 20)))
  (match (map-get? stipend-schedules {employee: employee, stipend-type: stipend-type})
    schedule
      (match (map-get? employees employee)
        employee-info
          (match (map-get? employers (get employer employee-info))
            employer-info
              (and 
                (get active schedule)
                (is-eq (get status employee-info) status-active)
                (is-eq (get status employer-info) status-active)
                (>= stacks-block-height (get next-payment schedule))
                (>= (get available-budget employer-info) (get amount schedule))
                (not (var-get contract-paused))
              )
            false
          )
        false
      )
    false
  )
)

;; Initialize contract
(define-private (initialize)
  (begin
    (var-set total-employers u0)
    (var-set total-employees u0)
    (var-set total-payments u0)
    (var-set contract-paused false)
    (ok true)
  )
)

;; Call initialization
(initialize)

;; title: remote-payroll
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


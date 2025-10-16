;; RemotePay Token Contract
;; SIP-010 compliant fungible token for remote work stipend payments

;; Define the fungible token
(define-fungible-token remotepay-token u1000000000000000) ;; 1 billion tokens with 6 decimals

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-recipient (err u105))
(define-constant token-name "RemotePay Token")
(define-constant token-symbol "RPAY")
(define-constant token-decimals u6)
(define-constant max-supply u1000000000000000) ;; 1 billion tokens

;; Data variables
(define-data-var token-uri (optional (string-utf8 256)) none)
(define-data-var total-supply uint u0)
(define-data-var contract-paused bool false)

;; Maps
(define-map authorized-minters principal bool)
(define-map token-balances principal uint)
(define-map allowances {owner: principal, spender: principal} uint)

;; Authorization functions
(define-public (set-authorized-minter (minter principal) (authorized bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-minters minter authorized))
  )
)

(define-read-only (is-authorized-minter (minter principal))
  (default-to false (map-get? authorized-minters minter))
)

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

;; SIP-010 Standard Functions

(define-public (transfer (amount uint) (from principal) (to principal) (memo (optional (buff 34))))
  (begin
    (asserts! (not (var-get contract-paused)) (err u106))
    (asserts! (or (is-eq tx-sender from) (is-eq contract-caller from)) err-not-token-owner)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (is-eq from to)) err-invalid-recipient)
    (asserts! (>= (ft-get-balance remotepay-token from) amount) err-insufficient-balance)
    
    (try! (ft-transfer? remotepay-token amount from to))
    
    (match memo to-print (print to-print) 0x)
    (print {action: "transfer", from: from, to: to, amount: amount})
    (ok true)
  )
)

(define-read-only (get-name)
  (ok token-name)
)

(define-read-only (get-symbol)
  (ok token-symbol)
)

(define-read-only (get-decimals)
  (ok token-decimals)
)

(define-read-only (get-balance (who principal))
  (ok (ft-get-balance remotepay-token who))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply remotepay-token))
)

(define-read-only (get-token-uri)
  (ok (var-get token-uri))
)

;; Additional token functions

(define-public (set-token-uri (value (optional (string-utf8 256))))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set token-uri value)
    (ok true)
  )
)

;; Mint function for authorized minters
(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (not (var-get contract-paused)) (err u106))
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-minter tx-sender)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= (+ (ft-get-supply remotepay-token) amount) max-supply) (err u107))
    
    (try! (ft-mint? remotepay-token amount recipient))
    (var-set total-supply (+ (var-get total-supply) amount))
    
    (print {action: "mint", recipient: recipient, amount: amount})
    (ok true)
  )
)

;; Burn function
(define-public (burn (amount uint) (owner principal))
  (begin
    (asserts! (not (var-get contract-paused)) (err u106))
    (asserts! (or (is-eq tx-sender owner) (is-eq tx-sender contract-owner)) err-not-token-owner)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= (ft-get-balance remotepay-token owner) amount) err-insufficient-balance)
    
    (try! (ft-burn? remotepay-token amount owner))
    (var-set total-supply (- (var-get total-supply) amount))
    
    (print {action: "burn", owner: owner, amount: amount})
    (ok true)
  )
)

;; Allowance functions for approval-based transfers
(define-public (approve (spender principal) (amount uint))
  (begin
    (asserts! (not (var-get contract-paused)) (err u106))
    (asserts! (not (is-eq tx-sender spender)) err-invalid-recipient)
    
    (map-set allowances {owner: tx-sender, spender: spender} amount)
    
    (print {action: "approve", owner: tx-sender, spender: spender, amount: amount})
    (ok true)
  )
)

(define-read-only (get-allowance (owner principal) (spender principal))
  (ok (default-to u0 (map-get? allowances {owner: owner, spender: spender})))
)

(define-public (transfer-from (owner principal) (recipient principal) (amount uint))
  (begin
    (asserts! (not (var-get contract-paused)) (err u106))
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (is-eq owner recipient)) err-invalid-recipient)
    
    (let ((current-allowance (default-to u0 (map-get? allowances {owner: owner, spender: tx-sender}))))
      (asserts! (>= current-allowance amount) (err u108)) ;; Insufficient allowance
      (asserts! (>= (ft-get-balance remotepay-token owner) amount) err-insufficient-balance)
      
      (try! (ft-transfer? remotepay-token amount owner recipient))
      (map-set allowances {owner: owner, spender: tx-sender} (- current-allowance amount))
      
      (print {action: "transfer-from", owner: owner, spender: tx-sender, recipient: recipient, amount: amount})
      (ok true)
    )
  )
)

;; Batch transfer function for payroll efficiency
(define-public (transfer-many (transfers (list 200 {to: principal, amount: uint, memo: (optional (buff 34))})))
  (begin
    (asserts! (not (var-get contract-paused)) (err u106))
    (fold check-transfer-many transfers (ok true))
  )
)

(define-private (check-transfer-many 
  (transfer-info {to: principal, amount: uint, memo: (optional (buff 34))})
  (prior-result (response bool uint))
)
  (match prior-result
    success (transfer (get amount transfer-info) tx-sender (get to transfer-info) (get memo transfer-info))
    error prior-result
  )
)

;; Utility functions
(define-read-only (get-balance-or-default (who principal))
  (ft-get-balance remotepay-token who)
)

(define-read-only (has-minimum-balance (who principal) (minimum uint))
  (>= (ft-get-balance remotepay-token who) minimum)
)

;; Initialize contract with initial mint to owner
(define-private (initialize)
  (begin
    ;; Mint initial supply to contract owner for distribution
    (try! (ft-mint? remotepay-token u100000000000000 contract-owner)) ;; 100M tokens initially
    (var-set total-supply u100000000000000)
    (ok true)
  )
)

;; Call initialization on contract deployment
(initialize)

;; title: remotepay-token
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


;; ===========================
;; SIP-010 Trait Definition
;; ===========================
(define-trait sip-010-trait
  (
    (transfer (uint principal principal (optional (buff 34))) (response bool uint))
    (get-name () (response (string-ascii 32) uint))
    (get-symbol () (response (string-ascii 32) uint))
    (get-decimals () (response uint uint))
    (get-balance (principal) (response uint uint))
    (get-total-supply () (response uint uint))
    (get-token-uri () (response (optional (string-utf8 256)) uint))
  )
)

;; ===========================
;; Constants
;; ===========================
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY        (err u100))
(define-constant ERR-NOT-ENOUGH-FUNDS  (err u101))
(define-constant ERR-INVALID-AMOUNT    (err u102))
(define-constant ERR-ALLOWANCE-TOO-LOW (err u103))
(define-constant ERR-SAME-SENDER       (err u104))
(define-constant ERR-NOT-AUTHORIZED    (err u105))

;; ===========================
;; Token Metadata
;; ===========================
(define-fungible-token aurum-token)

(define-data-var token-name     (string-ascii 32)        "Aurum")
(define-data-var token-symbol   (string-ascii 32)        "AUR")
(define-data-var token-decimals uint                     u6)
(define-data-var token-uri      (optional (string-utf8 256)) (some u"https://veldt.finance/aurum/metadata.json"))
(define-data-var total-minted   uint                     u0)
(define-data-var total-burned   uint                     u0)

;; ===========================
;; Allowance Map
;; ===========================
(define-map allowances
  { owner: principal, spender: principal }
  { amount: uint }
)

;; ===========================
;; SIP-010 Read Functions
;; ===========================
(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-token-uri)
  (ok (var-get token-uri))
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance aurum-token account))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply aurum-token))
)

;; ===========================
;; Allowance Read Functions
;; ===========================
(define-read-only (get-allowance (owner principal) (spender principal))
  (default-to u0
    (get amount (map-get? allowances { owner: owner, spender: spender }))
  )
)

(define-read-only (get-total-minted) (ok (var-get total-minted)))
(define-read-only (get-total-burned) (ok (var-get total-burned)))

;; ===========================
;; SIP-010 Transfer
;; ===========================
(define-public (transfer
    (amount    uint)
    (sender    principal)
    (recipient principal)
    (memo      (optional (buff 34)))
  )
  (begin
    (asserts! (> amount u0)              ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq sender recipient)) ERR-SAME-SENDER)
    (asserts! (is-eq tx-sender sender)   ERR-NOT-AUTHORIZED)
    (try! (ft-transfer? aurum-token amount sender recipient))
    (match memo m (print m) 0x)
    (ok true)
  )
)

;; ===========================
;; Approve / Transfer-From
;; ===========================
(define-public (approve (spender principal) (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (map-set allowances
      { owner: tx-sender, spender: spender }
      { amount: amount }
    )
    (ok true)
  )
)

(define-public (transfer-from
    (amount    uint)
    (owner     principal)
    (recipient principal)
  )
  (let (
    (current-allowance (get-allowance owner tx-sender))
  )
    (asserts! (> amount u0)                          ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq owner recipient))          ERR-SAME-SENDER)
    (asserts! (>= current-allowance amount)          ERR-ALLOWANCE-TOO-LOW)
    (try! (ft-transfer? aurum-token amount owner recipient))
    (map-set allowances
      { owner: owner, spender: tx-sender }
      { amount: (- current-allowance amount) }
    )
    (ok true)
  )
)

;; ===========================
;; Mint / Burn (Owner Only)
;; ===========================
(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> amount u0)                    ERR-INVALID-AMOUNT)
    (try! (ft-mint? aurum-token amount recipient))
    (var-set total-minted (+ (var-get total-minted) amount))
    (ok true)
  )
)

(define-public (burn (amount uint) (holder principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> amount u0)                    ERR-INVALID-AMOUNT)
    (asserts! (>= (ft-get-balance aurum-token holder) amount) ERR-NOT-ENOUGH-FUNDS)
    (try! (ft-burn? aurum-token amount holder))
    (var-set total-burned (+ (var-get total-burned) amount))
    (ok true)
  )
)

;; ===========================
;; Admin: Update URI
;; ===========================
(define-public (set-token-uri (new-uri (string-utf8 256)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (var-set token-uri (some new-uri))
    (ok true)
  )
)
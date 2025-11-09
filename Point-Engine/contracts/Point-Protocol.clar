;; Loyalty Points Token Smart Contract
;; A fungible token for customer loyalty rewards

;; Define the token
(define-fungible-token loyalty-points)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-merchant-not-found (err u104))
(define-constant err-merchant-exists (err u105))
(define-constant err-merchant-inactive (err u106))
(define-constant err-invalid-principal (err u107))
(define-constant err-invalid-name (err u108))

;; Data Variables
(define-data-var token-name (string-ascii 32) "Loyalty Points")
(define-data-var token-symbol (string-ascii 10) "LOYAL")
(define-data-var token-decimals uint u6)
(define-data-var total-supply uint u0)

;; Data Maps
(define-map merchants 
  principal 
  {
    name: (string-ascii 50),
    active: bool,
    points-issued: uint,
    points-redeemed: uint
  }
)

(define-map redemption-history
  {user: principal, nonce: uint}
  {
    merchant: principal,
    amount: uint,
    block-height: uint,
    timestamp: uint
  }
)

(define-map user-nonce principal uint)

;; Private Functions

(define-private (get-next-nonce (user principal))
  (let ((current-nonce (default-to u0 (map-get? user-nonce user))))
    (begin
      (map-set user-nonce user (+ current-nonce u1))
      current-nonce
    )
  )
)

(define-private (is-valid-principal (account principal))
  (is-standard account)
)

(define-private (is-valid-name (name (string-ascii 50)))
  (> (len name) u0)
)

;; Read-only Functions

(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance loyalty-points account))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply loyalty-points))
)

(define-read-only (get-merchant-info (merchant principal))
  (ok (map-get? merchants merchant))
)

(define-read-only (get-redemption (user principal) (nonce uint))
  (ok (map-get? redemption-history {user: user, nonce: nonce}))
)

(define-read-only (get-user-nonce (user principal))
  (ok (default-to u0 (map-get? user-nonce user)))
)

;; Public Functions

;; Register a new merchant (only contract owner)
(define-public (register-merchant (merchant principal) (name (string-ascii 50)))
  (let ((validated-name name))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      (asserts! (is-valid-principal merchant) err-invalid-principal)
      (asserts! (is-valid-name validated-name) err-invalid-name)
      (asserts! (is-none (map-get? merchants merchant)) err-merchant-exists)
      (ok (map-set merchants merchant {
        name: validated-name,
        active: true,
        points-issued: u0,
        points-redeemed: u0
      }))
    )
  )
)

;; Deactivate a merchant
(define-public (deactivate-merchant (merchant principal))
  (let ((merchant-data (unwrap! (map-get? merchants merchant) err-merchant-not-found)))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      (asserts! (is-valid-principal merchant) err-invalid-principal)
      (ok (map-set merchants merchant (merge merchant-data {active: false})))
    )
  )
)

;; Activate a merchant
(define-public (activate-merchant (merchant principal))
  (let ((merchant-data (unwrap! (map-get? merchants merchant) err-merchant-not-found)))
    (begin
      (asserts! (is-eq tx-sender contract-owner) err-owner-only)
      (asserts! (is-valid-principal merchant) err-invalid-principal)
      (ok (map-set merchants merchant (merge merchant-data {active: true})))
    )
  )
)

;; Issue loyalty points to a customer (merchants only)
(define-public (issue-points (recipient principal) (amount uint))
  (let (
    (merchant-data (unwrap! (map-get? merchants tx-sender) err-not-authorized))
  )
    (begin
      (asserts! (> amount u0) err-invalid-amount)
      (asserts! (get active merchant-data) err-merchant-inactive)
      (asserts! (is-valid-principal recipient) err-invalid-principal)
      (try! (ft-mint? loyalty-points amount recipient))
      (map-set merchants tx-sender (merge merchant-data {
        points-issued: (+ (get points-issued merchant-data) amount)
      }))
      (ok true)
    )
  )
)

;; Transfer points between users
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-authorized)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-valid-principal recipient) err-invalid-principal)
    (try! (ft-transfer? loyalty-points amount sender recipient))
    (match memo to-print (print to-print) 0x)
    (ok true)
  )
)

;; Redeem points at a merchant
(define-public (redeem-points (merchant principal) (amount uint))
  (let (
    (merchant-data (unwrap! (map-get? merchants merchant) err-merchant-not-found))
    (user-balance (ft-get-balance loyalty-points tx-sender))
    (nonce (get-next-nonce tx-sender))
  )
    (begin
      (asserts! (> amount u0) err-invalid-amount)
      (asserts! (get active merchant-data) err-merchant-inactive)
      (asserts! (>= user-balance amount) err-insufficient-balance)
      (asserts! (is-valid-principal merchant) err-invalid-principal)
      (try! (ft-burn? loyalty-points amount tx-sender))
      (map-set merchants merchant (merge merchant-data {
        points-redeemed: (+ (get points-redeemed merchant-data) amount)
      }))
      (map-set redemption-history 
        {user: tx-sender, nonce: nonce}
        {
          merchant: merchant,
          amount: amount,
          block-height: stacks-block-height,
          timestamp: stacks-block-height
        }
      )
      (ok nonce)
    )
  )
)

;; Burn points (users can burn their own points)
(define-public (burn (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= (ft-get-balance loyalty-points tx-sender) amount) err-insufficient-balance)
    (try! (ft-burn? loyalty-points amount tx-sender))
    (ok true)
  )
)

;; Admin function to mint points (owner only, for promotions)
(define-public (mint-promotional-points (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-valid-principal recipient) err-invalid-principal)
    (try! (ft-mint? loyalty-points amount recipient))
    (ok true)
  )
)

;; Initialize contract (optional, for setup)
(begin
  (print {
    message: "Loyalty Points Token Contract Deployed",
    owner: contract-owner,
    name: (var-get token-name),
    symbol: (var-get token-symbol)
  })
)
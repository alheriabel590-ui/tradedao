;; TradeDAO Trade Finance Contract
;; Manages tokenized letters of credit and cross-border trade agreements

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-TRADE-NOT-FOUND (err u1002))
(define-constant ERR-INVALID-AMOUNT (err u1003))
(define-constant ERR-TRADE-EXPIRED (err u1004))
(define-constant ERR-INSUFFICIENT-FUNDS (err u1005))
(define-constant ERR-INVALID-STATUS (err u1006))
(define-constant ERR-DOCUMENT-MISSING (err u1007))
(define-constant ERR-LC-NOT-FOUND (err u1008))
(define-constant ERR-ALREADY-SUBMITTED (err u1009))
(define-constant ERR-INVALID-HASH (err u1010))
(define-constant ERR-MIN-AMOUNT (err u1011))

;; Contract deployer
(define-constant CONTRACT-DEPLOYER tx-sender)

;; Trade status constants
(define-constant TRADE-STATUS-PENDING u0)
(define-constant TRADE-STATUS-ACTIVE u1)
(define-constant TRADE-STATUS-DOCUMENTS-SUBMITTED u2)
(define-constant TRADE-STATUS-COMPLETED u3)
(define-constant TRADE-STATUS-DISPUTED u4)
(define-constant TRADE-STATUS-CANCELLED u5)

;; Letter of Credit status constants
(define-constant LC-STATUS-PENDING u0)
(define-constant LC-STATUS-ISSUED u1)
(define-constant LC-STATUS-CONFIRMED u2)
(define-constant LC-STATUS-EXPIRED u3)
(define-constant LC-STATUS-CLAIMED u4)

;; System parameters
(define-data-var minimum-trade-amount uint u100000) ;; 0.1 STX minimum
(define-data-var platform-fee-rate uint u250) ;; 2.5% fee rate (250/10000)
(define-data-var document-verification-period uint u1440) ;; 10 days in blocks
(define-data-var trade-counter uint u0)
(define-data-var lc-counter uint u0)

;; Data structures
(define-map trade-agreements uint {
  buyer: principal,
  seller: principal,
  amount: uint,
  required-documents: (string-utf8 500),
  status: uint,
  created-at: uint,
  expires-at: uint,
  documents-hash: (optional (buff 32)),
  lc-id: (optional uint)
})

(define-map letters-of-credit uint {
  trade-id: uint,
  issuing-bank: principal,
  beneficiary: principal,
  amount: uint,
  requirements: (string-utf8 500),
  status: uint,
  issued-at: uint,
  expires-at: uint,
  conditions-met: bool
})

(define-map trade-documents uint {
  trade-id: uint,
  submitter: principal,
  document-hash: (buff 32),
  document-type: (string-utf8 100),
  submitted-at: uint,
  verified: bool
})

(define-map escrow-balances uint uint)
(define-map trade-participants uint (list 10 principal))
(define-map user-trade-history principal (list 50 uint))
(define-map platform-fees principal uint)

;; SIP-010 token trait for trade tokens
(define-fungible-token trade-token)

;; Events
(define-data-var last-event-id uint u0)

;; Read-only functions
(define-read-only (get-trade-agreement (trade-id uint))
  (map-get? trade-agreements trade-id)
)

(define-read-only (get-letter-of-credit (lc-id uint))
  (map-get? letters-of-credit lc-id)
)

(define-read-only (get-trade-documents (doc-id uint))
  (map-get? trade-documents doc-id)
)

(define-read-only (get-escrow-balance (trade-id uint))
  (default-to u0 (map-get? escrow-balances trade-id))
)

(define-read-only (get-user-trades (user principal))
  (default-to (list) (map-get? user-trade-history user))
)

(define-read-only (get-platform-fees (user principal))
  (default-to u0 (map-get? platform-fees user))
)

(define-read-only (get-minimum-trade-amount)
  (var-get minimum-trade-amount)
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

(define-read-only (get-trade-counter)
  (var-get trade-counter)
)

(define-read-only (get-lc-counter)
  (var-get lc-counter)
)

;; Private functions
(define-private (is-authorized (user principal))
  (or (is-eq user CONTRACT-DEPLOYER)
      (is-eq user tx-sender)
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (add-to-user-history (user principal) (trade-id uint))
  (let (
    (current-history (get-user-trades user))
    (new-history (unwrap! (as-max-len? (append current-history trade-id) u50) (err u500)))
  )
    (map-set user-trade-history user new-history)
    (ok true)
  )
)

(define-private (validate-trade-amount (amount uint))
  (>= amount (var-get minimum-trade-amount))
)

(define-private (is-trade-expired (trade-id uint))
  (match (map-get? trade-agreements trade-id)
    trade-data (> stacks-block-height (get expires-at trade-data))
    true
  )
)

;; Public functions
(define-public (create-trade-agreement 
  (seller principal) 
  (amount uint) 
  (required-documents (string-utf8 500)) 
  (duration-blocks uint)
)
  (let (
    (trade-id (+ (var-get trade-counter) u1))
    (expires-at (+ stacks-block-height duration-blocks))
    (platform-fee (calculate-platform-fee amount))
    (escrow-amount (+ amount platform-fee))
  )
    (asserts! (validate-trade-amount amount) ERR-MIN-AMOUNT)
    (asserts! (> duration-blocks u0) ERR-INVALID-AMOUNT)
    
    ;; Transfer funds to escrow
    (try! (stx-transfer? escrow-amount tx-sender (as-contract tx-sender)))
    
    ;; Create trade agreement
    (map-set trade-agreements trade-id {
      buyer: tx-sender,
      seller: seller,
      amount: amount,
      required-documents: required-documents,
      status: TRADE-STATUS-PENDING,
      created-at: stacks-block-height,
      expires-at: expires-at,
      documents-hash: none,
      lc-id: none
    })
    
    ;; Set escrow balance
    (map-set escrow-balances trade-id escrow-amount)
    
    ;; Update counters and history
    (var-set trade-counter trade-id)
    (try! (add-to-user-history tx-sender trade-id))
    (try! (add-to-user-history seller trade-id))
    
    ;; Mint trade tokens to buyer
    (try! (ft-mint? trade-token amount tx-sender))
    
    (ok trade-id)
  )
)

(define-public (issue-letter-of-credit 
  (trade-id uint) 
  (beneficiary principal) 
  (lc-amount uint) 
  (requirements (string-utf8 500))
  (duration-blocks uint)
)
  (let (
    (lc-id (+ (var-get lc-counter) u1))
    (expires-at (+ stacks-block-height duration-blocks))
    (trade-data (unwrap! (map-get? trade-agreements trade-id) ERR-TRADE-NOT-FOUND))
  )
    (asserts! (is-eq (get status trade-data) TRADE-STATUS-PENDING) ERR-INVALID-STATUS)
    (asserts! (>= lc-amount (get amount trade-data)) ERR-INVALID-AMOUNT)
    (asserts! (not (is-trade-expired trade-id)) ERR-TRADE-EXPIRED)
    
    ;; Create letter of credit
    (map-set letters-of-credit lc-id {
      trade-id: trade-id,
      issuing-bank: tx-sender,
      beneficiary: beneficiary,
      amount: lc-amount,
      requirements: requirements,
      status: LC-STATUS-ISSUED,
      issued-at: stacks-block-height,
      expires-at: expires-at,
      conditions-met: false
    })
    
    ;; Update trade agreement with LC reference
    (map-set trade-agreements trade-id
      (merge trade-data {
        status: TRADE-STATUS-ACTIVE,
        lc-id: (some lc-id)
      })
    )
    
    ;; Update LC counter
    (var-set lc-counter lc-id)
    
    (ok lc-id)
  )
)

(define-public (submit-trade-documents 
  (trade-id uint) 
  (document-hash (buff 32)) 
  (document-type (string-utf8 100))
)
  (let (
    (trade-data (unwrap! (map-get? trade-agreements trade-id) ERR-TRADE-NOT-FOUND))
    (doc-id (+ trade-id (* u1000000 stacks-block-height))) ;; Unique document ID
  )
    (asserts! (is-eq tx-sender (get seller trade-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status trade-data) TRADE-STATUS-ACTIVE) ERR-INVALID-STATUS)
    (asserts! (not (is-trade-expired trade-id)) ERR-TRADE-EXPIRED)
    (asserts! (> (len document-hash) u0) ERR-INVALID-HASH)
    
    ;; Store document
    (map-set trade-documents doc-id {
      trade-id: trade-id,
      submitter: tx-sender,
      document-hash: document-hash,
      document-type: document-type,
      submitted-at: stacks-block-height,
      verified: false
    })
    
    ;; Update trade status
    (map-set trade-agreements trade-id
      (merge trade-data {
        status: TRADE-STATUS-DOCUMENTS-SUBMITTED,
        documents-hash: (some document-hash)
      })
    )
    
    (ok doc-id)
  )
)

(define-public (verify-and-complete-trade (trade-id uint))
  (let (
    (trade-data (unwrap! (map-get? trade-agreements trade-id) ERR-TRADE-NOT-FOUND))
    (escrow-amount (get-escrow-balance trade-id))
    (platform-fee (calculate-platform-fee (get amount trade-data)))
    (seller-payment (- escrow-amount platform-fee))
    (lc-id (unwrap! (get lc-id trade-data) ERR-LC-NOT-FOUND))
    (lc-data (unwrap! (map-get? letters-of-credit lc-id) ERR-LC-NOT-FOUND))
  )
    (asserts! (is-eq (get status trade-data) TRADE-STATUS-DOCUMENTS-SUBMITTED) ERR-INVALID-STATUS)
    (asserts! (not (is-trade-expired trade-id)) ERR-TRADE-EXPIRED)
    (asserts! (is-some (get documents-hash trade-data)) ERR-DOCUMENT-MISSING)
    
    ;; Update LC to claimed status
    (map-set letters-of-credit lc-id
      (merge lc-data {
        status: LC-STATUS-CLAIMED,
        conditions-met: true
      })
    )
    
    ;; Complete trade
    (map-set trade-agreements trade-id
      (merge trade-data {
        status: TRADE-STATUS-COMPLETED
      })
    )
    
    ;; Transfer funds from escrow to seller
    (try! (as-contract (stx-transfer? seller-payment tx-sender (get seller trade-data))))
    
    ;; Pay platform fee to contract deployer
    (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT-DEPLOYER)))
    
    ;; Update platform fee tracking
    (map-set platform-fees (get seller trade-data) 
      (+ (get-platform-fees (get seller trade-data)) platform-fee))
    
    ;; Burn trade tokens from buyer
    (try! (ft-burn? trade-token (get amount trade-data) (get buyer trade-data)))
    
    ;; Clear escrow
    (map-delete escrow-balances trade-id)
    
    (ok true)
  )
)

(define-public (cancel-trade (trade-id uint))
  (let (
    (trade-data (unwrap! (map-get? trade-agreements trade-id) ERR-TRADE-NOT-FOUND))
    (escrow-amount (get-escrow-balance trade-id))
  )
    (asserts! (is-eq tx-sender (get buyer trade-data)) ERR-NOT-AUTHORIZED)
    (asserts! (or 
                (is-eq (get status trade-data) TRADE-STATUS-PENDING)
                (is-trade-expired trade-id)
              ) ERR-INVALID-STATUS)
    
    ;; Update trade status
    (map-set trade-agreements trade-id
      (merge trade-data {
        status: TRADE-STATUS-CANCELLED
      })
    )
    
    ;; Return escrow to buyer
    (try! (as-contract (stx-transfer? escrow-amount tx-sender (get buyer trade-data))))
    
    ;; Burn trade tokens
    (try! (ft-burn? trade-token (get amount trade-data) (get buyer trade-data)))
    
    ;; Clear escrow
    (map-delete escrow-balances trade-id)
    
    (ok true)
  )
)

(define-public (dispute-trade (trade-id uint) (reason (string-utf8 500)))
  (let (
    (trade-data (unwrap! (map-get? trade-agreements trade-id) ERR-TRADE-NOT-FOUND))
  )
    (asserts! (or 
                (is-eq tx-sender (get buyer trade-data))
                (is-eq tx-sender (get seller trade-data))
              ) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq (get status trade-data) TRADE-STATUS-COMPLETED)) ERR-INVALID-STATUS)
    (asserts! (not (is-eq (get status trade-data) TRADE-STATUS-CANCELLED)) ERR-INVALID-STATUS)
    
    ;; Mark trade as disputed
    (map-set trade-agreements trade-id
      (merge trade-data {
        status: TRADE-STATUS-DISPUTED
      })
    )
    
    (ok true)
  )
)

;; Administrative functions
(define-public (update-minimum-trade-amount (new-amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-DEPLOYER) ERR-NOT-AUTHORIZED)
    (var-set minimum-trade-amount new-amount)
    (ok true)
  )
)

(define-public (update-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-DEPLOYER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR-INVALID-AMOUNT) ;; Max 10% fee
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

;; title: trade-finance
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


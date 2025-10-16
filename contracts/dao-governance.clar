;; TradeDAO Governance Contract
;; Manages DAO voting, proposals, and dispute resolution for trade finance

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u2001))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u2002))
(define-constant ERR-INVALID-VOTING-PERIOD (err u2003))
(define-constant ERR-PROPOSAL-EXPIRED (err u2004))
(define-constant ERR-ALREADY-VOTED (err u2005))
(define-constant ERR-INSUFFICIENT-TOKENS (err u2006))
(define-constant ERR-PROPOSAL-NOT-ACTIVE (err u2007))
(define-constant ERR-PROPOSAL-NOT-PASSED (err u2008))
(define-constant ERR-ALREADY-EXECUTED (err u2009))
(define-constant ERR-DISPUTE-NOT-FOUND (err u2010))
(define-constant ERR-INVALID-THRESHOLD (err u2011))

;; Contract deployer
(define-constant CONTRACT-DEPLOYER tx-sender)

;; Proposal status constants
(define-constant PROPOSAL-STATUS-ACTIVE u0)
(define-constant PROPOSAL-STATUS-PASSED u1)
(define-constant PROPOSAL-STATUS-FAILED u2)
(define-constant PROPOSAL-STATUS-EXECUTED u3)
(define-constant PROPOSAL-STATUS-CANCELLED u4)

;; Dispute status constants
(define-constant DISPUTE-STATUS-OPEN u0)
(define-constant DISPUTE-STATUS-VOTING u1)
(define-constant DISPUTE-STATUS-RESOLVED u2)
(define-constant DISPUTE-STATUS-APPEALED u3)

;; Voting constants
(define-constant VOTE-YES u1)
(define-constant VOTE-NO u2)
(define-constant VOTE-ABSTAIN u3)

;; System parameters
(define-data-var min-proposal-threshold uint u1000000) ;; 1 STX worth of tokens minimum
(define-data-var voting-period-blocks uint u1440) ;; 10 days default
(define-data-var quorum-threshold uint u5000) ;; 50% quorum (5000/10000)
(define-data-var approval-threshold uint u5100) ;; 51% approval (5100/10000)
(define-data-var proposal-counter uint u0)
(define-data-var dispute-counter uint u0)
(define-data-var total-governance-tokens uint u0)

;; Governance token (SIP-010)
(define-fungible-token governance-token)

;; Data structures
(define-map proposals uint {
  proposer: principal,
  title: (string-utf8 200),
  description: (string-utf8 1000),
  proposal-type: uint,
  target-value: uint,
  status: uint,
  votes-for: uint,
  votes-against: uint,
  votes-abstain: uint,
  created-at: uint,
  voting-ends-at: uint,
  executed-at: (optional uint)
})

(define-map proposal-votes {proposal-id: uint, voter: principal} {
  vote: uint,
  voting-power: uint,
  voted-at: uint
})

(define-map disputes uint {
  trade-id: uint,
  plaintiff: principal,
  defendant: principal,
  reason: (string-utf8 1000),
  evidence-hash: (optional (buff 32)),
  status: uint,
  created-at: uint,
  resolution: (optional (string-utf8 500)),
  arbitrator: (optional principal),
  votes-for-plaintiff: uint,
  votes-for-defendant: uint
})

(define-map dispute-votes {dispute-id: uint, voter: principal} {
  vote-for: uint, ;; 1 for plaintiff, 2 for defendant
  voting-power: uint,
  voted-at: uint
})

(define-map governance-balances principal uint)
(define-map delegation-power principal principal) ;; delegator -> delegate
(define-map total-delegated-power principal uint)
(define-map proposal-execution-queue uint uint) ;; proposal-id -> execution-block

;; Proposal type constants
(define-constant PROPOSAL-TYPE-PARAMETER-UPDATE u1)
(define-constant PROPOSAL-TYPE-FEE-UPDATE u2)
(define-constant PROPOSAL-TYPE-EMERGENCY-ACTION u3)
(define-constant PROPOSAL-TYPE-TREASURY u4)
(define-constant PROPOSAL-TYPE-UPGRADE u5)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes dispute-id)
)

(define-read-only (get-dispute-vote (dispute-id uint) (voter principal))
  (map-get? dispute-votes {dispute-id: dispute-id, voter: voter})
)

(define-read-only (get-governance-balance (user principal))
  (default-to u0 (map-get? governance-balances user))
)

(define-read-only (get-voting-power (user principal))
  (+ (get-governance-balance user)
     (default-to u0 (map-get? total-delegated-power user))
  )
)

(define-read-only (get-delegation (delegator principal))
  (map-get? delegation-power delegator)
)

(define-read-only (get-total-governance-tokens)
  (var-get total-governance-tokens)
)

(define-read-only (get-quorum-threshold)
  (var-get quorum-threshold)
)

(define-read-only (get-approval-threshold)
  (var-get approval-threshold)
)

(define-read-only (get-proposal-counter)
  (var-get proposal-counter)
)

(define-read-only (get-dispute-counter)
  (var-get dispute-counter)
)

(define-read-only (calculate-quorum-met (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data 
      (let (
        (total-votes (+ (+ (get votes-for proposal-data) (get votes-against proposal-data)) (get votes-abstain proposal-data)))
        (required-quorum (/ (* (var-get total-governance-tokens) (var-get quorum-threshold)) u10000))
      )
        (>= total-votes required-quorum)
      )
    false
  )
)

(define-read-only (calculate-proposal-passed (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data 
      (let (
        (total-decisive-votes (+ (get votes-for proposal-data) (get votes-against proposal-data)))
        (required-approval (/ (* total-decisive-votes (var-get approval-threshold)) u10000))
      )
        (and (calculate-quorum-met proposal-id)
             (>= (get votes-for proposal-data) required-approval))
      )
    false
  )
)

;; Private functions
(define-private (is-proposal-active (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal-data 
      (and (is-eq (get status proposal-data) PROPOSAL-STATUS-ACTIVE)
           (<= stacks-block-height (get voting-ends-at proposal-data)))
    false
  )
)

(define-private (update-delegated-power (delegator principal) (delegate principal) (amount uint) (is-increase bool))
  (let (
    (current-delegated (default-to u0 (map-get? total-delegated-power delegate)))
  )
    (if is-increase
      (map-set total-delegated-power delegate (+ current-delegated amount))
      (map-set total-delegated-power delegate (- current-delegated amount))
    )
    (ok true)
  )
)

;; Governance token management
(define-public (mint-governance-tokens (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-DEPLOYER) ERR-NOT-AUTHORIZED)
    (try! (ft-mint? governance-token amount recipient))
    (map-set governance-balances recipient 
      (+ (get-governance-balance recipient) amount))
    (var-set total-governance-tokens 
      (+ (var-get total-governance-tokens) amount))
    (ok true)
  )
)

(define-public (transfer-governance-tokens (recipient principal) (amount uint))
  (let (
    (sender-balance (get-governance-balance tx-sender))
  )
    (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-TOKENS)
    (try! (ft-transfer? governance-token amount tx-sender recipient))
    (map-set governance-balances tx-sender (- sender-balance amount))
    (map-set governance-balances recipient 
      (+ (get-governance-balance recipient) amount))
    (ok true)
  )
)

(define-public (delegate-voting-power (delegate principal))
  (let (
    (delegator-balance (get-governance-balance tx-sender))
    (current-delegate (map-get? delegation-power tx-sender))
  )
    (asserts! (> delegator-balance u0) ERR-INSUFFICIENT-TOKENS)
    (asserts! (not (is-eq tx-sender delegate)) ERR-NOT-AUTHORIZED)
    
    ;; Remove existing delegation if any
    (match current-delegate
      existing-delegate (unwrap! (update-delegated-power tx-sender existing-delegate delegator-balance false) (err u999))
      true
    )
    
    ;; Set new delegation
    (map-set delegation-power tx-sender delegate)
    (unwrap! (update-delegated-power tx-sender delegate delegator-balance true) (err u999))
    
    (ok true)
  )
)

(define-public (revoke-delegation)
  (match (map-get? delegation-power tx-sender)
    delegate 
      (let (
        (delegator-balance (get-governance-balance tx-sender))
      )
        (unwrap! (update-delegated-power tx-sender delegate delegator-balance false) (err u999))
        (map-delete delegation-power tx-sender)
        (ok true)
      )
    ERR-NOT-AUTHORIZED
  )
)

;; Proposal functions
(define-public (submit-proposal 
  (title (string-utf8 200))
  (description (string-utf8 1000))
  (proposal-type uint)
  (target-value uint)
  (voting-period uint)
)
  (let (
    (proposal-id (+ (var-get proposal-counter) u1))
    (voting-ends-at (+ stacks-block-height voting-period))
    (proposer-power (get-voting-power tx-sender))
  )
    (asserts! (>= proposer-power (var-get min-proposal-threshold)) ERR-INSUFFICIENT-TOKENS)
    (asserts! (> voting-period u0) ERR-INVALID-VOTING-PERIOD)
    (asserts! (<= voting-period u10080) ERR-INVALID-VOTING-PERIOD) ;; Max 70 days
    
    ;; Create proposal
    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: title,
      description: description,
      proposal-type: proposal-type,
      target-value: target-value,
      status: PROPOSAL-STATUS-ACTIVE,
      votes-for: u0,
      votes-against: u0,
      votes-abstain: u0,
      created-at: stacks-block-height,
      voting-ends-at: voting-ends-at,
      executed-at: none
    })
    
    ;; Update counter
    (var-set proposal-counter proposal-id)
    
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote uint))
  (let (
    (voter-power (get-voting-power tx-sender))
    (proposal-data (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
  )
    (asserts! (is-proposal-active proposal-id) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (> voter-power u0) ERR-INSUFFICIENT-TOKENS)
    (asserts! (is-none (map-get? proposal-votes {proposal-id: proposal-id, voter: tx-sender})) ERR-ALREADY-VOTED)
    (asserts! (or (is-eq vote VOTE-YES) (is-eq vote VOTE-NO) (is-eq vote VOTE-ABSTAIN)) ERR-NOT-AUTHORIZED)
    
    ;; Record vote
    (map-set proposal-votes {proposal-id: proposal-id, voter: tx-sender} {
      vote: vote,
      voting-power: voter-power,
      voted-at: stacks-block-height
    })
    
    ;; Update proposal vote counts
    (map-set proposals proposal-id
      (merge proposal-data {
        votes-for: (if (is-eq vote VOTE-YES) (+ (get votes-for proposal-data) voter-power) (get votes-for proposal-data)),
        votes-against: (if (is-eq vote VOTE-NO) (+ (get votes-against proposal-data) voter-power) (get votes-against proposal-data)),
        votes-abstain: (if (is-eq vote VOTE-ABSTAIN) (+ (get votes-abstain proposal-data) voter-power) (get votes-abstain proposal-data))
      })
    )
    
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal-data (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
  )
    (asserts! (is-eq (get status proposal-data) PROPOSAL-STATUS-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (> stacks-block-height (get voting-ends-at proposal-data)) ERR-PROPOSAL-NOT-ACTIVE)
    
    ;; Determine outcome
    (let (
      (passed (calculate-proposal-passed proposal-id))
      (new-status (if passed PROPOSAL-STATUS-PASSED PROPOSAL-STATUS-FAILED))
    )
      (map-set proposals proposal-id
        (merge proposal-data {
          status: new-status
        })
      )
      
      ;; Queue for execution if passed
      (if passed
        (map-set proposal-execution-queue proposal-id (+ stacks-block-height u144)) ;; 1 day delay
        true
      )
      
      (ok passed)
    )
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal-data (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    (execution-block (unwrap! (map-get? proposal-execution-queue proposal-id) ERR-PROPOSAL-NOT-PASSED))
  )
    (asserts! (is-eq (get status proposal-data) PROPOSAL-STATUS-PASSED) ERR-PROPOSAL-NOT-PASSED)
    (asserts! (>= stacks-block-height execution-block) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (is-none (get executed-at proposal-data)) ERR-ALREADY-EXECUTED)
    
    ;; Execute based on proposal type
    (let (
      (proposal-type (get proposal-type proposal-data))
    )
      (if (is-eq proposal-type PROPOSAL-TYPE-PARAMETER-UPDATE)
        (unwrap! (execute-parameter-update proposal-id (get target-value proposal-data)) (err u998))
        (if (is-eq proposal-type PROPOSAL-TYPE-FEE-UPDATE)
          (unwrap! (execute-fee-update proposal-id (get target-value proposal-data)) (err u998))
          (if (is-eq proposal-type PROPOSAL-TYPE-EMERGENCY-ACTION)
            (unwrap! (execute-emergency-action proposal-id) (err u998))
            false ;; Other types not implemented in this version
          )
        )
      )
    )
    
    ;; Mark as executed
    (map-set proposals proposal-id
      (merge proposal-data {
        status: PROPOSAL-STATUS-EXECUTED,
        executed-at: (some stacks-block-height)
      })
    )
    
    ;; Remove from execution queue
    (map-delete proposal-execution-queue proposal-id)
    
    (ok true)
  )
)

;; Proposal execution functions (simplified examples)
(define-private (execute-parameter-update (proposal-id uint) (new-value uint))
  (begin
    ;; Example: Update minimum proposal threshold
    (var-set min-proposal-threshold new-value)
    (ok true)
  )
)

(define-private (execute-fee-update (proposal-id uint) (new-rate uint))
  (begin
    ;; This would integrate with trade-finance contract
    (ok true)
  )
)

(define-private (execute-emergency-action (proposal-id uint))
  (begin
    ;; Emergency pause or similar action
    (ok true)
  )
)

;; Dispute resolution functions
(define-public (create-dispute 
  (trade-id uint)
  (defendant principal)
  (reason (string-utf8 1000))
  (evidence-hash (optional (buff 32)))
)
  (let (
    (dispute-id (+ (var-get dispute-counter) u1))
  )
    (asserts! (> (get-voting-power tx-sender) u0) ERR-INSUFFICIENT-TOKENS)
    
    ;; Create dispute
    (map-set disputes dispute-id {
      trade-id: trade-id,
      plaintiff: tx-sender,
      defendant: defendant,
      reason: reason,
      evidence-hash: evidence-hash,
      status: DISPUTE-STATUS-VOTING,
      created-at: stacks-block-height,
      resolution: none,
      arbitrator: none,
      votes-for-plaintiff: u0,
      votes-for-defendant: u0
    })
    
    ;; Update counter
    (var-set dispute-counter dispute-id)
    
    (ok dispute-id)
  )
)

(define-public (vote-on-dispute (dispute-id uint) (vote-for uint))
  (let (
    (voter-power (get-voting-power tx-sender))
    (dispute-data (unwrap! (map-get? disputes dispute-id) ERR-DISPUTE-NOT-FOUND))
  )
    (asserts! (is-eq (get status dispute-data) DISPUTE-STATUS-VOTING) ERR-PROPOSAL-NOT-ACTIVE)
    (asserts! (> voter-power u0) ERR-INSUFFICIENT-TOKENS)
    (asserts! (is-none (map-get? dispute-votes {dispute-id: dispute-id, voter: tx-sender})) ERR-ALREADY-VOTED)
    (asserts! (or (is-eq vote-for u1) (is-eq vote-for u2)) ERR-NOT-AUTHORIZED) ;; 1 for plaintiff, 2 for defendant
    
    ;; Record vote
    (map-set dispute-votes {dispute-id: dispute-id, voter: tx-sender} {
      vote-for: vote-for,
      voting-power: voter-power,
      voted-at: stacks-block-height
    })
    
    ;; Update dispute vote counts
    (map-set disputes dispute-id
      (merge dispute-data {
        votes-for-plaintiff: (if (is-eq vote-for u1) (+ (get votes-for-plaintiff dispute-data) voter-power) (get votes-for-plaintiff dispute-data)),
        votes-for-defendant: (if (is-eq vote-for u2) (+ (get votes-for-defendant dispute-data) voter-power) (get votes-for-defendant dispute-data))
      })
    )
    
    (ok true)
  )
)

(define-public (resolve-dispute (dispute-id uint) (resolution (string-utf8 500)))
  (let (
    (dispute-data (unwrap! (map-get? disputes dispute-id) ERR-DISPUTE-NOT-FOUND))
  )
    (asserts! (is-eq (get status dispute-data) DISPUTE-STATUS-VOTING) ERR-PROPOSAL-NOT-ACTIVE)
    
    ;; Determine winner based on votes
    (let (
      (plaintiff-wins (> (get votes-for-plaintiff dispute-data) (get votes-for-defendant dispute-data)))
    )
      (map-set disputes dispute-id
        (merge dispute-data {
          status: DISPUTE-STATUS-RESOLVED,
          resolution: (some resolution),
          arbitrator: (some tx-sender)
        })
      )
      
      (ok plaintiff-wins)
    )
  )
)

;; Administrative functions
(define-public (update-voting-parameters 
  (new-quorum-threshold uint)
  (new-approval-threshold uint)
  (new-min-proposal-threshold uint)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-DEPLOYER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-quorum-threshold u10000) ERR-INVALID-THRESHOLD)
    (asserts! (<= new-approval-threshold u10000) ERR-INVALID-THRESHOLD)
    
    (var-set quorum-threshold new-quorum-threshold)
    (var-set approval-threshold new-approval-threshold)
    (var-set min-proposal-threshold new-min-proposal-threshold)
    
    (ok true)
  )
)

;; title: dao-governance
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


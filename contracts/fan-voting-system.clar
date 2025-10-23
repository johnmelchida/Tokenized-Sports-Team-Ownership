;; Fan Voting System - A governance contract for tokenized sports teams
;; Allows token holders to propose and vote on team decisions

;; Error constants
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u101))
(define-constant ERR_VOTING_ENDED (err u102))
(define-constant ERR_ALREADY_VOTED (err u103))
(define-constant ERR_INSUFFICIENT_TOKENS (err u104))
(define-constant ERR_PROPOSAL_ACTIVE (err u105))
(define-constant ERR_INVALID_VOTING_PERIOD (err u106))
(define-constant ERR_CANNOT_DELEGATE_TO_SELF (err u107))
(define-constant ERR_NOT_DELEGATED (err u108))
(define-constant ERR_ALREADY_DELEGATED (err u109))

;; Contract configuration
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MIN_PROPOSAL_TOKENS u1000)

;; Data variables
(define-data-var proposal-counter uint u0)
(define-data-var min-voting-period uint u144)
(define-data-var max-voting-period uint u1008)

;; Data Maps
(define-map proposals
  { proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposer: principal,
    start-height: uint,
    end-height: uint,
    votes-for: uint,
    votes-against: uint,
    executed: bool,
    category: (string-ascii 50)
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, tokens: uint }
)

(define-map voter-participation
  { voter: principal }
  { proposals-voted: uint, total-tokens-used: uint }
)

;; Token balance simulation (in real implementation, this would interface with actual token contract)
(define-map token-balances
  { holder: principal }
  { balance: uint }
)

(define-map delegations
  { delegator: principal }
  { delegate: principal, active: bool }
)

(define-map delegation-power
  { delegate: principal }
  { total-delegated-tokens: uint, delegator-count: uint }
)

;; Read-only functions

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-voter-stats (voter principal))
  (map-get? voter-participation { voter: voter })
)

(define-read-only (get-token-balance (holder principal))
  (default-to u0 (get balance (map-get? token-balances { holder: holder })))
)

(define-read-only (get-proposal-counter)
  (var-get proposal-counter)
)

(define-read-only (get-voting-periods)
  {
    min-period: (var-get min-voting-period),
    max-period: (var-get max-voting-period)
  }
)

(define-read-only (get-delegation (delegator principal))
  (map-get? delegations { delegator: delegator })
)

(define-read-only (get-delegation-power (delegate principal))
  (default-to 
    { total-delegated-tokens: u0, delegator-count: u0 }
    (map-get? delegation-power { delegate: delegate })
  )
)

(define-read-only (get-voting-power (holder principal))
  (let
    (
      (own-tokens (get-token-balance holder))
      (delegated-info (get-delegation-power holder))
      (delegation-status (get-delegation holder))
    )
    (if (and (is-some delegation-status) (get active (unwrap-panic delegation-status)))
      u0
      (+ own-tokens (get total-delegated-tokens delegated-info))
    )
  )
)

(define-read-only (is-proposal-active (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal-data 
      (and 
        (>= block-height (get start-height proposal-data))
        (<= block-height (get end-height proposal-data))
        (not (get executed proposal-data))
      )
    false
  )
)

(define-read-only (calculate-proposal-result (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal-data
      {
        total-votes: (+ (get votes-for proposal-data) (get votes-against proposal-data)),
        votes-for: (get votes-for proposal-data),
        votes-against: (get votes-against proposal-data),
        passed: (> (get votes-for proposal-data) (get votes-against proposal-data))
      }
    { total-votes: u0, votes-for: u0, votes-against: u0, passed: false }
  )
)

;; Public functions

;; Initialize token balance (for testing purposes)
(define-public (set-token-balance (amount uint))
  (begin
    (map-set token-balances { holder: tx-sender } { balance: amount })
    (ok amount)
  )
)

;; Create a new proposal
(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (voting-duration uint)
  (category (string-ascii 50))
)
  (let
    (
      (proposer-tokens (get-token-balance tx-sender))
      (current-counter (var-get proposal-counter))
      (new-proposal-id (+ current-counter u1))
      (end-height (+ block-height voting-duration))
    )
    ;; Validate proposer has enough tokens
    (asserts! (>= proposer-tokens MIN_PROPOSAL_TOKENS) ERR_INSUFFICIENT_TOKENS)
    
    ;; Validate voting duration
    (asserts! (>= voting-duration (var-get min-voting-period)) ERR_INVALID_VOTING_PERIOD)
    (asserts! (<= voting-duration (var-get max-voting-period)) ERR_INVALID_VOTING_PERIOD)
    
    ;; Create the proposal
    (map-set proposals
      { proposal-id: new-proposal-id }
      {
        title: title,
        description: description,
        proposer: tx-sender,
        start-height: block-height,
        end-height: end-height,
        votes-for: u0,
        votes-against: u0,
        executed: false,
        category: category
      }
    )
    
    ;; Increment counter
    (var-set proposal-counter new-proposal-id)
    
    (ok new-proposal-id)
  )
)

;; Cast a vote on a proposal
(define-public (cast-vote (proposal-id uint) (support bool))
  (let
    (
      (voter-power (get-voting-power tx-sender))
      (existing-vote (get-vote proposal-id tx-sender))
    )
    ;; Verify proposal exists and is active
    (asserts! (is-some (get-proposal proposal-id)) ERR_PROPOSAL_NOT_FOUND)
    (asserts! (is-proposal-active proposal-id) ERR_VOTING_ENDED)
    
    ;; Verify voter has voting power
    (asserts! (> voter-power u0) ERR_INSUFFICIENT_TOKENS)
    
    ;; Verify voter hasn't already voted
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    
    ;; Record the vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: support, tokens: voter-power }
    )
    
    ;; Update proposal vote counts
    (match (get-proposal proposal-id)
      proposal-data
        (if support
          ;; Vote for
          (map-set proposals
            { proposal-id: proposal-id }
            (merge proposal-data { votes-for: (+ (get votes-for proposal-data) voter-power) })
          )
          ;; Vote against
          (map-set proposals
            { proposal-id: proposal-id }
            (merge proposal-data { votes-against: (+ (get votes-against proposal-data) voter-power) })
          )
        )
      false ;; This shouldn't happen due to earlier check
    )
    
    ;; Update voter participation stats
    (map-set voter-participation
      { voter: tx-sender }
      (match (get-voter-stats tx-sender)
        current-stats
          {
            proposals-voted: (+ (get proposals-voted current-stats) u1),
            total-tokens-used: (+ (get total-tokens-used current-stats) voter-power)
          }
        { proposals-voted: u1, total-tokens-used: voter-power }
      )
    )
    
    (ok true)
  )
)

;; Execute a proposal (for demonstration - in real implementation would trigger actual changes)
(define-public (execute-proposal (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal-data
      (begin
        ;; Verify proposal exists and voting has ended
        (asserts! (> block-height (get end-height proposal-data)) ERR_PROPOSAL_ACTIVE)
        (asserts! (not (get executed proposal-data)) ERR_PROPOSAL_ACTIVE)
        
        ;; Mark as executed
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal-data { executed: true })
        )
        
        ;; Return result
        (ok (calculate-proposal-result proposal-id))
      )
    ERR_PROPOSAL_NOT_FOUND
  )
)

;; Admin functions (only contract owner)

(define-public (update-voting-periods (min-period uint) (max-period uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (< min-period max-period) ERR_INVALID_VOTING_PERIOD)
    
    (var-set min-voting-period min-period)
    (var-set max-voting-period max-period)
    
    (ok { min-period: min-period, max-period: max-period })
  )
)

(define-public (delegate-voting-power (delegate principal))
  (let
    (
      (delegator-tokens (get-token-balance tx-sender))
      (existing-delegation (get-delegation tx-sender))
      (current-delegate-power (get-delegation-power delegate))
    )
    (asserts! (not (is-eq tx-sender delegate)) ERR_CANNOT_DELEGATE_TO_SELF)
    (asserts! (> delegator-tokens u0) ERR_INSUFFICIENT_TOKENS)
    (asserts! (is-none existing-delegation) ERR_ALREADY_DELEGATED)
    
    (map-set delegations
      { delegator: tx-sender }
      { delegate: delegate, active: true }
    )
    
    (map-set delegation-power
      { delegate: delegate }
      {
        total-delegated-tokens: (+ (get total-delegated-tokens current-delegate-power) delegator-tokens),
        delegator-count: (+ (get delegator-count current-delegate-power) u1)
      }
    )
    
    (ok { delegate: delegate, tokens-delegated: delegator-tokens })
  )
)

(define-public (revoke-delegation)
  (let
    (
      (delegator-tokens (get-token-balance tx-sender))
      (delegation-info (get-delegation tx-sender))
    )
    (asserts! (is-some delegation-info) ERR_NOT_DELEGATED)
    
    (let
      (
        (delegate-principal (get delegate (unwrap-panic delegation-info)))
        (current-delegate-power (get-delegation-power delegate-principal))
      )
      (map-set delegations
        { delegator: tx-sender }
        { delegate: delegate-principal, active: false }
      )
      
      (map-set delegation-power
        { delegate: delegate-principal }
        {
          total-delegated-tokens: (- (get total-delegated-tokens current-delegate-power) delegator-tokens),
          delegator-count: (- (get delegator-count current-delegate-power) u1)
        }
      )
      
      (ok { revoked-from: delegate-principal, tokens-returned: delegator-tokens })
    )
  )
)

;; Get active proposals (helper function)
(define-read-only (get-active-proposals-count)
  (let ((counter (get-proposal-counter)))
    (fold count-active-proposals (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) u0)
  )
)

(define-private (count-active-proposals (proposal-id uint) (acc uint))
  (if (is-proposal-active proposal-id)
    (+ acc u1)
    acc
  )
)
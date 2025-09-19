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
      (voter-tokens (get-token-balance tx-sender))
      (existing-vote (get-vote proposal-id tx-sender))
    )
    ;; Verify proposal exists and is active
    (asserts! (is-some (get-proposal proposal-id)) ERR_PROPOSAL_NOT_FOUND)
    (asserts! (is-proposal-active proposal-id) ERR_VOTING_ENDED)
    
    ;; Verify voter has tokens
    (asserts! (> voter-tokens u0) ERR_INSUFFICIENT_TOKENS)
    
    ;; Verify voter hasn't already voted
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    
    ;; Record the vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: support, tokens: voter-tokens }
    )
    
    ;; Update proposal vote counts
    (match (get-proposal proposal-id)
      proposal-data
        (if support
          ;; Vote for
          (map-set proposals
            { proposal-id: proposal-id }
            (merge proposal-data { votes-for: (+ (get votes-for proposal-data) voter-tokens) })
          )
          ;; Vote against
          (map-set proposals
            { proposal-id: proposal-id }
            (merge proposal-data { votes-against: (+ (get votes-against proposal-data) voter-tokens) })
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
            total-tokens-used: (+ (get total-tokens-used current-stats) voter-tokens)
          }
        { proposals-voted: u1, total-tokens-used: voter-tokens }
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
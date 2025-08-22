;; CommunityFund - Decentralized Community Funding Platform
;; Democratic funding allocation with transparent governance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u101))
(define-constant ERR_VOTING_ENDED (err u102))
(define-constant ERR_VOTING_ACTIVE (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_ALREADY_VOTED (err u105))
(define-constant ERR_PROPOSAL_NOT_APPROVED (err u106))
;; Added new error constants for input validation
(define-constant ERR_INVALID_AMOUNT (err u107))
(define-constant ERR_INVALID_STRING (err u108))
(define-constant ERR_INVALID_PRINCIPAL (err u109))
(define-constant ERR_INVALID_PROPOSAL_ID (err u110))

;; Proposal States
(define-constant STATE_ACTIVE u1)
(define-constant STATE_APPROVED u2)
(define-constant STATE_REJECTED u3)
(define-constant STATE_FUNDED u4)
(define-constant STATE_COMPLETED u5)

;; Added validation constants
(define-constant MAX_AMOUNT u1000000000000) ;; 1 million STX max
(define-constant MIN_TITLE_LENGTH u1)
(define-constant MAX_TITLE_LENGTH u100)
(define-constant MIN_DESCRIPTION_LENGTH u10)
(define-constant MAX_DESCRIPTION_LENGTH u1000)
(define-constant MIN_CATEGORY_LENGTH u1)
(define-constant MAX_CATEGORY_LENGTH u50)

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var voting-period uint u2016) ;; ~2 weeks in blocks
(define-data-var min-participation uint u100) ;; Minimum voters for valid proposal
(define-data-var approval-threshold uint u6000) ;; 60% approval needed

;; Data Maps
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 1000),
    funding-amount: uint,
    recipient: principal,
    category: (string-ascii 50),
    created-at: uint,
    voting-ends-at: uint,
    state: uint,
    yes-votes: uint,
    no-votes: uint,
    total-voters: uint,
    funded-at: (optional uint)
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, voting-power: uint, voted-at: uint }
)

(define-map user-voting-power
  { user: principal }
  { power: uint, last-updated: uint }
)

(define-map community-treasury
  { key: (string-ascii 10) }
  { balance: uint }
)

(define-map funding-categories
  { category: (string-ascii 50) }
  { total-funded: uint, proposal-count: uint }
)

;; Added input validation helper functions
(define-private (is-valid-amount (amount uint))
  (and (> amount u0) (<= amount MAX_AMOUNT))
)

(define-private (is-valid-string (str (string-ascii 1000)) (min-len uint) (max-len uint))
  (let ((str-len (len str)))
    (and (>= str-len min-len) (<= str-len max-len))
  )
)

(define-private (is-valid-title (title (string-ascii 100)))
  (is-valid-string title MIN_TITLE_LENGTH MAX_TITLE_LENGTH)
)

(define-private (is-valid-description (description (string-ascii 1000)))
  (is-valid-string description MIN_DESCRIPTION_LENGTH MAX_DESCRIPTION_LENGTH)
)

(define-private (is-valid-category (category (string-ascii 50)))
  (is-valid-string category MIN_CATEGORY_LENGTH MAX_CATEGORY_LENGTH)
)

(define-private (is-valid-proposal-id (proposal-id uint))
  (and (> proposal-id u0) (< proposal-id (var-get next-proposal-id)))
)

;; Private Functions
(define-private (get-voting-power (user principal))
  (default-to u1 (get power (map-get? user-voting-power { user: user })))
)

(define-private (calculate-approval-rate (yes-votes uint) (total-votes uint))
  (if (is-eq total-votes u0)
    u0
    (/ (* yes-votes u10000) total-votes)
  )
)

(define-private (is-proposal-approved (proposal-data (tuple (proposer principal) (title (string-ascii 100)) (description (string-ascii 1000)) (funding-amount uint) (recipient principal) (category (string-ascii 50)) (created-at uint) (voting-ends-at uint) (state uint) (yes-votes uint) (no-votes uint) (total-voters uint) (funded-at (optional uint)))))
  (and 
    (>= (get total-voters proposal-data) (var-get min-participation))
    (>= (calculate-approval-rate (get yes-votes proposal-data) (+ (get yes-votes proposal-data) (get no-votes proposal-data))) (var-get approval-threshold))
  )
)

;; Public Functions

;; Contribute to treasury
(define-public (contribute-to-treasury (amount uint))
  (begin
    ;; Added input validation for amount parameter
    (asserts! (is-valid-amount amount) ERR_INVALID_AMOUNT)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update treasury balance
    (match (map-get? community-treasury { key: "balance" })
      current-balance 
      (map-set community-treasury
        { key: "balance" }
        { balance: (+ (get balance current-balance) amount) }
      )
      (map-set community-treasury
        { key: "balance" }
        { balance: amount }
      )
    )
    
    ;; Increase voting power for contributor
    (let ((current-power (get-voting-power tx-sender)))
      (map-set user-voting-power
        { user: tx-sender }
        { power: (+ current-power (/ amount u1000000)), last-updated: stacks-block-height }
      )
    )
    
    (ok true)
  )
)

;; Submit funding proposal
(define-public (submit-proposal
  (title (string-ascii 100))
  (description (string-ascii 1000))
  (funding-amount uint)
  (recipient principal)
  (category (string-ascii 50))
)
  (let ((proposal-id (var-get next-proposal-id)))
    ;; Added comprehensive input validation for all parameters
    (asserts! (is-valid-title title) ERR_INVALID_STRING)
    (asserts! (is-valid-description description) ERR_INVALID_STRING)
    (asserts! (is-valid-amount funding-amount) ERR_INVALID_AMOUNT)
    (asserts! (not (is-eq recipient tx-sender)) ERR_INVALID_PRINCIPAL)
    (asserts! (is-valid-category category) ERR_INVALID_STRING)
    
    ;; Store proposal
    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        funding-amount: funding-amount,
        recipient: recipient,
        category: category,
        created-at: stacks-block-height,
        voting-ends-at: (+ stacks-block-height (var-get voting-period)),
        state: STATE_ACTIVE,
        yes-votes: u0,
        no-votes: u0,
        total-voters: u0,
        funded-at: none
      }
    )
    
    ;; Update category stats
    (match (map-get? funding-categories { category: category })
      category-data 
      (map-set funding-categories
        { category: category }
        (merge category-data { proposal-count: (+ (get proposal-count category-data) u1) })
      )
      (map-set funding-categories
        { category: category }
        { total-funded: u0, proposal-count: u1 }
      )
    )
    
    ;; Increment proposal ID
    (var-set next-proposal-id (+ proposal-id u1))
    
    (ok proposal-id)
  )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (support bool))
  (let ((proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
        (voter-power (get-voting-power tx-sender)))
    ;; Added input validation for proposal-id parameter
    (asserts! (is-valid-proposal-id proposal-id) ERR_INVALID_PROPOSAL_ID)
    (asserts! (is-eq (get state proposal-data) STATE_ACTIVE) ERR_VOTING_ENDED)
    (asserts! (< stacks-block-height (get voting-ends-at proposal-data)) ERR_VOTING_ENDED)
    (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender })) ERR_ALREADY_VOTED)
    
    ;; Record vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: support, voting-power: voter-power, voted-at: stacks-block-height }
    )
    
    ;; Update proposal vote counts
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal-data {
        yes-votes: (if support (+ (get yes-votes proposal-data) voter-power) (get yes-votes proposal-data)),
        no-votes: (if support (get no-votes proposal-data) (+ (get no-votes proposal-data) voter-power)),
        total-voters: (+ (get total-voters proposal-data) u1)
      })
    )
    
    (ok true)
  )
)

;; Finalize proposal (after voting period)
(define-public (finalize-proposal (proposal-id uint))
  (let ((proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND)))
    ;; Added input validation for proposal-id parameter
    (asserts! (is-valid-proposal-id proposal-id) ERR_INVALID_PROPOSAL_ID)
    (asserts! (is-eq (get state proposal-data) STATE_ACTIVE) ERR_VOTING_ACTIVE)
    (asserts! (>= stacks-block-height (get voting-ends-at proposal-data)) ERR_VOTING_ACTIVE)
    
    ;; Determine outcome
    (let ((new-state (if (is-proposal-approved proposal-data) STATE_APPROVED STATE_REJECTED)))
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal-data { state: new-state })
      )
      
      (ok new-state)
    )
  )
)

;; Execute approved proposal (transfer funds)
(define-public (execute-proposal (proposal-id uint))
  (let ((proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
        (treasury-balance (default-to u0 (get balance (map-get? community-treasury { key: "balance" })))))
    ;; Added input validation for proposal-id parameter
    (asserts! (is-valid-proposal-id proposal-id) ERR_INVALID_PROPOSAL_ID)
    (asserts! (is-eq (get state proposal-data) STATE_APPROVED) ERR_PROPOSAL_NOT_APPROVED)
    (asserts! (>= treasury-balance (get funding-amount proposal-data)) ERR_INSUFFICIENT_FUNDS)
    
    ;; Transfer funds
    (try! (as-contract (stx-transfer? (get funding-amount proposal-data) tx-sender (get recipient proposal-data))))
    
    ;; Update treasury balance
    (map-set community-treasury
      { key: "balance" }
      { balance: (- treasury-balance (get funding-amount proposal-data)) }
    )
    
    ;; Update proposal state
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal-data { state: STATE_FUNDED, funded-at: (some stacks-block-height) })
    )
    
    ;; Update category funding stats
    (match (map-get? funding-categories { category: (get category proposal-data) })
      category-data 
      (map-set funding-categories
        { category: (get category proposal-data) }
        (merge category-data { total-funded: (+ (get total-funded category-data) (get funding-amount proposal-data)) })
      )
      false
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-treasury-balance)
  (default-to u0 (get balance (map-get? community-treasury { key: "balance" })))
)

(define-read-only (get-user-vote (proposal-id uint) (user principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: user })
)

(define-read-only (get-platform-stats)
  (ok {
    total-proposals: (- (var-get next-proposal-id) u1),
    treasury-balance: (get-treasury-balance),
    voting-period: (var-get voting-period),
    min-participation: (var-get min-participation),
    approval-threshold: (var-get approval-threshold)
  })
)

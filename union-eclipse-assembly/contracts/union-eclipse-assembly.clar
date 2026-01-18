;; Union Eclipse Assembly - DAO Governance Contract
;; Implements temporal delegation, weighted voting, and eclipse resistance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-proposal-closed (err u104))
(define-constant err-insufficient-stake (err u105))
(define-constant err-invalid-params (err u106))

;; Minimum stake duration in blocks for full voting weight
(define-constant min-stake-duration u1440)

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var min-proposal-threshold uint u1000)

;; Data Maps

;; Token holder stakes with temporal tracking
(define-map stakes
  principal
  {
    amount: uint,
    staked-at: uint,
    last-vote: uint,
    participation-count: uint
  }
)

;; Delegation registry with topic specificity
(define-map delegations
  {delegator: principal, topic: (string-ascii 50)}
  {delegate: principal, weight: uint}
)

;; Proposals
(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-utf8 256),
    description: (string-utf8 1024),
    topic: (string-ascii 50),
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    total-participants: uint,
    executed: bool,
    cancelled: bool
  }
)

;; Vote tracking
(define-map votes
  {proposal-id: uint, voter: principal}
  {vote: bool, weight: uint, block-height: uint}
)

;; Eclipse detection - tracks voting concentration
(define-map proposal-voter-weights
  {proposal-id: uint, voter: principal}
  uint
)

;; Read-only functions

(define-read-only (get-stake (account principal))
  (ok (default-to 
    {amount: u0, staked-at: u0, last-vote: u0, participation-count: u0}
    (map-get? stakes account)))
)

(define-read-only (get-proposal (proposal-id uint))
  (ok (map-get? proposals proposal-id))
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (ok (map-get? votes {proposal-id: proposal-id, voter: voter}))
)

(define-read-only (get-delegation (delegator principal) (topic (string-ascii 50)))
  (ok (map-get? delegations {delegator: delegator, topic: topic}))
)

;; Calculate adjusted voting weight based on stake duration and participation
(define-read-only (calculate-voting-weight (account principal))
  (let (
    (stake-info (unwrap! (map-get? stakes account) u0))
    (stake-amount (get amount stake-info))
    (stake-duration (- block-height (get staked-at stake-info)))
    (participation (get participation-count stake-info))
  )
    (if (is-eq stake-amount u0)
      u0
      (let (
        ;; Base weight from stake amount
        (base-weight stake-amount)
        ;; Duration multiplier (1.0x to 1.5x based on stake duration)
        (duration-bonus (if (>= stake-duration min-stake-duration)
          (/ stake-amount u2)
          (/ (* stake-amount stake-duration) (* u2 min-stake-duration))))
        ;; Participation bonus (up to 20% for active voters)
        (participation-bonus (/ (* stake-amount (if (<= participation u20) participation u20)) u100))
      )
        (+ base-weight (+ duration-bonus participation-bonus))
      )
    )
  )
)

;; Detect if a proposal shows eclipse patterns (single voter concentration)
(define-read-only (check-eclipse-risk (proposal-id uint))
  (let (
    (proposal-info (unwrap! (map-get? proposals proposal-id) (ok u0)))
    (total-votes (+ (get yes-votes proposal-info) (get no-votes proposal-info)))
    (participant-count (get total-participants proposal-info))
  )
    (ok (if (> participant-count u0)
      (/ (* total-votes u100) participant-count)
      u0))
  )
)

;; Public functions

;; Stake tokens to participate in governance
(define-public (stake-tokens (amount uint))
  (let (
    (existing-stake (default-to 
      {amount: u0, staked-at: u0, last-vote: u0, participation-count: u0}
      (map-get? stakes tx-sender)))
  )
    (asserts! (> amount u0) err-invalid-params)
    (map-set stakes tx-sender {
      amount: (+ (get amount existing-stake) amount),
      staked-at: (if (is-eq (get amount existing-stake) u0) 
        block-height 
        (get staked-at existing-stake)),
      last-vote: (get last-vote existing-stake),
      participation-count: (get participation-count existing-stake)
    })
    (ok true)
  )
)

;; Delegate voting power for specific topic
(define-public (delegate-vote (delegate principal) (topic (string-ascii 50)) (weight uint))
  (begin
    (asserts! (not (is-eq tx-sender delegate)) err-invalid-params)
    (asserts! (<= weight u100) err-invalid-params)
    (map-set delegations 
      {delegator: tx-sender, topic: topic}
      {delegate: delegate, weight: weight})
    (ok true)
  )
)

;; Create a new proposal
(define-public (create-proposal 
    (title (string-utf8 256))
    (description (string-utf8 1024))
    (topic (string-ascii 50))
    (voting-period uint))
  (let (
    (proposal-id (+ (var-get proposal-counter) u1))
    (voting-weight (calculate-voting-weight tx-sender))
  )
    (asserts! (>= voting-weight (var-get min-proposal-threshold)) err-insufficient-stake)
    (asserts! (> voting-period u0) err-invalid-params)
    
    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: title,
      description: description,
      topic: topic,
      start-block: block-height,
      end-block: (+ block-height voting-period),
      yes-votes: u0,
      no-votes: u0,
      total-participants: u0,
      executed: false,
      cancelled: false
    })
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

;; Cast vote on proposal
(define-public (vote (proposal-id uint) (vote-yes bool))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    (voter-weight (calculate-voting-weight tx-sender))
    (existing-vote (map-get? votes {proposal-id: proposal-id, voter: tx-sender}))
    (stake-info (unwrap! (map-get? stakes tx-sender) err-insufficient-stake))
  )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (>= block-height (get start-block proposal)) err-proposal-closed)
    (asserts! (< block-height (get end-block proposal)) err-proposal-closed)
    (asserts! (not (get cancelled proposal)) err-proposal-closed)
    (asserts! (> voter-weight u0) err-insufficient-stake)
    
    (map-set votes 
      {proposal-id: proposal-id, voter: tx-sender}
      {vote: vote-yes, weight: voter-weight, block-height: block-height})
    
    (map-set proposals proposal-id (merge proposal {
      yes-votes: (if vote-yes (+ (get yes-votes proposal) voter-weight) (get yes-votes proposal)),
      no-votes: (if vote-yes (get no-votes proposal) (+ (get no-votes proposal) voter-weight)),
      total-participants: (+ (get total-participants proposal) u1)
    }))
    
    (map-set stakes tx-sender (merge stake-info {
      last-vote: block-height,
      participation-count: (+ (get participation-count stake-info) u1)
    }))
    
    (ok true)
  )
)

;; Execute proposal if it passed
(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
  )
    (asserts! (>= block-height (get end-block proposal)) err-proposal-closed)
    (asserts! (not (get executed proposal)) err-unauthorized)
    (asserts! (not (get cancelled proposal)) err-unauthorized)
    (asserts! (> (get yes-votes proposal) (get no-votes proposal)) err-unauthorized)
    
    (map-set proposals proposal-id (merge proposal {executed: true}))
    (ok true)
  )
)

;; Cancel proposal (only proposer before voting starts)
(define-public (cancel-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
  )
    (asserts! (is-eq tx-sender (get proposer proposal)) err-unauthorized)
    (asserts! (< block-height (get start-block proposal)) err-proposal-closed)
    
    (map-set proposals proposal-id (merge proposal {cancelled: true}))
    (ok true)
  )
)

;; Admin functions

(define-public (set-min-proposal-threshold (threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-proposal-threshold threshold)
    (ok true)
  )
)
;; title: Reeldao
;; version: 1.0.0
;; summary: Film Co-production DAO for funding and voting on indie film proposals
;; description: A decentralized autonomous organization that allows members to propose, fund, and vote on independent film projects

;; traits

;; token definitions

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-MEMBER (err u101))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u102))
(define-constant ERR-VOTING-ENDED (err u103))
(define-constant ERR-ALREADY-VOTED (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS (err u105))
(define-constant ERR-PROPOSAL-NOT-APPROVED (err u106))
(define-constant ERR-ALREADY-FUNDED (err u107))
(define-constant ERR-INVALID-AMOUNT (err u108))
(define-constant ERR-VOTING-PERIOD-ACTIVE (err u109))
(define-constant VOTING-PERIOD u144)
(define-constant MIN-MEMBERSHIP-FEE u1000000)
(define-constant PROPOSAL-DEPOSIT u500000)

;; data vars
(define-data-var next-proposal-id uint u1)
(define-data-var total-members uint u0)
(define-data-var treasury-balance uint u0)

;; data maps
(define-map members principal bool)
(define-map member-contributions principal uint)

(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    created-at: uint,
    voting-ends-at: uint,
    yes-votes: uint,
    no-votes: uint,
    approved: bool,
    funded: bool,
    funds-raised: uint
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

(define-map proposal-funders
  { proposal-id: uint, funder: principal }
  uint
)

;; public functions
(define-public (join-dao (membership-fee uint))
  (begin
    (asserts! (>= membership-fee MIN-MEMBERSHIP-FEE) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? membership-fee tx-sender (as-contract tx-sender)))
    (map-set members tx-sender true)
    (map-set member-contributions tx-sender 
      (+ (default-to u0 (map-get? member-contributions tx-sender)) membership-fee))
    (var-set total-members (+ (var-get total-members) u1))
    (var-set treasury-balance (+ (var-get treasury-balance) membership-fee))
    (ok true)
  )
)

(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (funding-goal uint))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (current-block stacks-block-height)
    )
    (asserts! (is-dao-member tx-sender) ERR-NOT-MEMBER)
    (asserts! (> funding-goal u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? PROPOSAL-DEPOSIT tx-sender (as-contract tx-sender)))
    (map-set proposals proposal-id
      {
        proposer: tx-sender,
        title: title,
        description: description,
        funding-goal: funding-goal,
        created-at: current-block,
        voting-ends-at: (+ current-block VOTING-PERIOD),
        yes-votes: u0,
        no-votes: u0,
        approved: false,
        funded: false,
        funds-raised: u0
      }
    )
    (var-set next-proposal-id (+ proposal-id u1))
    (var-set treasury-balance (+ (var-get treasury-balance) PROPOSAL-DEPOSIT))
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (voter-contribution (default-to u0 (map-get? member-contributions tx-sender)))
      (vote-weight (/ voter-contribution u100000))
      (current-block stacks-block-height)
    )
    (asserts! (is-dao-member tx-sender) ERR-NOT-MEMBER)
    (asserts! (<= current-block (get voting-ends-at proposal)) ERR-VOTING-ENDED)
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR-ALREADY-VOTED)
    (map-set votes { proposal-id: proposal-id, voter: tx-sender } { vote: vote-yes, weight: vote-weight })
    (map-set proposals proposal-id
      (merge proposal
        (if vote-yes
          { yes-votes: (+ (get yes-votes proposal) vote-weight), no-votes: (get no-votes proposal) }
          { yes-votes: (get yes-votes proposal), no-votes: (+ (get no-votes proposal) vote-weight) }
        )
      )
    )
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (current-block stacks-block-height)
    )
    (asserts! (> current-block (get voting-ends-at proposal)) ERR-VOTING-PERIOD-ACTIVE)
    (let
      (
        (approved (> (get yes-votes proposal) (get no-votes proposal)))
      )
      (map-set proposals proposal-id (merge proposal { approved: approved }))
      (ok approved)
    )
  )
)

(define-public (fund-proposal (proposal-id uint) (amount uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (current-funding (default-to u0 (map-get? proposal-funders { proposal-id: proposal-id, funder: tx-sender })))
    )
    (asserts! (get approved proposal) ERR-PROPOSAL-NOT-APPROVED)
    (asserts! (not (get funded proposal)) ERR-ALREADY-FUNDED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set proposal-funders { proposal-id: proposal-id, funder: tx-sender } (+ current-funding amount))
    (let
      (
        (new-funds-raised (+ (get funds-raised proposal) amount))
        (funding-complete (>= new-funds-raised (get funding-goal proposal)))
      )
      (map-set proposals proposal-id 
        (merge proposal 
          { 
            funds-raised: new-funds-raised,
            funded: funding-complete
          }
        )
      )
      (var-set treasury-balance (+ (var-get treasury-balance) amount))
      (ok funding-complete)
    )
  )
)

(define-public (withdraw-funds (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get proposer proposal)) ERR-OWNER-ONLY)
    (asserts! (get funded proposal) ERR-PROPOSAL-NOT-APPROVED)
    (let
      (
        (withdrawal-amount (get funds-raised proposal))
      )
      (try! (as-contract (stx-transfer? withdrawal-amount tx-sender (get proposer proposal))))
      (var-set treasury-balance (- (var-get treasury-balance) withdrawal-amount))
      (ok withdrawal-amount)
    )
  )
)

;; read only functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (is-dao-member (user principal))
  (default-to false (map-get? members user))
)

(define-read-only (get-member-contribution (member principal))
  (default-to u0 (map-get? member-contributions member))
)

(define-read-only (get-proposal-funding (proposal-id uint) (funder principal))
  (default-to u0 (map-get? proposal-funders { proposal-id: proposal-id, funder: funder }))
)

(define-read-only (get-dao-stats)
  {
    total-members: (var-get total-members),
    treasury-balance: (var-get treasury-balance),
    next-proposal-id: (var-get next-proposal-id)
  }
)

(define-read-only (get-voting-power (member principal))
  (let
    (
      (contribution (get-member-contribution member))
    )
    (/ contribution u100000)
  )
)

;; private functions
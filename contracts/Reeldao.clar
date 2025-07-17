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
(define-constant ERR-REVENUE-NOT-FOUND (err u110))
(define-constant ERR-INVALID-REVENUE-AMOUNT (err u111))
(define-constant ERR-NOT-PROPOSER (err u112))
(define-constant ERR-PROJECT-NOT-FUNDED (err u113))
(define-constant ERR-DISTRIBUTION-ALREADY-PROCESSED (err u114))
(define-constant ERR-NO-REVENUE-TO-DISTRIBUTE (err u115))
(define-constant ERR-DISTRIBUTION-FAILED (err u116))
(define-constant VOTING-PERIOD u144)
(define-constant MIN-MEMBERSHIP-FEE u1000000)
(define-constant PROPOSAL-DEPOSIT u500000)
(define-constant MIN-REVENUE-REPORT u100000)

;; data vars
(define-data-var next-proposal-id uint u1)
(define-data-var total-members uint u0)
(define-data-var treasury-balance uint u0)
(define-data-var next-revenue-id uint u1)
(define-data-var total-revenue-distributed uint u0)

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

(define-map revenue-reports
  uint
  {
    proposal-id: uint,
    reporter: principal,
    revenue-amount: uint,
    reported-at: uint,
    description: (string-ascii 200),
    verified: bool,
    distributed: bool
  }
)

(define-map revenue-distributions
  { revenue-id: uint, recipient: principal }
  uint
)

(define-map project-total-revenue
  uint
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

(define-public (report-project-revenue (proposal-id uint) (revenue-amount uint) (description (string-ascii 200)))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (revenue-id (var-get next-revenue-id))
      (current-block stacks-block-height)
    )
    (asserts! (is-eq tx-sender (get proposer proposal)) ERR-NOT-PROPOSER)
    (asserts! (get funded proposal) ERR-PROJECT-NOT-FUNDED)
    (asserts! (>= revenue-amount MIN-REVENUE-REPORT) ERR-INVALID-REVENUE-AMOUNT)
    (map-set revenue-reports revenue-id
      {
        proposal-id: proposal-id,
        reporter: tx-sender,
        revenue-amount: revenue-amount,
        reported-at: current-block,
        description: description,
        verified: false,
        distributed: false
      }
    )
    (var-set next-revenue-id (+ revenue-id u1))
    (ok revenue-id)
  )
)

(define-public (verify-revenue-report (revenue-id uint))
  (let
    (
      (revenue-report (unwrap! (map-get? revenue-reports revenue-id) ERR-REVENUE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (map-set revenue-reports revenue-id (merge revenue-report { verified: true }))
    (let
      (
        (proposal-id (get proposal-id revenue-report))
        (current-total (default-to u0 (map-get? project-total-revenue proposal-id)))
      )
      (map-set project-total-revenue proposal-id (+ current-total (get revenue-amount revenue-report)))
      (ok true)
    )
  )
)

(define-public (distribute-revenue (revenue-id uint))
  (let
    (
      (revenue-report (unwrap! (map-get? revenue-reports revenue-id) ERR-REVENUE-NOT-FOUND))
    )
    (asserts! (get verified revenue-report) ERR-REVENUE-NOT-FOUND)
    (asserts! (not (get distributed revenue-report)) ERR-DISTRIBUTION-ALREADY-PROCESSED)
    (asserts! (> (get revenue-amount revenue-report) u0) ERR-NO-REVENUE-TO-DISTRIBUTE)
    (let
      (
        (proposal-id (get proposal-id revenue-report))
        (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        (total-funding (get funds-raised proposal))
        (revenue-amount (get revenue-amount revenue-report))
      )
      (asserts! (> total-funding u0) ERR-PROJECT-NOT-FUNDED)
      (map-set revenue-reports revenue-id (merge revenue-report { distributed: true }))
      (var-set total-revenue-distributed (+ (var-get total-revenue-distributed) revenue-amount))
      (ok true)
    )
  )
)

(define-public (claim-revenue-share (revenue-id uint))
  (let
    (
      (revenue-report (unwrap! (map-get? revenue-reports revenue-id) ERR-REVENUE-NOT-FOUND))
      (proposal-id (get proposal-id revenue-report))
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (user-funding (map-get? proposal-funders { proposal-id: proposal-id, funder: tx-sender }))
      (user-contribution (unwrap! user-funding ERR-INSUFFICIENT-FUNDS))
    )
    (asserts! (get verified revenue-report) ERR-REVENUE-NOT-FOUND)
    (asserts! (get distributed revenue-report) ERR-DISTRIBUTION-ALREADY-PROCESSED)
    (asserts! (> user-contribution u0) ERR-INSUFFICIENT-FUNDS)
    (asserts! (is-none (map-get? revenue-distributions { revenue-id: revenue-id, recipient: tx-sender })) ERR-DISTRIBUTION-ALREADY-PROCESSED)
    (let
      (
        (total-funding (get funds-raised proposal))
        (revenue-amount (get revenue-amount revenue-report))
        (user-share (/ (* revenue-amount user-contribution) total-funding))
      )
      (asserts! (> user-share u0) ERR-NO-REVENUE-TO-DISTRIBUTE)
      (try! (as-contract (stx-transfer? user-share tx-sender tx-sender)))
      (map-set revenue-distributions { revenue-id: revenue-id, recipient: tx-sender } user-share)
      (ok user-share)
    )
  )
)

(define-public (batch-distribute-revenue (revenue-id uint) (recipients (list 50 principal)))
  (let
    (
      (revenue-report (unwrap! (map-get? revenue-reports revenue-id) ERR-REVENUE-NOT-FOUND))
      (proposal-id (get proposal-id revenue-report))
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (get verified revenue-report) ERR-REVENUE-NOT-FOUND)
    (asserts! (get distributed revenue-report) ERR-DISTRIBUTION-ALREADY-PROCESSED)
    (let
      (
        (total-funding (get funds-raised proposal))
        (revenue-amount (get revenue-amount revenue-report))
      )
      (map distribute-to-recipient recipients)
      (ok true)
    )
  )
)

(define-private (distribute-to-recipient (recipient principal))
  (let
    (
      (revenue-id (var-get next-revenue-id))
      (revenue-report (unwrap! (map-get? revenue-reports (- revenue-id u1)) ERR-REVENUE-NOT-FOUND))
      (proposal-id (get proposal-id revenue-report))
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (user-funding (map-get? proposal-funders { proposal-id: proposal-id, funder: recipient }))
    )
    (match user-funding
      user-contribution
      (let
        (
          (total-funding (get funds-raised proposal))
          (revenue-amount (get revenue-amount revenue-report))
          (user-share (/ (* revenue-amount user-contribution) total-funding))
        )
        (if (and (> user-share u0) (is-none (map-get? revenue-distributions { revenue-id: (- revenue-id u1), recipient: recipient })))
          (begin
            (try! (as-contract (stx-transfer? user-share tx-sender recipient)))
            (map-set revenue-distributions { revenue-id: (- revenue-id u1), recipient: recipient } user-share)
            (ok true)
          )
          (ok false)
        )
      )
      (ok false)
    )
  )
)

;; read only functions

(define-read-only (get-revenue-report (revenue-id uint))
  (map-get? revenue-reports revenue-id)
)

(define-read-only (get-project-revenue (proposal-id uint))
  (default-to u0 (map-get? project-total-revenue proposal-id))
)

(define-read-only (get-user-revenue-share (revenue-id uint) (user principal))
  (default-to u0 (map-get? revenue-distributions { revenue-id: revenue-id, recipient: user }))
)

(define-read-only (calculate-revenue-share (proposal-id uint) (user principal) (revenue-amount uint))
  (let
    (
      (proposal (map-get? proposals proposal-id))
      (user-funding (map-get? proposal-funders { proposal-id: proposal-id, funder: user }))
    )
    (match proposal
      prop
      (match user-funding
        user-contribution
        (let
          (
            (total-funding (get funds-raised prop))
          )
          (if (> total-funding u0)
            (some (/ (* revenue-amount user-contribution) total-funding))
            none
          )
        )
        none
      )
      none
    )
  )
)

(define-read-only (get-project-funders-list (proposal-id uint))
  (let
    (
      (proposal (map-get? proposals proposal-id))
    )
    (match proposal
      prop
      (ok (get funds-raised prop))
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

(define-read-only (get-revenue-stats)
  {
    next-revenue-id: (var-get next-revenue-id),
    total-revenue-distributed: (var-get total-revenue-distributed)
  }
)

;; private functions
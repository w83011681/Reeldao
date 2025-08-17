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
(define-constant ERR-FESTIVAL-NOT-FOUND (err u117))
(define-constant ERR-SUBMISSION-NOT-FOUND (err u118))
(define-constant ERR-INVALID-FESTIVAL-DATA (err u119))
(define-constant ERR-SUBMISSION-DEADLINE-PASSED (err u120))
(define-constant ERR-FESTIVAL-ALREADY-EXISTS (err u121))
(define-constant ERR-INVALID-AWARD-TYPE (err u122))
(define-constant ERR-AWARD-ALREADY-RECORDED (err u123))
(define-constant VOTING-PERIOD u144)
(define-constant MIN-MEMBERSHIP-FEE u1000000)
(define-constant PROPOSAL-DEPOSIT u500000)
(define-constant MIN-REVENUE-REPORT u100000)
(define-constant MIN-SUBMISSION-FEE u50000)
(define-constant AWARD-POINTS-WINNER u100)
(define-constant AWARD-POINTS-RUNNER-UP u50)
(define-constant AWARD-POINTS-NOMINEE u25)
(define-constant AWARD-POINTS-SELECTION u10)

;; data vars
(define-data-var next-proposal-id uint u1)
(define-data-var total-members uint u0)
(define-data-var treasury-balance uint u0)
(define-data-var next-revenue-id uint u1)
(define-data-var total-revenue-distributed uint u0)
(define-data-var next-festival-id uint u1)
(define-data-var next-submission-id uint u1)
(define-data-var total-festivals uint u0)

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

(define-map festivals
  uint
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    submission-deadline: uint,
    notification-date: uint,
    submission-fee: uint,
    prestige-level: uint,
    active: bool,
    created-by: principal
  }
)

(define-map festival-submissions
  uint
  {
    festival-id: uint,
    proposal-id: uint,
    submitter: principal,
    submitted-at: uint,
    status: uint,
    submission-fee-paid: uint,
    result: uint
  }
)

(define-map festival-awards
  { submission-id: uint, award-type: uint }
  {
    award-name: (string-ascii 100),
    awarded-at: uint,
    points-earned: uint
  }
)

(define-map filmmaker-reputation
  principal
  {
    total-points: uint,
    total-submissions: uint,
    total-awards: uint,
    last-updated: uint
  }
)

(define-map festival-name-registry
  (string-ascii 100)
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

(define-public (create-festival (name (string-ascii 100)) (location (string-ascii 100)) (submission-deadline uint) (notification-date uint) (submission-fee uint) (prestige-level uint))
  (let
    (
      (festival-id (var-get next-festival-id))
      (current-block stacks-block-height)
    )
    (asserts! (is-dao-member tx-sender) ERR-NOT-MEMBER)
    (asserts! (> submission-deadline current-block) ERR-SUBMISSION-DEADLINE-PASSED)
    (asserts! (> notification-date submission-deadline) ERR-INVALID-FESTIVAL-DATA)
    (asserts! (>= submission-fee MIN-SUBMISSION-FEE) ERR-INVALID-AMOUNT)
    (asserts! (<= prestige-level u5) ERR-INVALID-FESTIVAL-DATA)
    (asserts! (is-none (map-get? festival-name-registry name)) ERR-FESTIVAL-ALREADY-EXISTS)
    (map-set festivals festival-id
      {
        name: name,
        location: location,
        submission-deadline: submission-deadline,
        notification-date: notification-date,
        submission-fee: submission-fee,
        prestige-level: prestige-level,
        active: true,
        created-by: tx-sender
      }
    )
    (map-set festival-name-registry name festival-id)
    (var-set next-festival-id (+ festival-id u1))
    (var-set total-festivals (+ (var-get total-festivals) u1))
    (ok festival-id)
  )
)

(define-public (submit-to-festival (festival-id uint) (proposal-id uint))
  (let
    (
      (festival (unwrap! (map-get? festivals festival-id) ERR-FESTIVAL-NOT-FOUND))
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (submission-id (var-get next-submission-id))
      (current-block stacks-block-height)
    )
    (asserts! (is-eq tx-sender (get proposer proposal)) ERR-NOT-PROPOSER)
    (asserts! (get funded proposal) ERR-PROJECT-NOT-FUNDED)
    (asserts! (get active festival) ERR-FESTIVAL-NOT-FOUND)
    (asserts! (<= current-block (get submission-deadline festival)) ERR-SUBMISSION-DEADLINE-PASSED)
    (let
      (
        (submission-fee (get submission-fee festival))
      )
      (try! (stx-transfer? submission-fee tx-sender (as-contract tx-sender)))
      (map-set festival-submissions submission-id
        {
          festival-id: festival-id,
          proposal-id: proposal-id,
          submitter: tx-sender,
          submitted-at: current-block,
          status: u1,
          submission-fee-paid: submission-fee,
          result: u0
        }
      )
      (var-set next-submission-id (+ submission-id u1))
      (var-set treasury-balance (+ (var-get treasury-balance) submission-fee))
      (unwrap-panic (update-filmmaker-stats tx-sender u1 u0 u0))
      (ok submission-id)
    )
  )
)

(define-public (update-submission-result (submission-id uint) (result uint))
  (let
    (
      (submission (unwrap! (map-get? festival-submissions submission-id) ERR-SUBMISSION-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= result u4) ERR-INVALID-FESTIVAL-DATA)
    (map-set festival-submissions submission-id (merge submission { result: result, status: u2 }))
    (ok true)
  )
)

(define-public (record-festival-award (submission-id uint) (award-type uint) (award-name (string-ascii 100)))
  (let
    (
      (submission (unwrap! (map-get? festival-submissions submission-id) ERR-SUBMISSION-NOT-FOUND))
      (current-block stacks-block-height)
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= award-type u4) ERR-INVALID-AWARD-TYPE)
    (asserts! (is-none (map-get? festival-awards { submission-id: submission-id, award-type: award-type })) ERR-AWARD-ALREADY-RECORDED)
    (let
      (
        (points-earned (get-award-points award-type))
        (submitter (get submitter submission))
      )
      (map-set festival-awards { submission-id: submission-id, award-type: award-type }
        {
          award-name: award-name,
          awarded-at: current-block,
          points-earned: points-earned
        }
      )
      (unwrap-panic (update-filmmaker-stats submitter u0 u1 points-earned))
      (ok true)
    )
  )
)

(define-public (deactivate-festival (festival-id uint))
  (let
    (
      (festival (unwrap! (map-get? festivals festival-id) ERR-FESTIVAL-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender (get created-by festival))) ERR-OWNER-ONLY)
    (map-set festivals festival-id (merge festival { active: false }))
    (ok true)
  )
)

(define-public (batch-submit-to-festivals (proposal-id uint) (festival-ids (list 10 uint)))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get proposer proposal)) ERR-NOT-PROPOSER)
    (asserts! (get funded proposal) ERR-PROJECT-NOT-FUNDED)
    (map submit-to-single-festival festival-ids)
    (ok true)
  )
)

(define-private (submit-to-single-festival (festival-id uint))
  (let
    (
      (festival (map-get? festivals festival-id))
      (current-proposal-id (get funds-raised (unwrap! (map-get? proposals u1) ERR-PROPOSAL-NOT-FOUND)))
    )
    (match festival
      fest
      (if (and (get active fest) (<= stacks-block-height (get submission-deadline fest)))
        (begin
          (unwrap-panic (submit-to-festival festival-id current-proposal-id))
          (ok true)
        )
        (ok false)
      )
      (ok false)
    )
  )
)

(define-private (get-award-points (award-type uint))
  (if (is-eq award-type u1)
    AWARD-POINTS-WINNER
    (if (is-eq award-type u2)
      AWARD-POINTS-RUNNER-UP
      (if (is-eq award-type u3)
        AWARD-POINTS-NOMINEE
        AWARD-POINTS-SELECTION
      )
    )
  )
)

(define-private (update-filmmaker-stats (filmmaker principal) (submissions-delta uint) (awards-delta uint) (points-delta uint))
  (let
    (
      (current-stats (default-to { total-points: u0, total-submissions: u0, total-awards: u0, last-updated: u0 } (map-get? filmmaker-reputation filmmaker)))
      (current-block stacks-block-height)
    )
    (map-set filmmaker-reputation filmmaker
      {
        total-points: (+ (get total-points current-stats) points-delta),
        total-submissions: (+ (get total-submissions current-stats) submissions-delta),
        total-awards: (+ (get total-awards current-stats) awards-delta),
        last-updated: current-block
      }
    )
    (ok true)
  )
)

;; read only functions

(define-read-only (get-festival (festival-id uint))
  (map-get? festivals festival-id)
)

(define-read-only (get-festival-submission (submission-id uint))
  (map-get? festival-submissions submission-id)
)

(define-read-only (get-festival-award (submission-id uint) (award-type uint))
  (map-get? festival-awards { submission-id: submission-id, award-type: award-type })
)

(define-read-only (get-filmmaker-reputation (filmmaker principal))
  (default-to { total-points: u0, total-submissions: u0, total-awards: u0, last-updated: u0 } (map-get? filmmaker-reputation filmmaker))
)

(define-read-only (get-festival-by-name (name (string-ascii 100)))
  (match (map-get? festival-name-registry name)
    festival-id
    (map-get? festivals festival-id)
    none
  )
)

(define-read-only (get-project-festival-submissions (proposal-id uint))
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

(define-read-only (calculate-filmmaker-rank (filmmaker principal))
  (let
    (
      (stats (get-filmmaker-reputation filmmaker))
      (total-points (get total-points stats))
      (total-submissions (get total-submissions stats))
    )
    (if (> total-submissions u0)
      (some (/ total-points total-submissions))
      none
    )
  )
)

(define-read-only (get-festival-stats)
  {
    total-festivals: (var-get total-festivals),
    next-festival-id: (var-get next-festival-id),
    next-submission-id: (var-get next-submission-id)
  }
)

(define-read-only (is-festival-active (festival-id uint))
  (match (map-get? festivals festival-id)
    festival
    (and (get active festival) (<= stacks-block-height (get submission-deadline festival)))
    false
  )
)

;; private functions





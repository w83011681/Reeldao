;; Film Talent Marketplace & Collaboration Hub
;; Connect filmmakers with talent and build project teams

(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u400))
(define-constant err-not-found (err u401))
(define-constant err-invalid-input (err u402))
(define-constant err-profile-exists (err u403))
(define-constant err-role-not-available (err u404))
(define-constant err-already-applied (err u405))
(define-constant err-not-project-owner (err u406))

;; Skill categories
(define-constant skill-director u1)
(define-constant skill-producer u2)
(define-constant skill-cinematographer u3)
(define-constant skill-editor u4)
(define-constant skill-sound-designer u5)
(define-constant skill-actor u6)
(define-constant skill-writer u7)
(define-constant skill-composer u8)

;; Role availability status
(define-constant role-open u1)
(define-constant role-filled u2)
(define-constant role-cancelled u3)

;; Application status
(define-constant application-pending u1)
(define-constant application-accepted u2)
(define-constant application-rejected u3)

;; Data variables
(define-data-var next-role-id uint u1)
(define-data-var next-application-id uint u1)
(define-data-var total-active-roles uint u0)

;; Talent profiles
(define-map talent-profiles
  { talent: principal }
  {
    display-name: (string-ascii 50),
    bio: (string-ascii 200),
    primary-skills: (list 5 uint),
    experience-level: uint,
    portfolio-link: (string-ascii 100),
    hourly-rate: uint,
    available: bool,
    created-at: uint,
    total-collaborations: uint,
    average-rating: uint
  }
)

;; Project roles
(define-map project-roles
  { role-id: uint }
  {
    proposal-id: uint,
    project-owner: principal,
    role-title: (string-ascii 50),
    role-description: (string-ascii 200),
    required-skills: (list 3 uint),
    compensation: uint,
    duration-days: uint,
    status: uint,
    posted-at: uint,
    deadline: uint
  }
)

;; Role applications
(define-map role-applications
  { application-id: uint }
  {
    role-id: uint,
    applicant: principal,
    cover-message: (string-ascii 300),
    proposed-rate: uint,
    application-status: uint,
    applied-at: uint,
    responded-at: uint
  }
)

;; Team assignments
(define-map project-teams
  { proposal-id: uint, role-type: uint }
  {
    assigned-talent: principal,
    role-id: uint,
    assigned-at: uint,
    compensation-agreed: uint,
    collaboration-active: bool
  }
)

;; Collaboration history
(define-map collaboration-history
  { talent: principal, project-owner: principal }
  {
    projects-together: uint,
    total-compensation: uint,
    average-project-rating: uint,
    last-collaboration: uint
  }
)

;; Talent ratings and reviews
(define-map talent-reviews
  { reviewer: principal, talent: principal, proposal-id: uint }
  {
    rating: uint,
    review-comment: (string-ascii 200),
    reviewed-at: uint,
    collaboration-role: uint
  }
)

;; Read-only functions
(define-read-only (get-talent-profile (talent principal))
  (map-get? talent-profiles { talent: talent })
)

(define-read-only (get-project-role (role-id uint))
  (map-get? project-roles { role-id: role-id })
)

(define-read-only (get-role-application (application-id uint))
  (map-get? role-applications { application-id: application-id })
)

(define-read-only (get-project-team-member (proposal-id uint) (role-type uint))
  (map-get? project-teams { proposal-id: proposal-id, role-type: role-type })
)

(define-read-only (get-collaboration-history (talent principal) (project-owner principal))
  (map-get? collaboration-history { talent: talent, project-owner: project-owner })
)

(define-read-only (get-marketplace-stats)
  {
    total-active-roles: (var-get total-active-roles),
    next-role-id: (var-get next-role-id),
    next-application-id: (var-get next-application-id)
  }
)

;; Public functions
(define-public (create-talent-profile (display-name (string-ascii 50)) (bio (string-ascii 200)) (primary-skills (list 5 uint)) (experience-level uint) (portfolio-link (string-ascii 100)) (hourly-rate uint))
  (let ((existing-profile (map-get? talent-profiles { talent: tx-sender })))
    (asserts! (is-none existing-profile) err-profile-exists)
    (asserts! (and (>= experience-level u1) (<= experience-level u5)) err-invalid-input)
    (asserts! (> hourly-rate u0) err-invalid-input)
    
    (map-set talent-profiles { talent: tx-sender }
      {
        display-name: display-name,
        bio: bio,
        primary-skills: primary-skills,
        experience-level: experience-level,
        portfolio-link: portfolio-link,
        hourly-rate: hourly-rate,
        available: true,
        created-at: stacks-block-height,
        total-collaborations: u0,
        average-rating: u0
      })
    
    (ok true)
  )
)

(define-public (post-project-role (proposal-id uint) (role-title (string-ascii 50)) (role-description (string-ascii 200)) (required-skills (list 3 uint)) (compensation uint) (duration-days uint) (application-deadline-blocks uint))
  (let 
    ((role-id (var-get next-role-id))
     (deadline (+ stacks-block-height application-deadline-blocks)))
    
    (asserts! (> compensation u0) err-invalid-input)
    (asserts! (> duration-days u0) err-invalid-input)
    (asserts! (> application-deadline-blocks u0) err-invalid-input)
    
    (map-set project-roles { role-id: role-id }
      {
        proposal-id: proposal-id,
        project-owner: tx-sender,
        role-title: role-title,
        role-description: role-description,
        required-skills: required-skills,
        compensation: compensation,
        duration-days: duration-days,
        status: role-open,
        posted-at: stacks-block-height,
        deadline: deadline
      })
    
    (var-set next-role-id (+ role-id u1))
    (var-set total-active-roles (+ (var-get total-active-roles) u1))
    (ok role-id)
  )
)

(define-public (apply-for-role (role-id uint) (cover-message (string-ascii 300)) (proposed-rate uint))
  (let 
    ((role (unwrap! (map-get? project-roles { role-id: role-id }) err-not-found))
     (application-id (var-get next-application-id))
     (talent-profile (unwrap! (map-get? talent-profiles { talent: tx-sender }) err-not-found)))
    
    (asserts! (is-eq (get status role) role-open) err-role-not-available)
    (asserts! (<= stacks-block-height (get deadline role)) err-role-not-available)
    (asserts! (> proposed-rate u0) err-invalid-input)
    (asserts! (get available talent-profile) err-invalid-input)
    
    ;; Check if already applied
    (asserts! (is-none (map-get? role-applications { application-id: application-id })) err-already-applied)
    
    (map-set role-applications { application-id: application-id }
      {
        role-id: role-id,
        applicant: tx-sender,
        cover-message: cover-message,
        proposed-rate: proposed-rate,
        application-status: application-pending,
        applied-at: stacks-block-height,
        responded-at: u0
      })
    
    (var-set next-application-id (+ application-id u1))
    (ok application-id)
  )
)

(define-public (respond-to-application (application-id uint) (accept bool))
  (let 
    ((application (unwrap! (map-get? role-applications { application-id: application-id }) err-not-found))
     (role (unwrap! (map-get? project-roles { role-id: (get role-id application) }) err-not-found)))
    
    (asserts! (is-eq tx-sender (get project-owner role)) err-not-project-owner)
    (asserts! (is-eq (get application-status application) application-pending) err-invalid-input)
    
    (let ((new-status (if accept application-accepted application-rejected)))
      (map-set role-applications { application-id: application-id }
        (merge application {
          application-status: new-status,
          responded-at: stacks-block-height
        }))
      
      ;; If accepted, fill the role and create team assignment
      (if accept
        (begin
          (map-set project-roles { role-id: (get role-id application) }
            (merge role { status: role-filled }))
          
          (map-set project-teams { proposal-id: (get proposal-id role), role-type: (get role-id application) }
            {
              assigned-talent: (get applicant application),
              role-id: (get role-id application),
              assigned-at: stacks-block-height,
              compensation-agreed: (get proposed-rate application),
              collaboration-active: true
            })
          
          (var-set total-active-roles (- (var-get total-active-roles) u1))
          (ok true)
        )
        (ok false)
      )
    )
  )
)

(define-public (update-talent-availability (available bool))
  (let ((profile (unwrap! (map-get? talent-profiles { talent: tx-sender }) err-not-found)))
    (map-set talent-profiles { talent: tx-sender }
      (merge profile { available: available }))
    (ok available)
  )
)

(define-public (rate-collaboration (talent principal) (proposal-id uint) (rating uint) (review-comment (string-ascii 200)) (collaboration-role uint))
  (let ((existing-review (map-get? talent-reviews { reviewer: tx-sender, talent: talent, proposal-id: proposal-id })))
    (asserts! (is-none existing-review) err-already-applied)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-input)
    
    (map-set talent-reviews { reviewer: tx-sender, talent: talent, proposal-id: proposal-id }
      {
        rating: rating,
        review-comment: review-comment,
        reviewed-at: stacks-block-height,
        collaboration-role: collaboration-role
      })
    
    ;; Update talent profile average rating
    (unwrap! (update-talent-rating talent rating) err-invalid-input)
    
    ;; Update collaboration history
    (unwrap! (update-collaboration-history talent tx-sender proposal-id) err-invalid-input)
    
    (ok true)
  )
)

;; Private helper functions
(define-private (update-talent-rating (talent principal) (new-rating uint))
  (let ((profile (unwrap! (map-get? talent-profiles { talent: talent }) err-not-found)))
    (let ((current-avg (get average-rating profile))
          (collaborations (get total-collaborations profile))
          (new-avg (if (is-eq collaborations u0) 
                     new-rating
                     (/ (+ (* current-avg collaborations) new-rating) (+ collaborations u1)))))
      
      (map-set talent-profiles { talent: talent }
        (merge profile { 
          average-rating: new-avg,
          total-collaborations: (+ collaborations u1)
        }))
      
      (ok true)
    )
  )
)

(define-private (update-collaboration-history (talent principal) (project-owner principal) (proposal-id uint))
  (let ((existing-history (default-to 
          { projects-together: u0, total-compensation: u0, average-project-rating: u0, last-collaboration: u0 }
          (map-get? collaboration-history { talent: talent, project-owner: project-owner }))))
    
    (map-set collaboration-history { talent: talent, project-owner: project-owner }
      (merge existing-history {
        projects-together: (+ (get projects-together existing-history) u1),
        last-collaboration: stacks-block-height
      }))
    
    (ok true)
  )
)

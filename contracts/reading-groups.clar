;; title: reading-groups
;; summary: Community reading groups and book club management system for libraries

(define-constant ERR-NOT-AUTHORIZED (err u500))
(define-constant ERR-GROUP-NOT-FOUND (err u501))
(define-constant ERR-ALREADY-JOINED (err u502))
(define-constant ERR-NOT-MEMBER (err u503))
(define-constant ERR-GROUP-FULL (err u504))
(define-constant ERR-INVALID-SCHEDULE (err u505))
(define-constant ERR-SESSION-NOT-FOUND (err u506))
(define-constant ERR-LIBRARY-NOT-FOUND (err u507))

(define-data-var next-group-id uint u1)
(define-data-var next-session-id uint u1)

;; Reading group definitions
(define-map reading-groups
  { group-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    library-id: principal,
    facilitator: principal,
    max-members: uint,
    current-members: uint,
    current-book-id: (optional uint),
    meeting-frequency: uint, ;; blocks between meetings
    next-meeting: uint,
    group-type: uint, ;; 1=book club, 2=study group, 3=discussion forum
    privacy-level: uint, ;; 1=public, 2=library-only, 3=invite-only
    created-at: uint,
    is-active: bool
  }
)

;; Group membership tracking
(define-map group-members
  { group-id: uint, member: principal }
  {
    joined-at: uint,
    participation-score: uint,
    discussions-attended: uint,
    books-completed: uint,
    role: uint ;; 1=member, 2=moderator, 3=facilitator
  }
)

;; Reading sessions for each group
(define-map reading-sessions
  { session-id: uint }
  {
    group-id: uint,
    book-id: uint,
    session-title: (string-ascii 150),
    session-date: uint,
    location: (string-ascii 200),
    max-attendees: uint,
    current-attendees: uint,
    discussion-topics: (list 10 (string-ascii 100)),
    session-type: uint, ;; 1=discussion, 2=author-event, 3=workshop
    status: uint ;; 1=scheduled, 2=active, 3=completed, 4=cancelled
  }
)

;; Session attendance tracking
(define-map session-attendance
  { session-id: uint, attendee: principal }
  {
    confirmed-at: uint,
    attended: bool,
    contribution-score: uint,
    feedback-submitted: bool
  }
)

;; Book discussion threads
(define-map discussion-threads
  { group-id: uint, book-id: uint }
  {
    thread-title: (string-ascii 200),
    created-by: principal,
    message-count: uint,
    last-activity: uint,
    is-active: bool
  }
)

;; Create a new reading group
(define-public (create-reading-group 
  (name (string-ascii 100))
  (description (string-ascii 500))
  (max-members uint)
  (meeting-frequency uint)
  (group-type uint)
  (privacy-level uint))
  (let
    (
      (group-id (var-get next-group-id))
      (library-data (contract-call? .Libchain get-library tx-sender))
      (first-meeting (+ stacks-block-height meeting-frequency))
    )
    
    ;; Validate caller is registered library
    (asserts! (is-some library-data) ERR-LIBRARY-NOT-FOUND)
    
    ;; Validate parameters
    (asserts! (> max-members u0) ERR-INVALID-SCHEDULE)
    (asserts! (<= max-members u50) ERR-INVALID-SCHEDULE)
    (asserts! (> meeting-frequency u144) ERR-INVALID-SCHEDULE) ;; Min 1 day
    (asserts! (and (>= group-type u1) (<= group-type u3)) ERR-INVALID-SCHEDULE)
    (asserts! (and (>= privacy-level u1) (<= privacy-level u3)) ERR-INVALID-SCHEDULE)
    
    ;; Create reading group
    (map-set reading-groups
      { group-id: group-id }
      {
        name: name,
        description: description,
        library-id: tx-sender,
        facilitator: tx-sender,
        max-members: max-members,
        current-members: u0,
        current-book-id: none,
        meeting-frequency: meeting-frequency,
        next-meeting: first-meeting,
        group-type: group-type,
        privacy-level: privacy-level,
        created-at: stacks-block-height,
        is-active: true
      })
    
    (var-set next-group-id (+ group-id u1))
    (ok group-id)
  )
)

;; Join a reading group
(define-public (join-reading-group (group-id uint))
  (let
    (
      (group-data (unwrap! (map-get? reading-groups { group-id: group-id }) ERR-GROUP-NOT-FOUND))
      (member-data (contract-call? .Libchain get-member tx-sender))
      (existing-membership (map-get? group-members { group-id: group-id, member: tx-sender }))
    )
    
    ;; Validate group and member status
    (asserts! (get is-active group-data) ERR-GROUP-NOT-FOUND)
    (asserts! (is-some member-data) ERR-NOT-AUTHORIZED)
    
    ;; Check membership constraints
    (asserts! (is-none existing-membership) ERR-ALREADY-JOINED)
    (asserts! (< (get current-members group-data) (get max-members group-data)) ERR-GROUP-FULL)
    
    ;; For library-only groups, check member's library
    (if (is-eq (get privacy-level group-data) u2)
      (asserts! (is-eq (get library-id (unwrap-panic member-data)) 
                       (get library-id group-data)) ERR-NOT-AUTHORIZED)
      true)
    
    ;; Add member to group
    (map-set group-members
      { group-id: group-id, member: tx-sender }
      {
        joined-at: stacks-block-height,
        participation-score: u0,
        discussions-attended: u0,
        books-completed: u0,
        role: u1
      })
    
    ;; Update group member count
    (map-set reading-groups
      { group-id: group-id }
      (merge group-data { current-members: (+ (get current-members group-data) u1) }))
    
    (ok true)
  )
)

;; Schedule a reading session
(define-public (schedule-reading-session 
  (group-id uint)
  (book-id uint)
  (session-title (string-ascii 150))
  (session-date uint)
  (location (string-ascii 200))
  (max-attendees uint)
  (session-type uint))
  (let
    (
      (session-id (var-get next-session-id))
      (group-data (unwrap! (map-get? reading-groups { group-id: group-id }) ERR-GROUP-NOT-FOUND))
      (member-role (get role (unwrap! (map-get? group-members { group-id: group-id, member: tx-sender }) 
                                      ERR-NOT-MEMBER)))
      (book-data (contract-call? .Libchain get-book book-id))
    )
    
    ;; Validate authorization (facilitator or moderator)
    (asserts! (>= member-role u2) ERR-NOT-AUTHORIZED)
    
    ;; Validate session parameters
    (asserts! (> session-date stacks-block-height) ERR-INVALID-SCHEDULE)
    (asserts! (> max-attendees u0) ERR-INVALID-SCHEDULE)
    (asserts! (and (>= session-type u1) (<= session-type u3)) ERR-INVALID-SCHEDULE)
    
    ;; Validate book exists
    (asserts! (is-some book-data) ERR-NOT-AUTHORIZED)
    
    ;; Create reading session
    (map-set reading-sessions
      { session-id: session-id }
      {
        group-id: group-id,
        book-id: book-id,
        session-title: session-title,
        session-date: session-date,
        location: location,
        max-attendees: max-attendees,
        current-attendees: u0,
        discussion-topics: (list),
        session-type: session-type,
        status: u1
      })
    
    ;; Update group's next meeting if this is sooner
    (if (< session-date (get next-meeting group-data))
      (map-set reading-groups
        { group-id: group-id }
        (merge group-data { next-meeting: session-date, current-book-id: (some book-id) }))
      true)
    
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

;; Confirm attendance for a reading session
(define-public (confirm-session-attendance (session-id uint))
  (let
    (
      (session-data (unwrap! (map-get? reading-sessions { session-id: session-id }) ERR-SESSION-NOT-FOUND))
      (group-id (get group-id session-data))
      (member-data (unwrap! (map-get? group-members { group-id: group-id, member: tx-sender }) ERR-NOT-MEMBER))
      (existing-attendance (map-get? session-attendance { session-id: session-id, attendee: tx-sender }))
    )
    
    ;; Validate session is still scheduleable
    (asserts! (is-eq (get status session-data) u1) ERR-INVALID-SCHEDULE)
    (asserts! (< (get current-attendees session-data) (get max-attendees session-data)) ERR-GROUP-FULL)
    (asserts! (is-none existing-attendance) ERR-ALREADY-JOINED)
    
    ;; Confirm attendance
    (map-set session-attendance
      { session-id: session-id, attendee: tx-sender }
      {
        confirmed-at: stacks-block-height,
        attended: false,
        contribution-score: u0,
        feedback-submitted: false
      })
    
    ;; Update session attendance count
    (map-set reading-sessions
      { session-id: session-id }
      (merge session-data { current-attendees: (+ (get current-attendees session-data) u1) }))
    
    (ok true)
  )
)

;; Mark session as completed and award participation points
(define-public (complete-session (session-id uint) (attendees-list (list 20 principal)))
  (let
    (
      (session-data (unwrap! (map-get? reading-sessions { session-id: session-id }) ERR-SESSION-NOT-FOUND))
      (group-id (get group-id session-data))
      (facilitator-member (unwrap! (map-get? group-members { group-id: group-id, member: tx-sender }) 
                                   ERR-NOT-MEMBER))
    )
    
    ;; Only facilitator can mark sessions complete
    (asserts! (>= (get role facilitator-member) u3) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session-data) u1) ERR-INVALID-SCHEDULE)
    
    ;; Mark session as completed
    (map-set reading-sessions
      { session-id: session-id }
      (merge session-data { status: u3 }))
    
    ;; Award participation points to attendees
    (ok (map process-session-attendance attendees-list))
  )
)

;; Process attendance for individual member
(define-private (process-session-attendance (attendee principal))
  (let
    (
      (session-id (var-get next-session-id))
      (session-data (unwrap-panic (map-get? reading-sessions { session-id: (- session-id u1) })))
      (group-id (get group-id session-data))
      (member-data (unwrap-panic (map-get? group-members { group-id: group-id, member: attendee })))
    )
    
    ;; Update member participation statistics
    (map-set group-members
      { group-id: group-id, member: attendee }
      (merge member-data {
        participation-score: (+ (get participation-score member-data) u10),
        discussions-attended: (+ (get discussions-attended member-data) u1)
      }))
    
    ;; Mark attendance as completed
    (map-set session-attendance
      { session-id: (- session-id u1), attendee: attendee }
      (merge (unwrap-panic (map-get? session-attendance 
                           { session-id: (- session-id u1), attendee: attendee }))
             { attended: true, contribution-score: u10 }))
    
    true
  )
)

;; Read-only functions
(define-read-only (get-reading-group (group-id uint))
  (map-get? reading-groups { group-id: group-id })
)

(define-read-only (get-member-group-status (group-id uint) (member principal))
  (map-get? group-members { group-id: group-id, member: member })
)

(define-read-only (get-session-details (session-id uint))
  (map-get? reading-sessions { session-id: session-id })
)

(define-read-only (get-session-attendance-status (session-id uint) (attendee principal))
  (map-get? session-attendance { session-id: session-id, attendee: attendee })
)

(define-read-only (get-discussion-thread (group-id uint) (book-id uint))
  (map-get? discussion-threads { group-id: group-id, book-id: book-id })
)

(define-read-only (calculate-member-engagement (group-id uint) (member principal))
  (let
    (
      (member-data (map-get? group-members { group-id: group-id, member: member }))
    )
    (match member-data
      data (let
        (
          (attendance-rate (if (> (get discussions-attended data) u0)
                             (/ (* (get participation-score data) u100) 
                                (get discussions-attended data))
                             u0))
          (completion-rate (if (> (get books-completed data) u0)
                             (* (get books-completed data) u20)
                             u0))
        )
        (ok (+ attendance-rate completion-rate)))
      (ok u0)
    )
  )
)

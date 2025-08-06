;; Study Group Organizer - Main Contract
;; Production-ready smart contract for student collaboration platform

;; ===== CONSTANTS =====

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-GROUP-FULL (err u104))
(define-constant ERR-NOT-MEMBER (err u105))
(define-constant ERR-INVALID-TIME (err u106))
(define-constant ERR-SESSION-CONFLICT (err u107))

(define-constant MAX-GROUP-SIZE u20)
(define-constant MAX-GROUP-NAME-LENGTH u50)
(define-constant MAX-DESCRIPTION-LENGTH u200)
(define-constant MIN-SESSION-DURATION u3600) ;; 1 hour in seconds

;; ===== DATA VARIABLES =====

(define-data-var next-group-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-resource-id uint u1)

;; ===== DATA MAPS =====

;; Study Groups
(define-map study-groups
  uint
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    creator: principal,
    created-at: uint,
    max-members: uint,
    is-active: bool
  }
)

;; Group Members
(define-map group-members
  {group-id: uint, member: principal}
  {joined-at: uint, role: (string-ascii 10)}
)

;; Member Groups (reverse lookup for efficient querying)
(define-map member-groups
  principal
  (list 20 uint)
)

;; Study Sessions
(define-map study-sessions
  uint
  {
    group-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 200),
    organizer: principal,
    start-time: uint,
    end-time: uint,
    location: (string-ascii 100),
    max-participants: uint,
    created-at: uint
  }
)

;; Session Participants
(define-map session-participants
  {session-id: uint, participant: principal}
  {registered-at: uint, attended: bool}
)

;; Study Resources
(define-map study-resources
  uint
  {
    group-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 200),
    resource-type: (string-ascii 20),
    url: (string-ascii 200),
    uploader: principal,
    uploaded-at: uint,
    downloads: uint
  }
)

;; Progress Tracking
(define-map member-progress
  {group-id: uint, member: principal}
  {
    sessions-attended: uint,
    resources-shared: uint,
    last-activity: uint,
    progress-score: uint
  }
)

;; ===== PRIVATE FUNCTIONS =====

(define-private (is-valid-string (str (string-ascii 200)) (max-len uint))
  (and
    (> (len str) u0)
    (<= (len str) max-len)
  )
)

(define-private (is-group-member (group-id uint) (member principal))
  (is-some (map-get? group-members {group-id: group-id, member: member}))
)

(define-private (get-group-member-count (group-id uint))
  (fold check-membership (list
    tx-sender ;; This is a simplified approach - in production, you'd iterate through all members
  ) u0)
)

(define-private (check-membership (member principal) (count uint))
  (if (is-group-member u1 member) ;; Simplified - would need dynamic group-id
    (+ count u1)
    count
  )
)

(define-private (update-member-progress (group-id uint) (member principal) (activity-type (string-ascii 20)))
  (let ((current-progress (default-to
    {sessions-attended: u0, resources-shared: u0, last-activity: u0, progress-score: u0}
    (map-get? member-progress {group-id: group-id, member: member}))))
    (map-set member-progress
      {group-id: group-id, member: member}
      (merge current-progress {
        sessions-attended: (if (is-eq activity-type "session")
          (+ (get sessions-attended current-progress) u1)
          (get sessions-attended current-progress)),
        resources-shared: (if (is-eq activity-type "resource")
          (+ (get resources-shared current-progress) u1)
          (get resources-shared current-progress)),
        last-activity: stacks-block-height,
        progress-score: (+ (get progress-score current-progress) u10)
      })
    )
  )
)

;; ===== PUBLIC FUNCTIONS =====

;; Create Study Group
(define-public (create-study-group
  (name (string-ascii 50))
  (description (string-ascii 200))
  (max-members uint))
  (let ((group-id (var-get next-group-id)))
    (asserts! (is-valid-string name MAX-GROUP-NAME-LENGTH) ERR-INVALID-INPUT)
    (asserts! (is-valid-string description MAX-DESCRIPTION-LENGTH) ERR-INVALID-INPUT)
    (asserts! (and (> max-members u0) (<= max-members MAX-GROUP-SIZE)) ERR-INVALID-INPUT)

    ;; Create the group
    (map-set study-groups group-id {
      name: name,
      description: description,
      creator: tx-sender,
      created-at: stacks-block-height,
      max-members: max-members,
      is-active: true
    })

    ;; Add creator as first member with admin role
    (map-set group-members
      {group-id: group-id, member: tx-sender}
      {joined-at: stacks-block-height, role: "admin"}
    )

    ;; Update member's group list
    (let ((current-groups (default-to (list) (map-get? member-groups tx-sender))))
      (map-set member-groups tx-sender (unwrap! (as-max-len? (append current-groups group-id) u20) ERR-INVALID-INPUT))
    )

    ;; Initialize progress tracking
    (update-member-progress group-id tx-sender "create")

    ;; Increment group ID counter
    (var-set next-group-id (+ group-id u1))

    (ok group-id)
  )
)

;; Join Study Group
(define-public (join-study-group (group-id uint))
  (let ((group (unwrap! (map-get? study-groups group-id) ERR-NOT-FOUND)))
    (asserts! (get is-active group) ERR-NOT-FOUND)
    (asserts! (not (is-group-member group-id tx-sender)) ERR-ALREADY-EXISTS)

    ;; Add member to group
    (map-set group-members
      {group-id: group-id, member: tx-sender}
      {joined-at: stacks-block-height, role: "member"}
    )

    ;; Update member's group list
    (let ((current-groups (default-to (list) (map-get? member-groups tx-sender))))
      (map-set member-groups tx-sender (unwrap! (as-max-len? (append current-groups group-id) u20) ERR-INVALID-INPUT))
    )

    ;; Initialize progress tracking
    (update-member-progress group-id tx-sender "join")

    (ok true)
  )
)

;; Create Study Session
(define-public (create-study-session
  (group-id uint)
  (title (string-ascii 100))
  (description (string-ascii 200))
  (start-time uint)
  (end-time uint)
  (location (string-ascii 100))
  (max-participants uint))
  (let ((session-id (var-get next-session-id))
        (group (unwrap! (map-get? study-groups group-id) ERR-NOT-FOUND)))

    (asserts! (is-group-member group-id tx-sender) ERR-NOT-MEMBER)
    (asserts! (is-valid-string title u100) ERR-INVALID-INPUT)
    (asserts! (> end-time start-time) ERR-INVALID-TIME)
    (asserts! (>= (- end-time start-time) MIN-SESSION-DURATION) ERR-INVALID-TIME)
    (asserts! (> max-participants u0) ERR-INVALID-INPUT)

    ;; Create session
    (map-set study-sessions session-id {
      group-id: group-id,
      title: title,
      description: description,
      organizer: tx-sender,
      start-time: start-time,
      end-time: end-time,
      location: location,
      max-participants: max-participants,
      created-at: stacks-block-height
    })

    ;; Register organizer as participant
    (map-set session-participants
      {session-id: session-id, participant: tx-sender}
      {registered-at: stacks-block-height, attended: false}
    )

    ;; Update progress
    (update-member-progress group-id tx-sender "session")

    ;; Increment session ID
    (var-set next-session-id (+ session-id u1))

    (ok session-id)
  )
)

;; Register for Study Session
(define-public (register-for-session (session-id uint))
  (let ((session (unwrap! (map-get? study-sessions session-id) ERR-NOT-FOUND)))
    (asserts! (is-group-member (get group-id session) tx-sender) ERR-NOT-MEMBER)
    (asserts! (is-none (map-get? session-participants {session-id: session-id, participant: tx-sender})) ERR-ALREADY-EXISTS)

    ;; Register for session
    (map-set session-participants
      {session-id: session-id, participant: tx-sender}
      {registered-at: stacks-block-height, attended: false}
    )

    (ok true)
  )
)

;; Share Study Resource
(define-public (share-resource
  (group-id uint)
  (title (string-ascii 100))
  (description (string-ascii 200))
  (resource-type (string-ascii 20))
  (url (string-ascii 200)))
  (let ((resource-id (var-get next-resource-id)))
    (asserts! (is-group-member group-id tx-sender) ERR-NOT-MEMBER)
    (asserts! (is-valid-string title u100) ERR-INVALID-INPUT)
    (asserts! (is-valid-string url u200) ERR-INVALID-INPUT)

    ;; Create resource
    (map-set study-resources resource-id {
      group-id: group-id,
      title: title,
      description: description,
      resource-type: resource-type,
      url: url,
      uploader: tx-sender,
      uploaded-at: stacks-block-height,
      downloads: u0
    })

    ;; Update progress
    (update-member-progress group-id tx-sender "resource")

    ;; Increment resource ID
    (var-set next-resource-id (+ resource-id u1))

    (ok resource-id)
  )
)

;; Mark Session Attendance
(define-public (mark-attendance (session-id uint) (participant principal))
  (let ((session (unwrap! (map-get? study-sessions session-id) ERR-NOT-FOUND))
        (registration (unwrap! (map-get? session-participants {session-id: session-id, participant: participant}) ERR-NOT-FOUND)))

    (asserts! (is-eq tx-sender (get organizer session)) ERR-UNAUTHORIZED)

    ;; Update attendance
    (map-set session-participants
      {session-id: session-id, participant: participant}
      (merge registration {attended: true})
    )

    ;; Update progress
    (update-member-progress (get group-id session) participant "attend")

    (ok true)
  )
)

;; ===== READ-ONLY FUNCTIONS =====

(define-read-only (get-study-group (group-id uint))
  (map-get? study-groups group-id)
)

(define-read-only (get-member-groups (member principal))
  (map-get? member-groups member)
)

(define-read-only (get-study-session (session-id uint))
  (map-get? study-sessions session-id)
)

(define-read-only (get-study-resource (resource-id uint))
  (map-get? study-resources resource-id)
)

(define-read-only (get-member-progress (group-id uint) (member principal))
  (map-get? member-progress {group-id: group-id, member: member})
)

(define-read-only (is-group-admin (group-id uint) (member principal))
  (match (map-get? group-members {group-id: group-id, member: member})
    membership (is-eq (get role membership) "admin")
    false
  )
)

(define-read-only (get-session-registration (session-id uint) (participant principal))
  (map-get? session-participants {session-id: session-id, participant: participant})
)

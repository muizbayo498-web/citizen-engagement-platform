;; Citizen Engagement Platform
;; Community participation system with town hall coordination and feedback collection

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-INPUT (err u103))

;; Data variables
(define-data-var platform-admin principal tx-sender)
(define-data-var next-event-id uint u1)
(define-data-var next-survey-id uint u1)

;; Event types
(define-constant EVENT-TOWN-HALL u1)
(define-constant EVENT-PUBLIC-HEARING u2)
(define-constant EVENT-WORKSHOP u3)
(define-constant EVENT-FORUM u4)

;; Data maps
(define-map community-events
  { event-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    event-type: uint,
    organizer: principal,
    scheduled-date: uint,
    location: (string-ascii 200),
    max-attendees: uint,
    current-attendees: uint,
    active: bool
  }
)

(define-map event-attendees
  { event-id: uint, attendee: principal }
  { registered-at: uint, attended: bool }
)

(define-map public-surveys
  { survey-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    creator: principal,
    created-at: uint,
    closes-at: uint,
    total-responses: uint,
    active: bool
  }
)

(define-map survey-responses
  { survey-id: uint, respondent: principal }
  {
    response-text: (string-ascii 500),
    rating: uint,
    submitted-at: uint
  }
)

(define-map citizen-feedback
  { feedback-id: uint }
  {
    citizen: principal,
    topic: (string-ascii 100),
    feedback-text: (string-ascii 500),
    priority: uint,
    submitted-at: uint,
    reviewed: bool
  }
)

(define-map authorized-organizers
  { organizer: principal }
  { authorized: bool, department: (string-ascii 50) }
)

;; Public functions
(define-public (create-event (title (string-ascii 100)) (description (string-ascii 300)) (event-type uint) (scheduled-date uint) (location (string-ascii 200)) (max-attendees uint))
  (let
    (
      (event-id (var-get next-event-id))
    )
    (asserts! (is-authorized-organizer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= event-type EVENT-FORUM) ERR-INVALID-INPUT)
    (asserts! (>= event-type EVENT-TOWN-HALL) ERR-INVALID-INPUT)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    
    (map-set community-events
      { event-id: event-id }
      {
        title: title,
        description: description,
        event-type: event-type,
        organizer: tx-sender,
        scheduled-date: scheduled-date,
        location: location,
        max-attendees: max-attendees,
        current-attendees: u0,
        active: true
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

(define-public (register-for-event (event-id uint))
  (let
    (
      (event (unwrap! (map-get? community-events { event-id: event-id }) ERR-NOT-FOUND))
    )
    (asserts! (get active event) ERR-INVALID-INPUT)
    (asserts! (< (get current-attendees event) (get max-attendees event)) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? event-attendees { event-id: event-id, attendee: tx-sender })) ERR-ALREADY-EXISTS)
    
    (map-set event-attendees
      { event-id: event-id, attendee: tx-sender }
      { registered-at: stacks-block-height, attended: false }
    )
    
    (map-set community-events
      { event-id: event-id }
      (merge event { current-attendees: (+ (get current-attendees event) u1) })
    )
    
    (ok true)
  )
)

(define-public (create-survey (title (string-ascii 100)) (description (string-ascii 300)) (duration-blocks uint))
  (let
    (
      (survey-id (var-get next-survey-id))
    )
    (asserts! (is-authorized-organizer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    
    (map-set public-surveys
      { survey-id: survey-id }
      {
        title: title,
        description: description,
        creator: tx-sender,
        created-at: stacks-block-height,
        closes-at: (+ stacks-block-height duration-blocks),
        total-responses: u0,
        active: true
      }
    )
    
    (var-set next-survey-id (+ survey-id u1))
    (ok survey-id)
  )
)

(define-public (respond-to-survey (survey-id uint) (response-text (string-ascii 500)) (rating uint))
  (let
    (
      (survey (unwrap! (map-get? public-surveys { survey-id: survey-id }) ERR-NOT-FOUND))
    )
    (asserts! (get active survey) ERR-INVALID-INPUT)
    (asserts! (< stacks-block-height (get closes-at survey)) ERR-INVALID-INPUT)
    (asserts! (<= rating u5) ERR-INVALID-INPUT)
    (asserts! (>= rating u1) ERR-INVALID-INPUT)
    (asserts! (is-none (map-get? survey-responses { survey-id: survey-id, respondent: tx-sender })) ERR-ALREADY-EXISTS)
    
    (map-set survey-responses
      { survey-id: survey-id, respondent: tx-sender }
      {
        response-text: response-text,
        rating: rating,
        submitted-at: stacks-block-height
      }
    )
    
    (map-set public-surveys
      { survey-id: survey-id }
      (merge survey { total-responses: (+ (get total-responses survey) u1) })
    )
    
    (ok true)
  )
)

(define-public (submit-feedback (topic (string-ascii 100)) (feedback-text (string-ascii 500)) (priority uint))
  (let
    (
      (feedback-id (+ (var-get next-event-id) (var-get next-survey-id)))
    )
    (asserts! (> (len topic) u0) ERR-INVALID-INPUT)
    (asserts! (> (len feedback-text) u0) ERR-INVALID-INPUT)
    (asserts! (<= priority u5) ERR-INVALID-INPUT)
    (asserts! (>= priority u1) ERR-INVALID-INPUT)
    
    (map-set citizen-feedback
      { feedback-id: feedback-id }
      {
        citizen: tx-sender,
        topic: topic,
        feedback-text: feedback-text,
        priority: priority,
        submitted-at: stacks-block-height,
        reviewed: false
      }
    )
    
    (ok feedback-id)
  )
)

(define-public (authorize-organizer (organizer principal) (department (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get platform-admin)) ERR-NOT-AUTHORIZED)
    (map-set authorized-organizers
      { organizer: organizer }
      { authorized: true, department: department }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-event (event-id uint))
  (map-get? community-events { event-id: event-id })
)

(define-read-only (get-survey (survey-id uint))
  (map-get? public-surveys { survey-id: survey-id })
)

(define-read-only (get-feedback (feedback-id uint))
  (map-get? citizen-feedback { feedback-id: feedback-id })
)

(define-read-only (is-registered (event-id uint) (attendee principal))
  (is-some (map-get? event-attendees { event-id: event-id, attendee: attendee }))
)

(define-read-only (is-authorized-organizer (user principal))
  (match (map-get? authorized-organizers { organizer: user })
    some-auth (get authorized some-auth)
    false
  )
)

(define-read-only (is-survey-active (survey-id uint))
  (match (map-get? public-surveys { survey-id: survey-id })
    some-survey (and (get active some-survey) (< stacks-block-height (get closes-at some-survey)))
    false
  )
)

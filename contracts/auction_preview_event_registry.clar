;; title: auction_preview_event_registry
;; version: 1.0.0
;; summary: Smart contract for Auction Preview Event Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-EVENT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EVENT-CLOSED u410)

(define-data-var event-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map events
  { event-id: uint }
  {
    title: (string-ascii 100),
    organizer: principal,
    description: (string-ascii 500),
    preview-date: uint,
    auction-date: uint,
    location: (string-ascii 100),
    max-attendees: uint,
    registered-count: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map event-registrations
  { event-id: uint, attendee: principal }
  {
    registered-at: uint,
    attended: bool
  }
)

(define-map event-organizers
  { organizer: principal }
  {
    total-events: uint,
    is-verified: bool
  }
)

(define-public (create-preview-event
  (title (string-ascii 100))
  (description (string-ascii 500))
  (preview-date uint)
  (auction-date uint)
  (location (string-ascii 100))
  (max-attendees uint)
)
  (let ((event-id (+ (var-get event-counter) u1)))
    (if (> max-attendees u0)
      (begin
        (map-set events
          { event-id: event-id }
          {
            title: title,
            organizer: tx-sender,
            description: description,
            preview-date: preview-date,
            auction-date: auction-date,
            location: location,
            max-attendees: max-attendees,
            registered-count: u0,
            is-active: true,
            created-at: burn-block-height
          }
        )
        (var-set event-counter event-id)
        (ok event-id)
      )
      (err ERR-INVALID-EVENT)
    )
  )
)

(define-public (register-for-event (event-id uint))
  (let (
    (event (map-get? events { event-id: event-id }))
  )
    (match event
      event-data
        (if (and (get is-active event-data) (< (get registered-count event-data) (get max-attendees event-data)))
          (begin
            (map-set event-registrations
              { event-id: event-id, attendee: tx-sender }
              {
                registered-at: burn-block-height,
                attended: false
              }
            )
            (map-set events
              { event-id: event-id }
              (merge event-data { registered-count: (+ (get registered-count event-data) u1) })
            )
            (ok true)
          )
          (err ERR-EVENT-CLOSED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (close-event (event-id uint))
  (let (
    (event (map-get? events { event-id: event-id }))
  )
    (match event
      event-data
        (if (is-eq (get organizer event-data) tx-sender)
          (begin
            (map-set events
              { event-id: event-id }
              (merge event-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (mark-attendance (event-id uint) (attendee principal))
  (let (
    (event (map-get? events { event-id: event-id }))
    (registration (map-get? event-registrations { event-id: event-id, attendee: attendee }))
  )
    (match event
      event-data
        (if (is-eq (get organizer event-data) tx-sender)
          (match registration
            reg-data
              (begin
                (map-set event-registrations
                  { event-id: event-id, attendee: attendee }
                  (merge reg-data { attended: true })
                )
                (ok true)
              )
            (err ERR-NOT-FOUND)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id })
)

(define-read-only (get-registration (event-id uint) (attendee principal))
  (map-get? event-registrations { event-id: event-id, attendee: attendee })
)

(define-read-only (get-event-count)
  (ok (var-get event-counter))
)

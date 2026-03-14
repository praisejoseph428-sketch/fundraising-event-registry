;; title: fundraising_event_registry
;; version: 1.0.0
;; summary: Smart contract for Fundraising Event Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-FUNDS u402)

(define-data-var event-counter uint u0)
(define-data-var total-raised uint u0)

(define-map events
  { event-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    goal-amount: uint,
    raised-amount: uint,
    deadline: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map event-donors
  { event-id: uint, donor: principal }
  { amount: uint, donated-at: uint }
)

(define-map organizer-events
  { organizer: principal, index: uint }
  { event-id: uint }
)

(define-read-only (get-event (event-id uint))
  (map-get? events { event-id: event-id })
)

(define-read-only (get-event-progress (event-id uint))
  (let
    ((event (map-get? events { event-id: event-id })))
    (if (is-some event)
      (ok {
        raised: (get raised-amount (unwrap! event (err ERR-NOT-FOUND))),
        goal: (get goal-amount (unwrap! event (err ERR-NOT-FOUND))),
        percentage: (/ (* (get raised-amount (unwrap! event (err ERR-NOT-FOUND))) u100) (get goal-amount (unwrap! event (err ERR-NOT-FOUND))))
      })
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-donor-contribution (event-id uint) (donor principal))
  (map-get? event-donors { event-id: event-id, donor: donor })
)

(define-public (create-event (title (string-ascii 100)) (description (string-ascii 500)) (goal-amount uint) (deadline uint))
  (let
    ((new-id (var-get event-counter)))
    (if (and (> goal-amount u0) (> deadline burn-block-height))
      (begin
        (map-set events
          { event-id: new-id }
          {
            organizer: tx-sender,
            title: title,
            description: description,
            goal-amount: goal-amount,
            raised-amount: u0,
            deadline: deadline,
            created-at: burn-block-height,
            status: "active"
          }
        )
        (var-set event-counter (+ new-id u1))
        (ok new-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (donate (event-id uint) (amount uint))
  (let
    ((event (map-get? events { event-id: event-id })))
    (if (is-none event)
      (err ERR-NOT-FOUND)
      (let
        ((current-event (unwrap! event (err ERR-NOT-FOUND))))
        (if (or (>= burn-block-height (get deadline current-event)) (not (is-eq "active" (get status current-event))))
          (err ERR-INVALID-INPUT)
          (begin
            (map-set events
              { event-id: event-id }
              (merge current-event { raised-amount: (+ (get raised-amount current-event) amount) })
            )
            (map-set event-donors
              { event-id: event-id, donor: tx-sender }
              { amount: amount, donated-at: burn-block-height }
            )
            (var-set total-raised (+ (var-get total-raised) amount))
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (close-event (event-id uint))
  (let
    ((event (map-get? events { event-id: event-id })))
    (if (is-none event)
      (err ERR-NOT-FOUND)
      (let
        ((current-event (unwrap! event (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get organizer current-event)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set events
              { event-id: event-id }
              (merge current-event { status: "closed" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (update-event-status (event-id uint) (new-status (string-ascii 20)))
  (let
    ((event (map-get? events { event-id: event-id })))
    (if (is-none event)
      (err ERR-NOT-FOUND)
      (let
        ((current-event (unwrap! event (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get organizer current-event)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set events
              { event-id: event-id }
              (merge current-event { status: new-status })
            )
            (ok true)
          )
        )
      )
    )
  )
)

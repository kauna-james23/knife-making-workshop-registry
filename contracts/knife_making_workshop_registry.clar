;; title: knife_making_workshop_registry
;; version: 1.0.0
;; summary: Smart contract for Knife Making Workshop Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-WORKSHOP-FULL u503)

(define-data-var next-workshop-id uint u1)
(define-data-var next-participant-id uint u1)

(define-map workshops
  { workshop-id: uint }
  {
    instructor: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    max-participants: uint,
    current-participants: uint,
    skill-level: (string-ascii 20),
    price-ustx: uint,
    created-at: uint,
    active: bool
  }
)

(define-map participants
  { participant-id: uint }
  {
    workshop-id: uint,
    attendee: principal,
    registered-at: uint,
    attended: bool
  }
)

(define-map workshop-registrations
  { workshop-id: uint, attendee: principal }
  { participant-id: uint }
)

(define-read-only (get-workshop (workshop-id uint))
  (map-get? workshops { workshop-id: workshop-id })
)

(define-read-only (get-participant (participant-id uint))
  (map-get? participants { participant-id: participant-id })
)

(define-read-only (is-registered (workshop-id uint) (attendee principal))
  (is-some (map-get? workshop-registrations { workshop-id: workshop-id, attendee: attendee }))
)

(define-public (create-workshop (title (string-ascii 100)) (description (string-ascii 500)) (max-participants uint) (skill-level (string-ascii 20)) (price-ustx uint))
  (let ((workshop-id (var-get next-workshop-id)))
    (map-set workshops
      { workshop-id: workshop-id }
      {
        instructor: tx-sender,
        title: title,
        description: description,
        max-participants: max-participants,
        current-participants: u0,
        skill-level: skill-level,
        price-ustx: price-ustx,
        created-at: burn-block-height,
        active: true
      }
    )
    (var-set next-workshop-id (+ workshop-id u1))
    (ok workshop-id)
  )
)

(define-public (register-participant (workshop-id uint))
  (let ((workshop (map-get? workshops { workshop-id: workshop-id })))
    (match workshop
      workshop-data
      (if (>= (get current-participants workshop-data) (get max-participants workshop-data))
        (err ERR-WORKSHOP-FULL)
        (if (is-some (map-get? workshop-registrations { workshop-id: workshop-id, attendee: tx-sender }))
          (err ERR-ALREADY-EXISTS)
          (let ((participant-id (var-get next-participant-id)))
            (map-set participants
              { participant-id: participant-id }
              {
                workshop-id: workshop-id,
                attendee: tx-sender,
                registered-at: burn-block-height,
                attended: false
              }
            )
            (map-set workshop-registrations
              { workshop-id: workshop-id, attendee: tx-sender }
              { participant-id: participant-id }
            )
            (map-set workshops
              { workshop-id: workshop-id }
              (merge workshop-data { current-participants: (+ (get current-participants workshop-data) u1) })
            )
            (var-set next-participant-id (+ participant-id u1))
            (ok participant-id)
          )
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (mark-attended (participant-id uint))
  (let ((participant (map-get? participants { participant-id: participant-id })))
    (match participant
      participant-data
      (let ((workshop (map-get? workshops { workshop-id: (get workshop-id participant-data) })))
        (match workshop
          workshop-data
          (if (not (is-eq (get instructor workshop-data) tx-sender))
            (err ERR-UNAUTHORIZED)
            (begin
              (map-set participants
                { participant-id: participant-id }
                (merge participant-data { attended: true })
              )
              (ok true)
            )
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-workshop (workshop-id uint))
  (let ((workshop (map-get? workshops { workshop-id: workshop-id })))
    (match workshop
      workshop-data
      (if (not (is-eq (get instructor workshop-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set workshops
            { workshop-id: workshop-id }
            (merge workshop-data { active: false })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

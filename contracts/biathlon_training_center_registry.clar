;; title: biathlon_training_center_registry
;; version: 1.0.0
;; summary: Smart contract for Biathlon Training Center Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var center-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map centers
  { center-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 150),
    created-at: uint,
    updated-at: uint,
    active: bool,
    ski-courses: uint,
    run-courses: uint
  }
)

(define-map center-coaches
  { center-id: uint, coach-address: principal }
  {
    name: (string-ascii 50),
    specialty: (string-ascii 30),
    certified: bool,
    added-at: uint
  }
)

(define-map member-registrations
  { center-id: uint, member: principal }
  {
    registration-date: uint,
    membership-level: uint,
    active: bool
  }
)

(define-read-only (get-center (center-id uint))
  (map-get? centers { center-id: center-id })
)

(define-read-only (get-center-coaches (center-id uint))
  (map-get? center-coaches { center-id: center-id, coach-address: tx-sender })
)

(define-read-only (is-member-registered (center-id uint) (member principal))
  (match (map-get? member-registrations { center-id: center-id, member: member })
    registration (get active registration)
    false
  )
)

(define-public (register-training-center (name (string-ascii 100)) (location (string-ascii 150)) (ski-courses uint) (run-courses uint))
  (let ((new-id (+ (var-get center-counter) u1)))
    (map-set centers
      { center-id: new-id }
      {
        name: name,
        owner: tx-sender,
        location: location,
        created-at: burn-block-height,
        updated-at: burn-block-height,
        active: true,
        ski-courses: ski-courses,
        run-courses: run-courses
      }
    )
    (var-set center-counter new-id)
    (ok new-id)
  )
)

(define-public (add-coach (center-id uint) (coach-address principal) (name (string-ascii 50)) (specialty (string-ascii 30)))
  (let ((center (map-get? centers { center-id: center-id })))
    (match center
      center-data
      (if (is-eq tx-sender (get owner center-data))
        (begin
          (map-set center-coaches
            { center-id: center-id, coach-address: coach-address }
            {
              name: name,
              specialty: specialty,
              certified: false,
              added-at: burn-block-height
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-member (center-id uint) (membership-level uint))
  (let ((center (map-get? centers { center-id: center-id })))
    (match center
      center-data
      (if (get active center-data)
        (begin
          (map-set member-registrations
            { center-id: center-id, member: tx-sender }
            {
              registration-date: burn-block-height,
              membership-level: membership-level,
              active: true
            }
          )
          (ok true)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (certify-coach (center-id uint) (coach-address principal))
  (let ((center (map-get? centers { center-id: center-id })))
    (match center
      center-data
      (if (is-eq tx-sender (get owner center-data))
        (match (map-get? center-coaches { center-id: center-id, coach-address: coach-address })
          coach-data
          (begin
            (map-set center-coaches
              { center-id: center-id, coach-address: coach-address }
              (merge coach-data { certified: true })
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

(define-public (deactivate-center (center-id uint))
  (let ((center (map-get? centers { center-id: center-id })))
    (match center
      center-data
      (if (is-eq tx-sender (get owner center-data))
        (begin
          (map-set centers
            { center-id: center-id }
            (merge center-data { active: false, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; title: dog_daycare_registry
;; version: 1.0.0
;; summary: Smart contract for Dog Daycare Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-dog-id uint u1)
(define-data-var next-facility-id uint u1)

(define-map dogs
  { dog-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    breed: (string-ascii 50),
    age: uint,
    registered-at: uint
  }
)

(define-map facilities
  { facility-id: uint }
  {
    manager: principal,
    name: (string-ascii 100),
    address: (string-ascii 100),
    capacity: uint,
    created-at: uint
  }
)

(define-map checkins
  { checkin-id: uint }
  {
    dog-id: uint,
    facility-id: uint,
    check-in-time: uint,
    check-out-time: (optional uint)
  }
)

(define-map facility-dogs
  { facility-id: uint, dog-id: uint }
  { checked-in: bool }
)

(define-data-var next-checkin-id uint u1)

(define-public (register-dog (name (string-ascii 50)) (breed (string-ascii 50)) (age uint))
  (let
    (
      (dog-id (var-get next-dog-id))
    )
    (map-set dogs
      { dog-id: dog-id }
      {
        owner: tx-sender,
        name: name,
        breed: breed,
        age: age,
        registered-at: burn-block-height
      }
    )
    (var-set next-dog-id (+ dog-id u1))
    (ok dog-id)
  )
)

(define-public (register-facility (name (string-ascii 100)) (address (string-ascii 100)) (capacity uint))
  (let
    (
      (facility-id (var-get next-facility-id))
    )
    (map-set facilities
      { facility-id: facility-id }
      {
        manager: tx-sender,
        name: name,
        address: address,
        capacity: capacity,
        created-at: burn-block-height
      }
    )
    (var-set next-facility-id (+ facility-id u1))
    (ok facility-id)
  )
)

(define-public (check-in-dog (dog-id uint) (facility-id uint))
  (let
    (
      (dog (map-get? dogs { dog-id: dog-id }))
      (facility (map-get? facilities { facility-id: facility-id }))
      (checkin-id (var-get next-checkin-id))
    )
    (match dog
      dog-data
        (match facility
          facility-data
            (begin
              (map-set facility-dogs
                { facility-id: facility-id, dog-id: dog-id }
                { checked-in: true }
              )
              (map-set checkins
                { checkin-id: checkin-id }
                {
                  dog-id: dog-id,
                  facility-id: facility-id,
                  check-in-time: burn-block-height,
                  check-out-time: none
                }
              )
              (var-set next-checkin-id (+ checkin-id u1))
              (ok checkin-id)
            )
          (err ERR-NOT-FOUND)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (check-out-dog (checkin-id uint))
  (let
    (
      (checkin (map-get? checkins { checkin-id: checkin-id }))
    )
    (match checkin
      checkin-data
        (begin
          (map-set checkins
            { checkin-id: checkin-id }
            (merge checkin-data { check-out-time: (some burn-block-height) })
          )
          (map-set facility-dogs
            { facility-id: (get facility-id checkin-data), dog-id: (get dog-id checkin-data) }
            { checked-in: false }
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-dog-age (dog-id uint) (new-age uint))
  (let
    (
      (dog (map-get? dogs { dog-id: dog-id }))
    )
    (match dog
      dog-data
        (if (is-eq (get owner dog-data) tx-sender)
          (begin
            (map-set dogs
              { dog-id: dog-id }
              (merge dog-data { age: new-age })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-dog (dog-id uint))
  (map-get? dogs { dog-id: dog-id })
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-checkin-status (checkin-id uint))
  (map-get? checkins { checkin-id: checkin-id })
)

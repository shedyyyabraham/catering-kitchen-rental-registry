;; title: catering_kitchen_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Catering Kitchen Rental Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-RENTAL u400)
(define-constant ERR-NOT-AVAILABLE u422)

(define-data-var next-kitchen-id uint u0)
(define-data-var next-rental-id uint u0)

(define-map kitchens
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    capacity: uint,
    hourly-rate: uint,
    available: bool,
    created-at: uint
  }
)

(define-map rentals
  { id: uint }
  {
    kitchen-id: uint,
    renter: principal,
    start-block: uint,
    duration-hours: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map kitchen-availability
  { kitchen-id: uint }
  { available-until-block: uint }
)

(define-map rental-history
  { renter: principal }
  { total-rentals: uint, last-rental-id: uint }
)

(define-public (register-kitchen (name (string-ascii 100)) (location (string-ascii 200)) (capacity uint) (hourly-rate uint))
  (let ((kitchen-id (var-get next-kitchen-id)))
    (map-set kitchens
      { id: kitchen-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        capacity: capacity,
        hourly-rate: hourly-rate,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set next-kitchen-id (+ kitchen-id u1))
    (ok kitchen-id)
  )
)

(define-public (book-kitchen (kitchen-id uint) (duration-hours uint))
  (let (
    (kitchen (map-get? kitchens { id: kitchen-id }))
    (rental-id (var-get next-rental-id))
  )
    (match kitchen
      kitchen-data
      (if (not (get available kitchen-data))
        (err ERR-NOT-AVAILABLE)
        (let ((cost (get hourly-rate kitchen-data)))
          (map-set rentals
            { id: rental-id }
            {
              kitchen-id: kitchen-id,
              renter: tx-sender,
              start-block: burn-block-height,
              duration-hours: duration-hours,
              total-cost: (* cost duration-hours),
              status: "active",
              created-at: burn-block-height
            }
          )
          (map-set kitchen-availability
            { kitchen-id: kitchen-id }
            { available-until-block: (+ burn-block-height (* duration-hours u10)) }
          )
          (var-set next-rental-id (+ rental-id u1))
          (ok rental-id)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-rental (rental-id uint))
  (let ((rental (map-get? rentals { id: rental-id })))
    (match rental
      rental-data
      (if (not (is-eq (get renter rental-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((kitchen-id (get kitchen-id rental-data)))
          (map-set rentals
            { id: rental-id }
            (merge rental-data { status: "cancelled" })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-kitchen-availability (kitchen-id uint) (available bool))
  (let ((kitchen (map-get? kitchens { id: kitchen-id })))
    (match kitchen
      kitchen-data
      (if (not (is-eq (get owner kitchen-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ()
          (map-set kitchens
            { id: kitchen-id }
            (merge kitchen-data { available: available })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-rental (rental-id uint))
  (let ((rental (map-get? rentals { id: rental-id })))
    (match rental
      rental-data
      (let ((renter (get renter rental-data)))
        (map-set rentals
          { id: rental-id }
          (merge rental-data { status: "completed" })
        )
        (match (map-get? rental-history { renter: renter })
          history
          (map-set rental-history
            { renter: renter }
            { total-rentals: (+ (get total-rentals history) u1), last-rental-id: rental-id }
          )
          (map-set rental-history
            { renter: renter }
            { total-rentals: u1, last-rental-id: rental-id }
          )
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-kitchen (kitchen-id uint))
  (map-get? kitchens { id: kitchen-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { id: rental-id })
)

(define-read-only (get-renter-history (renter principal))
  (map-get? rental-history { renter: renter })
)

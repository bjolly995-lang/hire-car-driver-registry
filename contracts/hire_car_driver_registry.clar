;; title: hire_car_driver_registry
;; version: 1.0.0
;; summary: Smart contract for Hire Car Driver Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-DATA u400)
(define-constant ERR-SUSPENDED u403)

(define-data-var total-drivers uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map drivers
  { driver-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 20),
    phone: (string-ascii 15),
    rating: uint,
    total-trips: uint,
    is-active: bool,
    created-at: uint,
    suspended: bool
  }
)

(define-map driver-addresses
  { address: principal }
  { driver-id: uint }
)

(define-map ratings
  { driver-id: uint }
  { total-rating: uint, review-count: uint }
)

(define-read-only (get-driver (driver-id uint))
  (map-get? drivers { driver-id: driver-id })
)

(define-read-only (get-driver-by-address (address principal))
  (let ((result (map-get? driver-addresses { address: address })))
    (match result
      driver-info (map-get? drivers { driver-id: (get driver-id driver-info) })
      none
    )
  )
)

(define-read-only (get-driver-rating (driver-id uint))
  (map-get? ratings { driver-id: driver-id })
)

(define-public (register-driver (name (string-ascii 100)) (license-number (string-ascii 20)) (phone (string-ascii 15)))
  (let ((existing (map-get? driver-addresses { address: tx-sender })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (let ((new-id (+ (var-get total-drivers) u1)))
        (map-set drivers
          { driver-id: new-id }
          {
            address: tx-sender,
            name: name,
            license-number: license-number,
            phone: phone,
            rating: u0,
            total-trips: u0,
            is-active: true,
            created-at: burn-block-height,
            suspended: false
          }
        )
        (map-set driver-addresses { address: tx-sender } { driver-id: new-id })
        (map-set ratings { driver-id: new-id } { total-rating: u0, review-count: u0 })
        (var-set total-drivers new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (add-trip (driver-id uint))
  (let ((driver (map-get? drivers { driver-id: driver-id })))
    (match driver
      driver-record
      (if (get suspended driver-record)
        (err ERR-SUSPENDED)
        (let ((updated-trips (+ (get total-trips driver-record) u1)))
          (map-set drivers
            { driver-id: driver-id }
            (merge driver-record { total-trips: updated-trips })
          )
          (ok updated-trips)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-rating (driver-id uint) (rating-score uint))
  (if (or (< rating-score u1) (> rating-score u5))
    (err ERR-INVALID-DATA)
    (let ((current-rating (map-get? ratings { driver-id: driver-id })))
      (match current-rating
        rating-data
        (let (
          (new-total (+ (get total-rating rating-data) rating-score))
          (new-count (+ (get review-count rating-data) u1))
          (avg-rating (/ new-total new-count))
        )
          (map-set ratings { driver-id: driver-id } { total-rating: new-total, review-count: new-count })
          (let ((driver (map-get? drivers { driver-id: driver-id })))
            (match driver
              driver-record
              (begin (map-set drivers { driver-id: driver-id } (merge driver-record { rating: avg-rating })) (ok avg-rating))
              (err ERR-NOT-FOUND)
            )
          )
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (suspend-driver (driver-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((driver (map-get? drivers { driver-id: driver-id })))
      (match driver
        driver-record
        (begin
          (map-set drivers { driver-id: driver-id } (merge driver-record { suspended: true, is-active: false }))
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (unsuspend-driver (driver-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((driver (map-get? drivers { driver-id: driver-id })))
      (match driver
        driver-record
        (begin
          (map-set drivers { driver-id: driver-id } (merge driver-record { suspended: false, is-active: true }))
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

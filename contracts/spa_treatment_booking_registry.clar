;; title: spa_treatment_booking_registry
;; version: 1.0.0
;; summary: Smart contract for Spa Treatment Booking Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-TIME u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-TREATMENT-NOT-FOUND u405)

;; Data structures
(define-map treatments
  { treatment-id: uint }
  {
    name: (string-ascii 100),
    duration-minutes: uint,
    price-stx: uint,
    available: bool
  }
)

(define-map bookings
  { booking-id: uint }
  {
    customer: principal,
    treatment-id: uint,
    booking-time: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map customer-bookings
  { customer: principal, booking-id: uint }
  { exists: bool }
)

;; State variables
(define-data-var next-treatment-id uint u0)
(define-data-var next-booking-id uint u0)
(define-data-var contract-owner principal tx-sender)

;; Add a new treatment
(define-public (add-treatment (name (string-ascii 100)) (duration uint) (price uint))
  (let ((treatment-id (var-get next-treatment-id)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (> duration u0) (err ERR-INVALID-TIME))
    (map-set treatments
      { treatment-id: treatment-id }
      {
        name: name,
        duration-minutes: duration,
        price-stx: price,
        available: true
      }
    )
    (var-set next-treatment-id (+ treatment-id u1))
    (ok treatment-id)
  )
)

;; Book a treatment
(define-public (book-treatment (treatment-id uint) (booking-time uint))
  (let ((booking-id (var-get next-booking-id)))
    (asserts! (is-some (map-get? treatments { treatment-id: treatment-id })) (err ERR-TREATMENT-NOT-FOUND))
    (asserts! (> booking-time burn-block-height) (err ERR-INVALID-TIME))
    (map-set bookings
      { booking-id: booking-id }
      {
        customer: tx-sender,
        treatment-id: treatment-id,
        booking-time: booking-time,
        status: "confirmed",
        created-at: burn-block-height
      }
    )
    (map-set customer-bookings
      { customer: tx-sender, booking-id: booking-id }
      { exists: true }
    )
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)
  )
)

;; Cancel a booking
(define-public (cancel-booking (booking-id uint))
  (let ((booking (map-get? bookings { booking-id: booking-id })))
    (match booking
      booking-data (begin
        (asserts! (is-eq tx-sender (get customer booking-data)) (err ERR-UNAUTHORIZED))
        (asserts! (not (is-eq (get status booking-data) "cancelled")) (err ERR-INVALID-TIME))
        (map-set bookings
          { booking-id: booking-id }
          (merge booking-data { status: "cancelled" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Update treatment availability
(define-public (update-treatment-availability (treatment-id uint) (available bool))
  (let ((treatment (map-get? treatments { treatment-id: treatment-id })))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (match treatment
      treatment-data (begin
        (map-set treatments
          { treatment-id: treatment-id }
          (merge treatment-data { available: available })
        )
        (ok true)
      )
      (err ERR-TREATMENT-NOT-FOUND)
    )
  )
)

;; Query: Get treatment details
(define-read-only (get-treatment (treatment-id uint))
  (map-get? treatments { treatment-id: treatment-id })
)

;; Query: Get booking details
(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

;; Query: Get customer booking count
(define-read-only (get-customer-booking-count (customer principal))
  (ok (var-get next-booking-id))
)

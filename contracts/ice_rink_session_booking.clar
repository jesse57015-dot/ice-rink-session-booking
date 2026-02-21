;; title: ice_rink_session_booking
;; version: 1.0.0
;; summary: Smart contract for Ice Rink Session Booking

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INVALID-TIME u400)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var next-session-id uint u0)
(define-data-var rink-owner principal tx-sender)
(define-data-var session-price uint u5000000)

(define-map sessions
  { session-id: uint }
  { time-slot: uint, capacity: uint, booked-count: uint, session-status: (string-ascii 10) }
)

(define-map bookings
  { booking-id: uint, user: principal }
  { session-id: uint, booked-at: uint, status: (string-ascii 10) }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-read-only (get-session-details (session-id uint))
  (ok (map-get? sessions { session-id: session-id }))
)

(define-read-only (get-user-bookings (user principal))
  (map-get? bookings { booking-id: u0, user: user })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-public (create-session (time-slot uint) (capacity uint))
  (let ((session-id (var-get next-session-id)))
    (asserts! (is-eq tx-sender (var-get rink-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (> capacity u0) (err ERR-INVALID-TIME))
    (map-set sessions
      { session-id: session-id }
      { time-slot: time-slot, capacity: capacity, booked-count: u0, session-status: "open" }
    )
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

(define-public (book-session (session-id uint))
  (let ((session (map-get? sessions { session-id: session-id }))
        (user-balance (get-user-balance tx-sender)))
    (asserts! (is-some session) (err ERR-NOT-FOUND))
    (asserts! (>= user-balance (var-get session-price)) (err ERR-INSUFFICIENT-BALANCE))
    (let ((session-data (unwrap! session (err ERR-NOT-FOUND))))
      (asserts! (< (get booked-count session-data) (get capacity session-data)) (err ERR-ALREADY-BOOKED))
      (map-set sessions
        { session-id: session-id }
        { time-slot: (get time-slot session-data), capacity: (get capacity session-data), booked-count: (+ (get booked-count session-data) u1), session-status: (get session-status session-data) }
      )
      (map-set user-balances
        { user: tx-sender }
        { balance: (- user-balance (var-get session-price)) }
      )
      (ok session-id)
    )
  )
)

(define-public (cancel-booking (session-id uint))
  (let ((session (map-get? sessions { session-id: session-id })))
    (asserts! (is-some session) (err ERR-NOT-FOUND))
    (let ((session-data (unwrap! session (err ERR-NOT-FOUND)))
          (user-balance (get-user-balance tx-sender)))
      (map-set sessions
        { session-id: session-id }
        { time-slot: (get time-slot session-data), capacity: (get capacity session-data), booked-count: (- (get booked-count session-data) u1), session-status: (get session-status session-data) }
      )
      (map-set user-balances
        { user: tx-sender }
        { balance: (+ user-balance (var-get session-price)) }
      )
      (ok true)
    )
  )
)

(define-public (deposit-funds (amount uint))
  (let ((current-balance (get-user-balance tx-sender)))
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

(define-public (close-session (session-id uint))
  (let ((session (map-get? sessions { session-id: session-id })))
    (asserts! (is-eq tx-sender (var-get rink-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some session) (err ERR-NOT-FOUND))
    (let ((session-data (unwrap! session (err ERR-NOT-FOUND))))
      (map-set sessions
        { session-id: session-id }
        { time-slot: (get time-slot session-data), capacity: (get capacity session-data), booked-count: (get booked-count session-data), session-status: "closed" }
      )
      (ok true)
    )
  )
)

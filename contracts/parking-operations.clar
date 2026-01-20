(define-constant err-invalid-amount (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-facility-not-found (err u102))
(define-constant err-invalid-status (err u103))

(define-data-var facility-counter uint u0)

(define-map parking-facilities
  { facility-id: uint }
  {
    operator: principal,
    facility-name: (string-ascii 60),
    total-spaces: uint,
    occupied-spaces: uint,
    revenue-collected: uint,
    occupancy-rate: uint
  }
)

(define-map valet-services
  { facility-id: uint, valet-id: uint }
  {
    valet-name: (string-ascii 40),
    status: (string-ascii 15),
    vehicles-handled: uint,
    satisfaction-score: uint
  }
)

(define-map patient-experience-metrics
  { facility-id: uint, metric-period: uint }
  {
    wait-time-minutes: uint,
    satisfaction-rating: uint,
    complaints-logged: uint,
    resolution-rate: uint
  }
)

(define-map revenue-tracking
  { facility-id: uint, transaction-id: uint }
  {
    amount-collected: uint,
    transaction-date: uint,
    payment-method: (string-ascii 20),
    validation-status: (string-ascii 15)
  }
)

(define-public (register-facility
  (facility-name (string-ascii 60))
  (total-spaces uint))
  (let ((facility-id (var-get facility-counter)))
    (asserts! (> total-spaces u0) err-invalid-amount)
    (map-set parking-facilities
      { facility-id: facility-id }
      {
        operator: tx-sender,
        facility-name: facility-name,
        total-spaces: total-spaces,
        occupied-spaces: u0,
        revenue-collected: u0,
        occupancy-rate: u0
      }
    )
    (var-set facility-counter (+ facility-id u1))
    (ok facility-id)
  )
)

(define-public (assign-valet
  (facility-id uint)
  (valet-id uint)
  (valet-name (string-ascii 40)))
  (let ((facility (map-get? parking-facilities { facility-id: facility-id })))
    (asserts! (is-some facility) err-facility-not-found)
    (asserts! (is-eq tx-sender (get operator (unwrap-panic facility))) err-unauthorized)
    (map-set valet-services
      { facility-id: facility-id, valet-id: valet-id }
      {
        valet-name: valet-name,
        status: "active",
        vehicles-handled: u0,
        satisfaction-score: u0
      }
    )
    (ok true)
  )
)

(define-public (log-valet-performance
  (facility-id uint)
  (valet-id uint)
  (vehicles-count uint)
  (satisfaction uint))
  (let ((facility (map-get? parking-facilities { facility-id: facility-id }))
        (valet (map-get? valet-services { facility-id: facility-id, valet-id: valet-id })))
    (asserts! (is-some facility) err-facility-not-found)
    (asserts! (is-some valet) err-unauthorized)
    (asserts! (is-eq tx-sender (get operator (unwrap-panic facility))) err-unauthorized)
    (asserts! (and (>= satisfaction u0) (<= satisfaction u100)) err-invalid-amount)
    (map-set valet-services
      { facility-id: facility-id, valet-id: valet-id }
      (merge (unwrap-panic valet) { vehicles-handled: vehicles-count, satisfaction-score: satisfaction })
    )
    (ok true)
  )
)

(define-public (record-revenue
  (facility-id uint)
  (transaction-id uint)
  (amount uint)
  (method (string-ascii 20)))
  (let ((facility (map-get? parking-facilities { facility-id: facility-id })))
    (asserts! (is-some facility) err-facility-not-found)
    (asserts! (is-eq tx-sender (get operator (unwrap-panic facility))) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (map-set revenue-tracking
      { facility-id: facility-id, transaction-id: transaction-id }
      {
        amount-collected: amount,
        transaction-date: burn-block-height,
        payment-method: method,
        validation-status: "verified"
      }
    )
    (map-set parking-facilities
      { facility-id: facility-id }
      (merge (unwrap-panic facility) { revenue-collected: (+ (get revenue-collected (unwrap-panic facility)) amount) })
    )
    (ok true)
  )
)

(define-public (update-occupancy
  (facility-id uint)
  (occupied-count uint))
  (let ((facility (map-get? parking-facilities { facility-id: facility-id })))
    (asserts! (is-some facility) err-facility-not-found)
    (asserts! (is-eq tx-sender (get operator (unwrap-panic facility))) err-unauthorized)
    (asserts! (<= occupied-count (get total-spaces (unwrap-panic facility))) err-invalid-amount)
    (let ((rate (/ (* occupied-count u100) (get total-spaces (unwrap-panic facility)))))
      (map-set parking-facilities
        { facility-id: facility-id }
        (merge (unwrap-panic facility) { occupied-spaces: occupied-count, occupancy-rate: rate })
      )
    )
    (ok true)
  )
)

(define-public (log-patient-experience
  (facility-id uint)
  (period uint)
  (wait-time uint)
  (satisfaction uint)
  (complaints uint)
  (resolution uint))
  (let ((facility (map-get? parking-facilities { facility-id: facility-id })))
    (asserts! (is-some facility) err-facility-not-found)
    (asserts! (is-eq tx-sender (get operator (unwrap-panic facility))) err-unauthorized)
    (map-set patient-experience-metrics
      { facility-id: facility-id, metric-period: period }
      {
        wait-time-minutes: wait-time,
        satisfaction-rating: satisfaction,
        complaints-logged: complaints,
        resolution-rate: resolution
      }
    )
    (ok true)
  )
)

(define-read-only (get-facility (facility-id uint))
  (map-get? parking-facilities { facility-id: facility-id })
)

(define-read-only (get-valet (facility-id uint) (valet-id uint))
  (map-get? valet-services { facility-id: facility-id, valet-id: valet-id })
)

(define-read-only (get-revenue (facility-id uint) (transaction-id uint))
  (map-get? revenue-tracking { facility-id: facility-id, transaction-id: transaction-id })
)

(define-read-only (get-experience-metrics (facility-id uint) (period uint))
  (map-get? patient-experience-metrics { facility-id: facility-id, metric-period: period })
)

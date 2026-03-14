;; title: courier_bike_registry
;; version: 1.0.0
;; summary: Smart contract for Courier Bike Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)

(define-data-var next-bike-id uint u0)
(define-data-var total-bikes uint u0)

(define-map bikes
  { bike-id: uint }
  {
    owner: principal,
    make: (string-ascii 50),
    model: (string-ascii 50),
    license-plate: (string-ascii 20),
    status: (string-ascii 20),
    registered-at: uint,
    mileage: uint
  }
)

(define-map courier-bikes
  { courier: principal }
  { bike-ids: (list 10 uint) }
)

(define-map license-plate-index
  { plate: (string-ascii 20) }
  { bike-id: uint }
)

(define-read-only (get-bike-details (bike-id uint))
  (map-get? bikes { bike-id: bike-id })
)

(define-read-only (get-courier-bikes (courier principal))
  (map-get? courier-bikes { courier: courier })
)

(define-read-only (get-bike-by-plate (plate (string-ascii 20)))
  (let ((bike-lookup (map-get? license-plate-index { plate: plate })))
    (if (is-some bike-lookup)
      (map-get? bikes { bike-id: (get bike-id (unwrap-panic bike-lookup)) })
      none
    )
  )
)

(define-public (register-bike (make (string-ascii 50)) (model (string-ascii 50)) (plate (string-ascii 20)))
  (let ((bike-id (var-get next-bike-id)))
    (asserts! (is-none (map-get? license-plate-index { plate: plate })) (err ERR-ALREADY-EXISTS))
    (map-set bikes
      { bike-id: bike-id }
      {
        owner: tx-sender,
        make: make,
        model: model,
        license-plate: plate,
        status: "active",
        registered-at: burn-block-height,
        mileage: u0
      }
    )
    (map-set license-plate-index { plate: plate } { bike-id: bike-id })
    (var-set next-bike-id (+ bike-id u1))
    (var-set total-bikes (+ (var-get total-bikes) u1))
    (ok bike-id)
  )
)

(define-public (update-bike-status (bike-id uint) (new-status (string-ascii 20)))
  (let ((bike (map-get? bikes { bike-id: bike-id })))
    (asserts! (is-some bike) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic bike)) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set bikes
      { bike-id: bike-id }
      (merge (unwrap-panic bike) { status: new-status })
    )
    (ok true)
  )
)

(define-public (record-mileage (bike-id uint) (new-mileage uint))
  (let ((bike (map-get? bikes { bike-id: bike-id })))
    (asserts! (is-some bike) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic bike)) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set bikes
      { bike-id: bike-id }
      (merge (unwrap-panic bike) { mileage: new-mileage })
    )
    (ok true)
  )
)

(define-public (assign-bike-to-courier (bike-id uint) (courier principal))
  (let ((bike (map-get? bikes { bike-id: bike-id })))
    (asserts! (is-some bike) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic bike)) tx-sender) (err ERR-UNAUTHORIZED))
    (let ((current-bikes-opt (map-get? courier-bikes { courier: courier })))
      (let ((current-bikes (if (is-some current-bikes-opt)
                               (get bike-ids (unwrap-panic current-bikes-opt))
                               (list))))
        (map-set courier-bikes
          { courier: courier }
          { bike-ids: (unwrap-panic (as-max-len? (append current-bikes bike-id) u10)) }
        )
      )
    )
    (ok true)
  )
)

(define-read-only (get-total-bikes)
  (ok (var-get total-bikes))
)

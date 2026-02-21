;; title: rental_car_fleet_registry
;; version: 1.0.0
;; summary: Smart contract for Rental Car Fleet Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)

;; Data structures
(define-map vehicles
  { vehicle-id: uint }
  {
    make: (string-ascii 50),
    model: (string-ascii 50),
    year: uint,
    license-plate: (string-ascii 20),
    status: (string-ascii 20),
    owner: principal,
    rental-rate: uint,
    created-at: uint
  }
)

(define-map vehicle-rentals
  { vehicle-id: uint, rental-id: uint }
  {
    renter: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    status: (string-ascii 20)
  }
)

(define-map fleet-stats
  { owner: principal }
  {
    total-vehicles: uint,
    available-vehicles: uint,
    total-rentals: uint
  }
)

;; State variables
(define-data-var next-vehicle-id uint u1)
(define-data-var next-rental-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Register a new vehicle in the fleet
(define-public (register-vehicle (make (string-ascii 50)) (model (string-ascii 50)) (year uint) (license-plate (string-ascii 20)) (rental-rate uint))
  (let ((vehicle-id (var-get next-vehicle-id)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (map-set vehicles
      { vehicle-id: vehicle-id }
      {
        make: make,
        model: model,
        year: year,
        license-plate: license-plate,
        status: "available",
        owner: tx-sender,
        rental-rate: rental-rate,
        created-at: burn-block-height
      }
    )
    (var-set next-vehicle-id (+ vehicle-id u1))
    (ok vehicle-id)
  )
)

;; Rent a vehicle
(define-public (rent-vehicle (vehicle-id uint) (duration uint))
  (let (
    (vehicle (map-get? vehicles { vehicle-id: vehicle-id }))
    (rental-id (var-get next-rental-id))
    (cost (* (default-to u0 (get rental-rate vehicle)) duration))
  )
    (asserts! (is-some vehicle) (err ERR-NOT-FOUND))
    (asserts! (is-eq (default-to "unavailable" (get status vehicle)) "available") (err ERR-INVALID-STATUS))
    (map-set vehicle-rentals
      { vehicle-id: vehicle-id, rental-id: rental-id }
      {
        renter: tx-sender,
        start-block: burn-block-height,
        end-block: (+ burn-block-height duration),
        total-cost: cost,
        status: "active"
      }
    )
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge (default-to { make: "", model: "", year: u0, license-plate: "", status: "", owner: tx-sender, rental-rate: u0, created-at: u0 } vehicle)
        { status: "rented" }
      )
    )
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

;; Return a vehicle
(define-public (return-vehicle (vehicle-id uint) (rental-id uint))
  (let ((rental (map-get? vehicle-rentals { vehicle-id: vehicle-id, rental-id: rental-id })))
    (asserts! (is-some rental) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (default-to tx-sender (get renter rental))) (err ERR-UNAUTHORIZED))
    (map-set vehicle-rentals
      { vehicle-id: vehicle-id, rental-id: rental-id }
      (merge (default-to { renter: tx-sender, start-block: u0, end-block: u0, total-cost: u0, status: "" } rental)
        { status: "completed" }
      )
    )
    (map-set vehicles
      { vehicle-id: vehicle-id }
      (merge (default-to { make: "", model: "", year: u0, license-plate: "", status: "", owner: tx-sender, rental-rate: u0, created-at: u0 } (map-get? vehicles { vehicle-id: vehicle-id }))
        { status: "available" }
      )
    )
    (ok true)
  )
)

;; Query vehicle details
(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

;; Query rental details
(define-read-only (get-rental (vehicle-id uint) (rental-id uint))
  (map-get? vehicle-rentals { vehicle-id: vehicle-id, rental-id: rental-id })
)

;; Get available vehicle count
(define-read-only (get-available-count)
  (ok (var-get next-vehicle-id))
)

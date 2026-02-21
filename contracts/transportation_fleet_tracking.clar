;; title: transportation_fleet_tracking
;; version: 1.0.0
;; summary: Smart contract for Transportation Fleet Tracking

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-VEHICLE (err u102))
(define-constant ERR-INVALID-LOCATION (err u103))
(define-constant ERR-VEHICLE-EXISTS (err u104))
(define-constant ERR-MAINTENANCE-OVERDUE (err u105))

(define-data-var total-vehicles uint u0)
(define-data-var total-drivers uint u0)

(define-map vehicles
  { vehicle-id: (string-ascii 20) }
  {
    owner: principal,
    driver: (optional principal),
    make: (string-ascii 30),
    model: (string-ascii 30),
    year: uint,
    license-plate: (string-ascii 10),
    status: (string-ascii 15),
    mileage: uint,
    last-maintenance-block: uint,
    created-at: uint
  }
)

(define-map vehicle-locations
  { vehicle-id: (string-ascii 20) }
  {
    latitude: int,
    longitude: int,
    altitude: int,
    timestamp: uint,
    fuel-level: uint
  }
)

(define-map drivers
  { driver-address: principal }
  {
    name: (string-ascii 50),
    license-number: (string-ascii 20),
    assigned-vehicle: (optional (string-ascii 20)),
    status: (string-ascii 15),
    total-trips: uint,
    rating: uint,
    registered-at: uint
  }
)

(define-map maintenance-records
  { vehicle-id: (string-ascii 20) }
  {
    last-service-block: uint,
    next-service-block: uint,
    service-type: (string-ascii 30),
    cost: uint,
    notes: (string-ascii 100)
  }
)

(define-map trip-logs
  { trip-id: uint }
  {
    vehicle-id: (string-ascii 20),
    driver: principal,
    start-location: { latitude: int, longitude: int },
    end-location: { latitude: int, longitude: int },
    distance: uint,
    duration: uint,
    start-block: uint,
    end-block: uint,
    status: (string-ascii 15)
  }
)

(define-data-var next-trip-id uint u0)

(define-public (register-vehicle (vehicle-id (string-ascii 20)) (make (string-ascii 30)) (model (string-ascii 30)) (year uint) (license-plate (string-ascii 10)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? vehicles { vehicle-id: vehicle-id })) ERR-VEHICLE-EXISTS)
    (map-set vehicles
      { vehicle-id: vehicle-id }
      {
        owner: tx-sender,
        driver: none,
        make: make,
        model: model,
        year: year,
        license-plate: license-plate,
        status: "active",
        mileage: u0,
        last-maintenance-block: burn-block-height,
        created-at: burn-block-height
      }
    )
    (var-set total-vehicles (+ (var-get total-vehicles) u1))
    (ok true)
  )
)

(define-public (assign-driver (vehicle-id (string-ascii 20)) (driver principal))
  (let ((vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
      (asserts! (is-some (map-get? drivers { driver-address: driver })) ERR-NOT-FOUND)
      (map-set vehicles
        { vehicle-id: vehicle-id }
        (merge vehicle { driver: (some driver) })
      )
      (ok true)
    )
  )
)

(define-public (register-driver (driver-address principal) (name (string-ascii 50)) (license-number (string-ascii 20)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set drivers
      { driver-address: driver-address }
      {
        name: name,
        license-number: license-number,
        assigned-vehicle: none,
        status: "active",
        total-trips: u0,
        rating: u100,
        registered-at: burn-block-height
      }
    )
    (var-set total-drivers (+ (var-get total-drivers) u1))
    (ok true)
  )
)

(define-public (update-vehicle-location (vehicle-id (string-ascii 20)) (latitude int) (longitude int) (altitude int) (fuel-level uint))
  (let ((vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND)))
    (begin
      (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq (some tx-sender) (get driver vehicle))) ERR-UNAUTHORIZED)
      (map-set vehicle-locations
        { vehicle-id: vehicle-id }
        {
          latitude: latitude,
          longitude: longitude,
          altitude: altitude,
          timestamp: burn-block-height,
          fuel-level: fuel-level
        }
      )
      (ok true)
    )
  )
)

(define-public (log-trip (vehicle-id (string-ascii 20)) (start-lat int) (start-lon int) (end-lat int) (end-lon int) (distance uint) (duration uint))
  (let ((vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND)) (trip-id (var-get next-trip-id)))
    (begin
      (asserts! (is-some (get driver vehicle)) ERR-NOT-FOUND)
      (map-set trip-logs
        { trip-id: trip-id }
        {
          vehicle-id: vehicle-id,
          driver: (unwrap! (get driver vehicle) ERR-NOT-FOUND),
          start-location: { latitude: start-lat, longitude: start-lon },
          end-location: { latitude: end-lat, longitude: end-lon },
          distance: distance,
          duration: duration,
          start-block: burn-block-height,
          end-block: (+ burn-block-height duration),
          status: "completed"
        }
      )
      (var-set next-trip-id (+ trip-id u1))
      (ok trip-id)
    )
  )
)

(define-public (schedule-maintenance (vehicle-id (string-ascii 20)) (service-type (string-ascii 30)) (cost uint) (notes (string-ascii 100)))
  (let ((vehicle (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
      (map-set maintenance-records
        { vehicle-id: vehicle-id }
        {
          last-service-block: burn-block-height,
          next-service-block: (+ burn-block-height u52560),
          service-type: service-type,
          cost: cost,
          notes: notes
        }
      )
      (ok true)
    )
  )
)

(define-read-only (get-vehicle (vehicle-id (string-ascii 20)))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-vehicle-location (vehicle-id (string-ascii 20)))
  (map-get? vehicle-locations { vehicle-id: vehicle-id })
)

(define-read-only (get-driver (driver-address principal))
  (map-get? drivers { driver-address: driver-address })
)

(define-read-only (get-maintenance-record (vehicle-id (string-ascii 20)))
  (map-get? maintenance-records { vehicle-id: vehicle-id })
)

(define-read-only (get-trip (trip-id uint))
  (map-get? trip-logs { trip-id: trip-id })
)

(define-read-only (get-total-vehicles)
  (var-get total-vehicles)
)

(define-read-only (get-total-drivers)
  (var-get total-drivers)
)

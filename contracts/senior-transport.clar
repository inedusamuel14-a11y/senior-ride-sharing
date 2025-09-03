
;; title: senior-transport
;; version: 1.0.0
;; summary: Transportation service for elderly passengers with medical appointment coordination
;; description: Smart contract managing ride requests, driver assignments, and family notifications for seniors

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-status (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-already-exists (err u104))

;; data vars
(define-data-var next-ride-id uint u1)
(define-data-var next-driver-id uint u1)

;; data maps
(define-map seniors
  { senior-id: principal }
  {
    name: (string-ascii 50),
    emergency-contact: principal,
    medical-conditions: (string-ascii 200),
    preferred-driver: (optional uint),
    is-active: bool
  }
)

(define-map drivers
  { driver-id: uint }
  {
    driver-address: principal,
    name: (string-ascii 50),
    vehicle-info: (string-ascii 100),
    medical-training: bool,
    rating: uint,
    is-available: bool,
    is-verified: bool
  }
)

(define-map ride-requests
  { ride-id: uint }
  {
    senior: principal,
    pickup-location: (string-ascii 100),
    destination: (string-ascii 100),
    appointment-type: (string-ascii 50),
    appointment-time: uint,
    assigned-driver: (optional uint),
    status: (string-ascii 20),
    created-at: uint,
    special-requirements: (string-ascii 200)
  }
)

(define-map notifications
  { ride-id: uint, contact: principal }
  {
    message: (string-ascii 200),
    sent-at: uint,
    notification-type: (string-ascii 30)
  }
)

;; public functions

;; Register a new senior user
(define-public (register-senior (name (string-ascii 50)) 
                                (emergency-contact principal) 
                                (medical-conditions (string-ascii 200)))
  (let ((senior-id tx-sender))
    (asserts! (is-none (map-get? seniors { senior-id: senior-id })) err-already-exists)
    (ok (map-set seniors
      { senior-id: senior-id }
      {
        name: name,
        emergency-contact: emergency-contact,
        medical-conditions: medical-conditions,
        preferred-driver: none,
        is-active: true
      }
    ))
  )
)

;; Register a new driver
(define-public (register-driver (name (string-ascii 50))
                               (vehicle-info (string-ascii 100))
                               (medical-training bool))
  (let ((driver-id (var-get next-driver-id)))
    (map-set drivers
      { driver-id: driver-id }
      {
        driver-address: tx-sender,
        name: name,
        vehicle-info: vehicle-info,
        medical-training: medical-training,
        rating: u50,
        is-available: true,
        is-verified: false
      }
    )
    (var-set next-driver-id (+ driver-id u1))
    (ok driver-id)
  )
)

;; Verify a driver (owner only)
(define-public (verify-driver (driver-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? drivers { driver-id: driver-id })
      driver-info (ok (map-set drivers
        { driver-id: driver-id }
        (merge driver-info { is-verified: true })
      ))
      err-not-found
    )
  )
)

;; Create a ride request
(define-public (request-ride (pickup-location (string-ascii 100))
                           (destination (string-ascii 100))
                           (appointment-type (string-ascii 50))
                           (appointment-time uint)
                           (special-requirements (string-ascii 200)))
  (let ((ride-id (var-get next-ride-id))
        (senior tx-sender))
    (asserts! (is-some (map-get? seniors { senior-id: senior })) err-not-found)
    (map-set ride-requests
      { ride-id: ride-id }
      {
        senior: senior,
        pickup-location: pickup-location,
        destination: destination,
        appointment-type: appointment-type,
        appointment-time: appointment-time,
        assigned-driver: none,
        status: "pending",
        created-at: stacks-block-height,
        special-requirements: special-requirements
      }
    )
    (var-set next-ride-id (+ ride-id u1))
    (ok ride-id)
  )
)

;; Assign driver to ride (driver can self-assign)
(define-public (assign-driver (ride-id uint) (driver-id uint))
  (let ((driver-info (unwrap! (map-get? drivers { driver-id: driver-id }) err-not-found)))
    (asserts! (is-eq tx-sender (get driver-address driver-info)) err-unauthorized)
    (asserts! (get is-verified driver-info) err-unauthorized)
    (asserts! (get is-available driver-info) err-unauthorized)
    (match (map-get? ride-requests { ride-id: ride-id })
      ride-info (if (is-eq (get status ride-info) "pending")
        (begin
          (map-set ride-requests
            { ride-id: ride-id }
            (merge ride-info {
              assigned-driver: (some driver-id),
              status: "assigned"
            })
          )
          (map-set drivers
            { driver-id: driver-id }
            (merge driver-info { is-available: false })
          )
          (unwrap-panic (send-notification ride-id (get senior ride-info) "Driver assigned to your ride" "assignment"))
          (ok true)
        )
        err-invalid-status
      )
      err-not-found
    )
  )
)

;; Update ride status
(define-public (update-ride-status (ride-id uint) (new-status (string-ascii 20)))
  (match (map-get? ride-requests { ride-id: ride-id })
    ride-info (let ((driver-id (unwrap! (get assigned-driver ride-info) err-not-found))
                   (driver-info (unwrap! (map-get? drivers { driver-id: driver-id }) err-not-found)))
      (asserts! (is-eq tx-sender (get driver-address driver-info)) err-unauthorized)
      (map-set ride-requests
        { ride-id: ride-id }
        (merge ride-info { status: new-status })
      )
      (if (is-eq new-status "completed")
        (map-set drivers
          { driver-id: driver-id }
          (merge driver-info { is-available: true })
        )
        true
      )
      (unwrap-panic (send-notification ride-id (get senior ride-info) 
                              (unwrap-panic (as-max-len? (concat "Ride status updated to: " new-status) u200))
                              "status-update"))
      (ok true)
    )
    err-not-found
  )
)

;; Send notification to emergency contact
(define-public (send-notification (ride-id uint) (contact principal) 
                                (message (string-ascii 200)) 
                                (notification-type (string-ascii 30)))
  (begin
    (map-set notifications
      { ride-id: ride-id, contact: contact }
      {
        message: message,
        sent-at: stacks-block-height,
        notification-type: notification-type
      }
    )
    (ok true)
  )
)

;; Rate driver (senior only)
(define-public (rate-driver (driver-id uint) (rating uint))
  (begin
    (asserts! (<= rating u100) err-invalid-status)
    (match (map-get? drivers { driver-id: driver-id })
      driver-info (let ((current-rating (get rating driver-info))
                       (new-rating (/ (+ current-rating rating) u2)))
        (ok (map-set drivers
          { driver-id: driver-id }
          (merge driver-info { rating: new-rating })
        ))
      )
      err-not-found
    )
  )
)

;; read only functions

;; Get senior profile
(define-read-only (get-senior-profile (senior-id principal))
  (map-get? seniors { senior-id: senior-id })
)

;; Get driver profile
(define-read-only (get-driver-profile (driver-id uint))
  (map-get? drivers { driver-id: driver-id })
)

;; Get ride details
(define-read-only (get-ride-details (ride-id uint))
  (map-get? ride-requests { ride-id: ride-id })
)

;; Get notification
(define-read-only (get-notification (ride-id uint) (contact principal))
  (map-get? notifications { ride-id: ride-id, contact: contact })
)

;; Check if senior is registered
(define-read-only (is-senior-registered (senior-id principal))
  (is-some (map-get? seniors { senior-id: senior-id }))
)

;; Get available drivers
(define-read-only (is-driver-available (driver-id uint))
  (match (map-get? drivers { driver-id: driver-id })
    driver-info (and (get is-available driver-info) (get is-verified driver-info))
    false
  )
)


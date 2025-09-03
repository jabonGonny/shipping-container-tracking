;; Container Tracker
;; A global logistics platform for tracking shipping containers with location monitoring,
;; customs documentation, and delivery coordination for international trade.

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_CONTAINER_NOT_FOUND (err u101))
(define-constant ERR_CONTAINER_EXISTS (err u102))
(define-constant ERR_INVALID_STATUS (err u103))
(define-constant ERR_INVALID_COORDINATES (err u104))

;; status constants
(define-constant STATUS_LOADED u1)
(define-constant STATUS_IN_TRANSIT u2)
(define-constant STATUS_AT_PORT u3)
(define-constant STATUS_CUSTOMS u4)
(define-constant STATUS_DELIVERED u5)

;; data maps
(define-map containers
  { container-id: (string-ascii 20) }
  {
    owner: principal,
    status: uint,
    origin-port: (string-ascii 50),
    destination-port: (string-ascii 50),
    current-location: (string-ascii 100),
    latitude: int,
    longitude: int,
    customs-cleared: bool,
    estimated-delivery: uint,
    created-at: uint
  }
)

(define-map container-history
  { container-id: (string-ascii 20), timestamp: uint }
  {
    status: uint,
    location: (string-ascii 100),
    latitude: int,
    longitude: int,
    updated-by: principal
  }
)

(define-map authorized-updaters
  { updater: principal }
  { authorized: bool }
)

;; private functions
(define-private (is-authorized (user principal))
  (or 
    (is-eq user CONTRACT_OWNER)
    (default-to false (get authorized (map-get? authorized-updaters { updater: user })))
  )
)

(define-private (is-valid-status (status uint))
  (and (>= status STATUS_LOADED) (<= status STATUS_DELIVERED))
)

(define-private (is-valid-coordinates (lat int) (lon int))
  (and 
    (and (>= lat -900000000) (<= lat 900000000))  ;; -90.0 to 90.0 degrees * 10^7
    (and (>= lon -1800000000) (<= lon 1800000000)) ;; -180.0 to 180.0 degrees * 10^7
  )
)

;; public functions
(define-public (create-container (container-id (string-ascii 20))
                                (origin-port (string-ascii 50))
                                (destination-port (string-ascii 50))
                                (estimated-delivery uint))
  (let ((container-data (map-get? containers { container-id: container-id })))
    (asserts! (is-none container-data) ERR_CONTAINER_EXISTS)
    (asserts! (> estimated-delivery stacks-block-height) ERR_INVALID_STATUS)
    
    (map-set containers
      { container-id: container-id }
      {
        owner: tx-sender,
        status: STATUS_LOADED,
        origin-port: origin-port,
        destination-port: destination-port,
        current-location: origin-port,
        latitude: 0,
        longitude: 0,
        customs-cleared: false,
        estimated-delivery: estimated-delivery,
        created-at: stacks-block-height
      }
    )
    
    ;; record initial history entry
    (map-set container-history
      { container-id: container-id, timestamp: stacks-block-height }
      {
        status: STATUS_LOADED,
        location: origin-port,
        latitude: 0,
        longitude: 0,
        updated-by: tx-sender
      }
    )
    
    (ok container-id)
  )
)

(define-public (update-location (container-id (string-ascii 20))
                               (location (string-ascii 100))
                               (latitude int)
                               (longitude int))
  (let ((container-data (map-get? containers { container-id: container-id })))
    (asserts! (is-some container-data) ERR_CONTAINER_NOT_FOUND)
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-coordinates latitude longitude) ERR_INVALID_COORDINATES)
    
    (let ((container (unwrap! container-data ERR_CONTAINER_NOT_FOUND)))
      (map-set containers
        { container-id: container-id }
        (merge container {
          current-location: location,
          latitude: latitude,
          longitude: longitude
        })
      )
      
      ;; record history entry
      (map-set container-history
        { container-id: container-id, timestamp: stacks-block-height }
        {
          status: (get status container),
          location: location,
          latitude: latitude,
          longitude: longitude,
          updated-by: tx-sender
        }
      )
      
      (ok true)
    )
  )
)

(define-public (update-status (container-id (string-ascii 20)) (new-status uint))
  (let ((container-data (map-get? containers { container-id: container-id })))
    (asserts! (is-some container-data) ERR_CONTAINER_NOT_FOUND)
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-status new-status) ERR_INVALID_STATUS)
    
    (let ((container (unwrap! container-data ERR_CONTAINER_NOT_FOUND)))
      (map-set containers
        { container-id: container-id }
        (merge container { status: new-status })
      )
      
      ;; record history entry
      (map-set container-history
        { container-id: container-id, timestamp: stacks-block-height }
        {
          status: new-status,
          location: (get current-location container),
          latitude: (get latitude container),
          longitude: (get longitude container),
          updated-by: tx-sender
        }
      )
      
      (ok true)
    )
  )
)

(define-public (clear-customs (container-id (string-ascii 20)))
  (let ((container-data (map-get? containers { container-id: container-id })))
    (asserts! (is-some container-data) ERR_CONTAINER_NOT_FOUND)
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (let ((container (unwrap! container-data ERR_CONTAINER_NOT_FOUND)))
      (map-set containers
        { container-id: container-id }
        (merge container { customs-cleared: true })
      )
      
      (ok true)
    )
  )
)

(define-public (authorize-updater (updater principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set authorized-updaters
      { updater: updater }
      { authorized: true }
    )
    (ok true)
  )
)

(define-public (revoke-updater (updater principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set authorized-updaters
      { updater: updater }
      { authorized: false }
    )
    (ok true)
  )
)

;; read-only functions
(define-read-only (get-container (container-id (string-ascii 20)))
  (map-get? containers { container-id: container-id })
)

(define-read-only (get-container-history (container-id (string-ascii 20)) (timestamp uint))
  (map-get? container-history { container-id: container-id, timestamp: timestamp })
)

(define-read-only (is-customs-cleared (container-id (string-ascii 20)))
  (match (map-get? containers { container-id: container-id })
    container (get customs-cleared container)
    false
  )
)

(define-read-only (get-container-status (container-id (string-ascii 20)))
  (match (map-get? containers { container-id: container-id })
    container (get status container)
    u0
  )
)

(define-read-only (is-user-authorized (user principal))
  (is-authorized user)
)

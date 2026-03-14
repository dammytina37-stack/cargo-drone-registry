;; title: cargo_drone_registry
;; version: 1.0.0
;; summary: Smart contract for Cargo Drone Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-DUPLICATE u409)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-NOT-OWNER u403)

(define-constant DRONE-STATUS-ACTIVE "active")
(define-constant DRONE-STATUS-INACTIVE "inactive")
(define-constant DRONE-STATUS-MAINTENANCE "maintenance")

(define-data-var total-drones uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map drones
  { drone-id: uint }
  {
    owner: principal,
    serial-number: (string-ascii 50),
    status: (string-ascii 20),
    payload-capacity: uint,
    last-maintenance: uint,
    registered-at: uint
  }
)

(define-map drone-ownership
  { owner: principal }
  { drone-count: uint }
)

(define-map maintenance-logs
  { drone-id: uint, log-index: uint }
  {
    maintenance-date: uint,
    description: (string-ascii 100),
    technician: principal
  }
)

(define-read-only (get-drone (drone-id uint))
  (map-get? drones { drone-id: drone-id })
)

(define-read-only (get-owner-drones (owner principal))
  (map-get? drone-ownership { owner: owner })
)

(define-read-only (get-total-drones)
  (ok (var-get total-drones))
)

(define-public (register-drone (serial-number (string-ascii 50)) (payload-capacity uint))
  (let
    (
      (drone-id (+ (var-get total-drones) u1))
      (owner tx-sender)
    )
    (asserts! (> payload-capacity u0) (err ERR-INVALID-STATUS))
    (map-set drones
      { drone-id: drone-id }
      {
        owner: owner,
        serial-number: serial-number,
        status: DRONE-STATUS-INACTIVE,
        payload-capacity: payload-capacity,
        last-maintenance: burn-block-height,
        registered-at: burn-block-height
      }
    )
    (map-set drone-ownership
      { owner: owner }
      {
        drone-count: (+ (default-to u0 (get drone-count (map-get? drone-ownership { owner: owner }))) u1)
      }
    )
    (var-set total-drones drone-id)
    (ok drone-id)
  )
)

(define-public (update-drone-status (drone-id uint) (new-status (string-ascii 20)))
  (let
    (
      (drone (unwrap! (map-get? drones { drone-id: drone-id }) (err ERR-NOT-FOUND)))
    )
    (asserts! (is-eq (get owner drone) tx-sender) (err ERR-NOT-OWNER))
    (asserts!
      (or
        (is-eq new-status DRONE-STATUS-ACTIVE)
        (or
          (is-eq new-status DRONE-STATUS-INACTIVE)
          (is-eq new-status DRONE-STATUS-MAINTENANCE)
        )
      )
      (err ERR-INVALID-STATUS)
    )
    (map-set drones
      { drone-id: drone-id }
      (merge drone { status: new-status })
    )
    (ok true)
  )
)

(define-public (log-maintenance (drone-id uint) (description (string-ascii 100)))
  (let
    (
      (drone (unwrap! (map-get? drones { drone-id: drone-id }) (err ERR-NOT-FOUND)))
      (log-index u0)
    )
    (asserts! (is-eq (get owner drone) tx-sender) (err ERR-NOT-OWNER))
    (map-set maintenance-logs
      { drone-id: drone-id, log-index: log-index }
      {
        maintenance-date: burn-block-height,
        description: description,
        technician: tx-sender
      }
    )
    (map-set drones
      { drone-id: drone-id }
      (merge drone { last-maintenance: burn-block-height })
    )
    (ok true)
  )
)

(define-public (transfer-drone (drone-id uint) (new-owner principal))
  (let
    (
      (drone (unwrap! (map-get? drones { drone-id: drone-id }) (err ERR-NOT-FOUND)))
    )
    (asserts! (is-eq (get owner drone) tx-sender) (err ERR-NOT-OWNER))
    (map-set drones
      { drone-id: drone-id }
      (merge drone { owner: new-owner })
    )
    (map-set drone-ownership
      { owner: tx-sender }
      {
        drone-count: (- (default-to u1 (get drone-count (map-get? drone-ownership { owner: tx-sender }))) u1)
      }
    )
    (map-set drone-ownership
      { owner: new-owner }
      {
        drone-count: (+ (default-to u0 (get drone-count (map-get? drone-ownership { owner: new-owner }))) u1)
      }
    )
    (ok true)
  )
)

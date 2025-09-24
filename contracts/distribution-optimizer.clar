;; Warehouse Automation Integration Contract
;; Distribution center system with inventory robotics and order processing

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ROBOT-NOT-FOUND (err u101))
(define-constant ERR-ORDER-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u103))
(define-constant ERR-ROBOT-UNAVAILABLE (err u104))

;; Data structures
(define-map inventory-robots
  { robot-id: uint }
  {
    robot-type: (string-ascii 32),
    zone-assigned: (string-ascii 32),
    status: (string-ascii 16),
    current-task: uint,
    efficiency-score: uint,
    maintenance-due: uint,
    operator: principal
  }
)

(define-map order-queue
  { order-id: uint }
  {
    customer-id: (string-ascii 32),
    item-sku: (string-ascii 64),
    quantity-requested: uint,
    priority-level: uint,
    assigned-robot: uint,
    status: (string-ascii 16),
    created-time: uint,
    completed-time: uint
  }
)

(define-map quality-checks
  { check-id: uint }
  {
    order-id: uint,
    robot-id: uint,
    check-type: (string-ascii 32),
    result: (string-ascii 16),
    defect-count: uint,
    inspector: principal,
    check-time: uint
  }
)

(define-map performance-metrics
  { robot-id: uint, period: uint }
  {
    orders-processed: uint,
    success-rate: uint,
    average-time: uint,
    uptime-percentage: uint,
    optimization-score: uint
  }
)

(define-data-var next-robot-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var next-check-id uint u1)

;; Register new inventory robot
(define-public (register-robot (robot-type (string-ascii 32)) (zone (string-ascii 32)) (efficiency-score uint))
  (let ((robot-id (var-get next-robot-id)))
    (map-set inventory-robots
      { robot-id: robot-id }
      {
        robot-type: robot-type,
        zone-assigned: zone,
        status: "available",
        current-task: u0,
        efficiency-score: efficiency-score,
        maintenance-due: u0,
        operator: tx-sender
      }
    )
    (var-set next-robot-id (+ robot-id u1))
    (ok robot-id)
  )
)

;; Process new order
(define-public (process-order (customer-id (string-ascii 32)) (item-sku (string-ascii 64)) (quantity uint) (priority uint))
  (let ((order-id (var-get next-order-id)))
    (asserts! (> quantity u0) ERR-INSUFFICIENT-INVENTORY)
    (map-set order-queue
      { order-id: order-id }
      {
        customer-id: customer-id,
        item-sku: item-sku,
        quantity-requested: quantity,
        priority-level: priority,
        assigned-robot: u0,
        status: "queued",
        created-time: u0,
        completed-time: u0
      }
    )
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

;; Assign robot to order
(define-public (assign-robot-to-order (order-id uint) (robot-id uint))
  (let 
    (
      (order (unwrap! (map-get? order-queue { order-id: order-id }) ERR-ORDER-NOT-FOUND))
      (robot (unwrap! (map-get? inventory-robots { robot-id: robot-id }) ERR-ROBOT-NOT-FOUND))
    )
    (asserts! (is-eq (get operator robot) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status robot) "available") ERR-ROBOT-UNAVAILABLE)
    (map-set order-queue
      { order-id: order-id }
      (merge order { assigned-robot: robot-id, status: "processing" })
    )
    (map-set inventory-robots
      { robot-id: robot-id }
      (merge robot { current-task: order-id, status: "busy" })
    )
    (ok true)
  )
)

;; Complete order processing
(define-public (complete-order (order-id uint))
  (let 
    (
      (order (unwrap! (map-get? order-queue { order-id: order-id }) ERR-ORDER-NOT-FOUND))
      (robot-id (get assigned-robot order))
      (robot (unwrap! (map-get? inventory-robots { robot-id: robot-id }) ERR-ROBOT-NOT-FOUND))
    )
    (asserts! (is-eq (get operator robot) tx-sender) ERR-UNAUTHORIZED)
    (map-set order-queue
      { order-id: order-id }
      (merge order { status: "completed", completed-time: u0 })
    )
    (map-set inventory-robots
      { robot-id: robot-id }
      (merge robot { current-task: u0, status: "available" })
    )
    (ok true)
  )
)

;; Conduct quality check
(define-public (conduct-quality-check (order-id uint) (robot-id uint) (check-type (string-ascii 32)) (result (string-ascii 16)) (defect-count uint))
  (let 
    (
      (robot (unwrap! (map-get? inventory-robots { robot-id: robot-id }) ERR-ROBOT-NOT-FOUND))
      (check-id (var-get next-check-id))
    )
    (asserts! (is-eq (get operator robot) tx-sender) ERR-UNAUTHORIZED)
    (map-set quality-checks
      { check-id: check-id }
      {
        order-id: order-id,
        robot-id: robot-id,
        check-type: check-type,
        result: result,
        defect-count: defect-count,
        inspector: tx-sender,
        check-time: u0
      }
    )
    (var-set next-check-id (+ check-id u1))
    (ok check-id)
  )
)

;; Update robot status
(define-public (update-robot-status (robot-id uint) (new-status (string-ascii 16)))
  (let ((robot (unwrap! (map-get? inventory-robots { robot-id: robot-id }) ERR-ROBOT-NOT-FOUND)))
    (asserts! (is-eq (get operator robot) tx-sender) ERR-UNAUTHORIZED)
    (map-set inventory-robots
      { robot-id: robot-id }
      (merge robot { status: new-status })
    )
    (ok true)
  )
)

;; Record performance metrics
(define-public (record-performance (robot-id uint) (period uint) (orders-processed uint) (success-rate uint) (avg-time uint) (uptime uint))
  (let 
    (
      (robot (unwrap! (map-get? inventory-robots { robot-id: robot-id }) ERR-ROBOT-NOT-FOUND))
      (optimization-score (+ success-rate uptime))
    )
    (asserts! (is-eq (get operator robot) tx-sender) ERR-UNAUTHORIZED)
    (map-set performance-metrics
      { robot-id: robot-id, period: period }
      {
        orders-processed: orders-processed,
        success-rate: success-rate,
        average-time: avg-time,
        uptime-percentage: uptime,
        optimization-score: optimization-score
      }
    )
    (ok true)
  )
)

;; Get robot information
(define-read-only (get-robot-info (robot-id uint))
  (map-get? inventory-robots { robot-id: robot-id })
)

;; Get order details
(define-read-only (get-order-details (order-id uint))
  (map-get? order-queue { order-id: order-id })
)

;; Get quality check results
(define-read-only (get-quality-check (check-id uint))
  (map-get? quality-checks { check-id: check-id })
)

;; Get performance metrics
(define-read-only (get-performance-metrics (robot-id uint) (period uint))
  (map-get? performance-metrics { robot-id: robot-id, period: period })
)

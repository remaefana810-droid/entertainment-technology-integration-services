(define-map equipment-registry
  { equipment-id: (string-ascii 64) }
  {
    name: (string-ascii 128),
    category: (string-ascii 32),
    installation-date: uint,
    support-level: (string-ascii 16),
    installer: principal,
    status: (string-ascii 16)
  }
)

(define-map installation-orders
  { order-id: uint }
  {
    equipment-id: (string-ascii 64),
    location: (string-ascii 256),
    scheduled-date: uint,
    coordinator: principal,
    status: (string-ascii 16),
    cost: uint
  }
)

(define-map training-sessions
  { session-id: uint }
  {
    equipment-id: (string-ascii 64),
    trainer: principal,
    trainee: principal,
    completion-date: uint,
    certification: bool
  }
)

(define-data-var equipment-counter uint u0)
(define-data-var order-counter uint u0)
(define-data-var session-counter uint u0)

(define-public (register-equipment 
  (equipment-id (string-ascii 64))
  (name (string-ascii 128))
  (category (string-ascii 32))
  (support-level (string-ascii 16)))
  (let ((installer tx-sender))
    (if (map-insert equipment-registry
      { equipment-id: equipment-id }
      {
        name: name,
        category: category,
        installation-date: u0,
        support-level: support-level,
        installer: installer,
        status: "active"
      })
      (ok true)
      (err u1)
    )
  )
)

(define-public (create-installation-order
  (equipment-id (string-ascii 64))
  (location (string-ascii 256))
  (scheduled-date uint)
  (cost uint))
  (let ((order-id (var-get order-counter)))
    (match (map-get? equipment-registry { equipment-id: equipment-id })
      equipment-data
      (let ((inserted (map-insert installation-orders
        { order-id: order-id }
        {
          equipment-id: equipment-id,
          location: location,
          scheduled-date: scheduled-date,
          coordinator: tx-sender,
          status: "pending",
          cost: cost
        })))
        (if inserted
          (begin
            (var-set order-counter (+ order-id u1))
            (ok order-id)
          )
          (err u2)
        )
      )
      (err u3)
    )
  )
)

(define-public (complete-installation (order-id uint))
  (match (map-get? installation-orders { order-id: order-id })
    order-data
    (if (is-eq tx-sender (get coordinator order-data))
      (begin
        (map-set installation-orders
          { order-id: order-id }
          (merge order-data { status: "completed" })
        )
        (ok true)
      )
      (err u4)
    )
    (err u5)
  )
)

(define-public (schedule-training
  (equipment-id (string-ascii 64))
  (trainee principal))
  (match (map-get? equipment-registry { equipment-id: equipment-id })
    equipment-data
    (let ((session-id (var-get session-counter)))
      (if (map-insert training-sessions
        { session-id: session-id }
        {
          equipment-id: equipment-id,
          trainer: tx-sender,
          trainee: trainee,
          completion-date: u0,
          certification: false
        })
        (begin
          (var-set session-counter (+ session-id u1))
          (ok session-id)
        )
        (err u6)
      )
    )
    (err u7)
  )
)

(define-public (certify-trainee (session-id uint))
  (match (map-get? training-sessions { session-id: session-id })
    session-data
    (if (is-eq tx-sender (get trainer session-data))
      (begin
        (map-set training-sessions
          { session-id: session-id }
          (merge session-data { 
            completion-date: u0,
            certification: true 
          })
        )
        (ok true)
      )
      (err u8)
    )
    (err u9)
  )
)

(define-read-only (get-equipment (equipment-id (string-ascii 64)))
  (map-get? equipment-registry { equipment-id: equipment-id })
)

(define-read-only (get-installation-order (order-id uint))
  (map-get? installation-orders { order-id: order-id })
)

(define-read-only (get-training-session (session-id uint))
  (map-get? training-sessions { session-id: session-id })
)


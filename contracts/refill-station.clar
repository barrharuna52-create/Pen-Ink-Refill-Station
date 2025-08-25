;; contracts/refill-station.clar

(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_INSUFFICIENT_STOCK (err u402))

(define-data-var station-owner principal tx-sender)

(define-map pen-types
  { type-id: uint }
  {
    name: (string-ascii 64),
    refill-capacity: uint,
    compatible-refills: (list 10 uint)
  }
)

(define-map refill-inventory
  { refill-id: uint }
  {
    name: (string-ascii 64),
    stock-quantity: uint,
    unit-price: uint,
    color: (string-ascii 32)
  }
)

(define-map pen-refill-tracking
  { pen-id: uint }
  {
    owner: principal,
    pen-type: uint,
    current-refill: uint,
    refill-level: uint,
    last-refilled: uint
  }
)

(define-data-var next-pen-id uint u1)
(define-data-var next-type-id uint u1)
(define-data-var next-refill-id uint u1)

(define-public (register-pen-type (name (string-ascii 64)) (capacity uint) (compatible-refills (list 10 uint)))
  (let ((type-id (var-get next-type-id)))
    (asserts! (is-eq tx-sender (var-get station-owner)) ERR_UNAUTHORIZED)
    (map-set pen-types { type-id: type-id }
      { name: name, refill-capacity: capacity, compatible-refills: compatible-refills })
    (var-set next-type-id (+ type-id u1))
    (ok type-id)
  )
)

(define-public (add-refill-stock (name (string-ascii 64)) (quantity uint) (price uint) (color (string-ascii 32)))
  (let ((refill-id (var-get next-refill-id)))
    (asserts! (is-eq tx-sender (var-get station-owner)) ERR_UNAUTHORIZED)
    (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
    (map-set refill-inventory { refill-id: refill-id }
      { name: name, stock-quantity: quantity, unit-price: price, color: color })
    (var-set next-refill-id (+ refill-id u1))
    (ok refill-id)
  )
)

(define-public (register-pen (pen-type uint) (initial-refill uint))
  (let ((pen-id (var-get next-pen-id)))
    (asserts! (is-some (map-get? pen-types { type-id: pen-type })) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? refill-inventory { refill-id: initial-refill })) ERR_NOT_FOUND)
    (map-set pen-refill-tracking { pen-id: pen-id }
      {
        owner: tx-sender,
        pen-type: pen-type,
        current-refill: initial-refill,
        refill-level: u100,
        last-refilled: stacks-block-height
      })
    (var-set next-pen-id (+ pen-id u1))
    (ok pen-id)
  )
)

(define-public (refill-pen (pen-id uint) (refill-id uint))
  (let (
    (pen-data (unwrap! (map-get? pen-refill-tracking { pen-id: pen-id }) ERR_NOT_FOUND))
    (refill-data (unwrap! (map-get? refill-inventory { refill-id: refill-id }) ERR_NOT_FOUND))
    (pen-type-data (unwrap! (map-get? pen-types { type-id: (get pen-type pen-data) }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner pen-data)) ERR_UNAUTHORIZED)
    (asserts! (> (get stock-quantity refill-data) u0) ERR_INSUFFICIENT_STOCK)
    (asserts! (is-some (index-of (get compatible-refills pen-type-data) refill-id)) ERR_NOT_FOUND)

    (map-set refill-inventory { refill-id: refill-id }
      (merge refill-data { stock-quantity: (- (get stock-quantity refill-data) u1) }))

    (map-set pen-refill-tracking { pen-id: pen-id }
      (merge pen-data {
        current-refill: refill-id,
        refill-level: u100,
        last-refilled: stacks-block-height
      }))
    (ok true)
  )
)

(define-public (bulk-order-refills (refill-orders (list 20 { refill-id: uint, quantity: uint })))
  (let ((total-cost (fold calculate-order-cost refill-orders u0)))
    (asserts! (is-eq tx-sender (var-get station-owner)) ERR_UNAUTHORIZED)
    (try! (stx-transfer? total-cost tx-sender (var-get station-owner)))
    (map-set bulk-orders
      { order-id: (var-get next-order-id) }
      {
        orderer: tx-sender,
        items: refill-orders,
        total-cost: total-cost,
        order-height: stacks-block-height
      })
    (var-set next-order-id (+ (var-get next-order-id) u1))
    (ok total-cost)
  )
)

(define-map bulk-orders
  { order-id: uint }
  {
    orderer: principal,
    items: (list 20 { refill-id: uint, quantity: uint }),
    total-cost: uint,
    order-height: uint
  }
)

(define-data-var next-order-id uint u1)

(define-private (calculate-order-cost (item { refill-id: uint, quantity: uint }) (running-total uint))
  (let ((refill-data (map-get? refill-inventory { refill-id: (get refill-id item) })))
    (match refill-data
      some-refill (+ running-total (* (get unit-price some-refill) (get quantity item)))
      running-total
    )
  )
)

(define-read-only (get-pen-status (pen-id uint))
  (map-get? pen-refill-tracking { pen-id: pen-id })
)

(define-read-only (get-refill-stock (refill-id uint))
  (map-get? refill-inventory { refill-id: refill-id })
)

(define-read-only (get-pen-type (type-id uint))
  (map-get? pen-types { type-id: type-id })
)

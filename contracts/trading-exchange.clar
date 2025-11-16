(define-map transaction-processing
  { transaction-id: uint }
  {
    buyer: principal,
    seller: principal,
    quantity-mwh: uint,
    price-per-mwh: uint,
    transaction-date: uint,
    settlement-status: (string-ascii 20)
  }
)

(define-map price-discovery
  { price-point-id: uint }
  {
    timestamp: uint,
    spot-price: uint,
    volume-traded: uint,
    market-index: (string-ascii 50),
    price-trend: (string-ascii 20)
  }
)

(define-map risk-management
  { risk-id: uint }
  {
    transaction-id: uint,
    hedge-type: (string-ascii 50),
    coverage-percent: uint,
    counterparty: principal,
    risk-exposure: uint
  }
)

(define-map settlement-records
  { settlement-id: uint }
  {
    transaction-id: uint,
    cleared-quantity: uint,
    cleared-value: uint,
    settlement-date: uint,
    settlement-method: (string-ascii 50)
  }
)

(define-data-var transaction-counter uint u0)
(define-data-var price-counter uint u0)
(define-data-var risk-counter uint u0)
(define-data-var settlement-counter uint u0)
(define-data-var sequence-id uint u0)

(define-constant min-transaction-qty u1)
(define-constant max-price u10000)
(define-constant min-hedge-coverage u10)

(define-public (create-transaction
  (buyer principal)
  (seller principal)
  (quantity-mwh uint)
  (price-per-mwh uint)
)
  (let ((transaction-id (var-get transaction-counter)))
    (asserts! (>= quantity-mwh min-transaction-qty) (err u101))
    (asserts! (<= price-per-mwh max-price) (err u102))
    (map-set transaction-processing
      { transaction-id: transaction-id }
      {
        buyer: buyer,
        seller: seller,
        quantity-mwh: quantity-mwh,
        price-per-mwh: price-per-mwh,
        transaction-date: (var-get sequence-id),
        settlement-status: "pending"
      }
    )
    (var-set transaction-counter (+ transaction-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok transaction-id)
  )
)

(define-public (record-price-point
  (spot-price uint)
  (volume-traded uint)
  (market-index (string-ascii 50))
)
  (let ((price-id (var-get price-counter)))
    (asserts! (<= spot-price max-price) (err u201))
    (map-set price-discovery
      { price-point-id: price-id }
      {
        timestamp: (var-get sequence-id),
        spot-price: spot-price,
        volume-traded: volume-traded,
        market-index: market-index,
        price-trend: "stable"
      }
    )
    (var-set price-counter (+ price-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok price-id)
  )
)

(define-public (setup-hedge
  (transaction-id uint)
  (hedge-type (string-ascii 50))
  (coverage-percent uint)
  (counterparty principal)
)
  (let ((risk-id (var-get risk-counter)))
    (asserts! (>= coverage-percent min-hedge-coverage) (err u301))
    (asserts! (<= coverage-percent u100) (err u302))
    (map-set risk-management
      { risk-id: risk-id }
      {
        transaction-id: transaction-id,
        hedge-type: hedge-type,
        coverage-percent: coverage-percent,
        counterparty: counterparty,
        risk-exposure: u0
      }
    )
    (var-set risk-counter (+ risk-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok risk-id)
  )
)

(define-public (finalize-settlement
  (transaction-id uint)
  (cleared-quantity uint)
  (cleared-value uint)
  (settlement-method (string-ascii 50))
)
  (let ((settlement-id (var-get settlement-counter)))
    (asserts! (> cleared-quantity u0) (err u401))
    (map-set settlement-records
      { settlement-id: settlement-id }
      {
        transaction-id: transaction-id,
        cleared-quantity: cleared-quantity,
        cleared-value: cleared-value,
        settlement-date: (var-get sequence-id),
        settlement-method: settlement-method
      }
    )
    (var-set settlement-counter (+ settlement-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok settlement-id)
  )
)

(define-read-only (get-transaction (transaction-id uint))
  (map-get? transaction-processing { transaction-id: transaction-id })
)

(define-read-only (get-price-point (price-id uint))
  (map-get? price-discovery { price-point-id: price-id })
)

(define-read-only (get-hedge (risk-id uint))
  (map-get? risk-management { risk-id: risk-id })
)

(define-read-only (get-settlement (settlement-id uint))
  (map-get? settlement-records { settlement-id: settlement-id })
)


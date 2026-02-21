;; title: merchant_cash_advance_registry
;; version: 1.0.0
;; summary: Smart contract for Merchant Cash Advance Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INACTIVE u503)

(define-data-var next-advance-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map advances
  { advance-id: uint }
  {
    merchant-address: principal,
    amount: uint,
    repayment-percentage: uint,
    status: (string-ascii 20),
    created-at: uint,
    maturity-date: uint,
    remaining-balance: uint
  }
)

(define-map merchant-advances
  { merchant: principal }
  { advance-ids: (list 50 uint) }
)

(define-map advance-payments
  { advance-id: uint, payment-index: uint }
  { amount: uint, paid-at: uint }
)

(define-read-only (get-advance (advance-id uint))
  (map-get? advances { advance-id: advance-id })
)

(define-read-only (get-merchant-advances (merchant principal))
  (map-get? merchant-advances { merchant: merchant })
)

(define-read-only (get-advance-status (advance-id uint))
  (let ((advance (map-get? advances { advance-id: advance-id })))
    (if (is-some advance)
      (ok (get status (unwrap! advance (err ERR-NOT-FOUND))))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (create-advance (merchant principal) (amount uint) (repayment-pct uint) (maturity-blocks uint))
  (let ((advance-id (var-get next-advance-id)))
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (and (>= repayment-pct u1) (<= repayment-pct u100)) (err ERR-INVALID-AMOUNT))
    (map-set advances
      { advance-id: advance-id }
      {
        merchant-address: merchant,
        amount: amount,
        repayment-percentage: repayment-pct,
        status: "active",
        created-at: burn-block-height,
        maturity-date: (+ burn-block-height maturity-blocks),
        remaining-balance: amount
      }
    )
    (var-set next-advance-id (+ advance-id u1))
    (ok advance-id)
  )
)

(define-public (record-payment (advance-id uint) (payment-amount uint))
  (let (
    (advance (unwrap! (map-get? advances { advance-id: advance-id }) (err ERR-NOT-FOUND)))
    (current-balance (get remaining-balance advance))
  )
    (asserts! (> payment-amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (<= payment-amount current-balance) (err ERR-INVALID-AMOUNT))
    (let ((new-balance (- current-balance payment-amount)))
      (map-set advances
        { advance-id: advance-id }
        (merge advance { remaining-balance: new-balance })
      )
      (map-set advance-payments
        { advance-id: advance-id, payment-index: u0 }
        { amount: payment-amount, paid-at: burn-block-height }
      )
      (ok new-balance)
    )
  )
)

(define-public (close-advance (advance-id uint))
  (let ((advance (unwrap! (map-get? advances { advance-id: advance-id }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (map-set advances
      { advance-id: advance-id }
      (merge advance { status: "closed" })
    )
    (ok true)
  )
)

(define-public (update-advance-status (advance-id uint) (new-status (string-ascii 20)))
  (let ((advance (unwrap! (map-get? advances { advance-id: advance-id }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (map-set advances
      { advance-id: advance-id }
      (merge advance { status: new-status })
    )
    (ok true)
  )
)

;; title: family_office_investment_registry
;; version: 1.0.0
;; summary: Smart contract for Family Office Investment Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-investments uint u0)
(define-data-var registry-active bool true)

(define-map investments
  { investment-id: uint }
  {
    owner: principal,
    asset-name: (string-ascii 100),
    amount: uint,
    asset-type: (string-ascii 50),
    created-at: uint,
    valuation: uint,
    status: (string-ascii 20)
  }
)

(define-map family-offices
  { office-principal: principal }
  {
    office-name: (string-ascii 100),
    registered-at: uint,
    total-aum: uint,
    is-active: bool
  }
)

(define-map investment-counter
  { office: principal }
  { count: uint }
)

(define-public (register-family-office (office-name (string-ascii 100)))
  (let ((office-principal tx-sender))
    (if (is-some (map-get? family-offices { office-principal: office-principal }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set family-offices
          { office-principal: office-principal }
          {
            office-name: office-name,
            registered-at: burn-block-height,
            total-aum: u0,
            is-active: true
          }
        )
        (map-set investment-counter
          { office: office-principal }
          { count: u0 }
        )
        (ok true)
      )
    )
  )
)

(define-public (record-investment
  (asset-name (string-ascii 100))
  (amount uint)
  (asset-type (string-ascii 50))
  (valuation uint)
)
  (let (
    (office-principal tx-sender)
    (inv-id (+ (var-get total-investments) u1))
    (current-count (default-to u0 (get count (map-get? investment-counter { office: office-principal }))))
  )
    (if (is-none (map-get? family-offices { office-principal: office-principal }))
      (err ERR-UNAUTHORIZED)
      (if (or (is-eq amount u0) (is-eq valuation u0))
        (err ERR-INVALID-AMOUNT)
        (begin
          (map-set investments
            { investment-id: inv-id }
            {
              owner: office-principal,
              asset-name: asset-name,
              amount: amount,
              asset-type: asset-type,
              created-at: burn-block-height,
              valuation: valuation,
              status: "active"
            }
          )
          (map-set investment-counter
            { office: office-principal }
            { count: (+ current-count u1) }
          )
          (var-set total-investments inv-id)
          (ok inv-id)
        )
      )
    )
  )
)

(define-public (update-investment-valuation (investment-id uint) (new-valuation uint))
  (let ((current-investment (map-get? investments { investment-id: investment-id })))
    (if (is-none current-investment)
      (err ERR-NOT-FOUND)
      (let ((inv (unwrap-panic current-investment)))
        (if (not (is-eq (get owner inv) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set investments
              { investment-id: investment-id }
              (merge inv { valuation: new-valuation })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (liquidate-investment (investment-id uint))
  (let ((current-investment (map-get? investments { investment-id: investment-id })))
    (if (is-none current-investment)
      (err ERR-NOT-FOUND)
      (let ((inv (unwrap-panic current-investment)))
        (if (not (is-eq (get owner inv) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set investments
              { investment-id: investment-id }
              (merge inv { status: "liquidated" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-investment (investment-id uint))
  (map-get? investments { investment-id: investment-id })
)

(define-read-only (get-office-details (office-principal principal))
  (map-get? family-offices { office-principal: office-principal })
)

(define-read-only (get-office-investment-count (office-principal principal))
  (default-to u0 (get count (map-get? investment-counter { office: office-principal })))
)

(define-read-only (get-total-investments)
  (ok (var-get total-investments))
)

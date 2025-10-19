(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u101))
(define-constant ERR_ASSET_NOT_FOUND (err u102))

(define-data-var next-asset-id uint u1)

(define-map asset-portfolio
  { asset-id: uint }
  {
    owner: principal,
    asset-type: (string-ascii 50),
    location: (string-ascii 200),
    valuation: uint,
    marketing-strategy: (string-ascii 300),
    status: (string-ascii 20),
    listing-date: uint
  }
)

(define-map qualified-buyers
  { asset-id: uint, buyer: principal }
  {
    qualification-date: uint,
    max-offer: uint,
    approved: bool
  }
)

(define-map transactions
  { asset-id: uint }
  {
    buyer: principal,
    sale-price: uint,
    closing-date: uint,
    disposition-fee: uint
  }
)

(define-public (list-asset (asset-type (string-ascii 50)) (location (string-ascii 200)) (valuation uint) (marketing-strategy (string-ascii 300)))
  (let
    (
      (asset-id (var-get next-asset-id))
    )
    (map-set asset-portfolio
      { asset-id: asset-id }
      {
        owner: tx-sender,
        asset-type: asset-type,
        location: location,
        valuation: valuation,
        marketing-strategy: marketing-strategy,
        status: "active",
        listing-date: burn-block-height
      }
    )
    (var-set next-asset-id (+ asset-id u1))
    (ok asset-id)
  )
)

(define-public (qualify-buyer (asset-id uint) (buyer principal) (max-offer uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-portfolio { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set qualified-buyers
      { asset-id: asset-id, buyer: buyer }
      {
        qualification-date: burn-block-height,
        max-offer: max-offer,
        approved: true
      }
    )
    (ok true)
  )
)

(define-public (complete-sale (asset-id uint) (buyer principal) (sale-price uint) (disposition-fee uint))
  (let
    (
      (asset-data (unwrap! (map-get? asset-portfolio { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (is-eq (get owner asset-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set transactions
      { asset-id: asset-id }
      {
        buyer: buyer,
        sale-price: sale-price,
        closing-date: burn-block-height,
        disposition-fee: disposition-fee
      }
    )
    
    (map-set asset-portfolio
      { asset-id: asset-id }
      (merge asset-data { status: "sold" })
    )
    
    (ok true)
  )
)

(define-read-only (get-asset (asset-id uint))
  (map-get? asset-portfolio { asset-id: asset-id })
)

(define-read-only (get-buyer-qualification (asset-id uint) (buyer principal))
  (map-get? qualified-buyers { asset-id: asset-id, buyer: buyer })
)

(define-read-only (get-transaction (asset-id uint))
  (map-get? transactions { asset-id: asset-id })
)


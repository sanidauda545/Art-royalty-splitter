;; Artist Payment Distributor
;; NFT art royalty splitting system

;; Constants
(define-constant err-unauthorized (err u102))
(define-constant err-not-found (err u101))
(define-constant err-invalid-split (err u103))

;; Data Variables
(define-data-var artwork-nonce uint u0)

;; Artworks
(define-map artworks
  { artwork-id: uint }
  { creator: principal, total-contributors: uint, total-sales: uint }
)

;; Contributors
(define-map contributors
  { artwork-id: uint, contributor: principal }
  { share-percentage: uint, total-earned: uint }
)

;; Read-only
(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-contributor-share (artwork-id uint) (contributor principal))
  (map-get? contributors { artwork-id: artwork-id, contributor: contributor })
)

;; Public functions
(define-public (register-artwork (total-contributors uint))
  (let
    ((artwork-id (var-get artwork-nonce)))
    (map-set artworks
      { artwork-id: artwork-id }
      { creator: tx-sender, total-contributors: total-contributors, total-sales: u0 }
    )
    (var-set artwork-nonce (+ artwork-id u1))
    (ok artwork-id)
  )
)

(define-public (add-contributor (artwork-id uint) (contributor principal) (share-pct uint))
  (let
    ((artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found)))
    (asserts! (is-eq tx-sender (get creator artwork)) err-unauthorized)
    (asserts! (<= share-pct u100) err-invalid-split)
    (map-set contributors
      { artwork-id: artwork-id, contributor: contributor }
      { share-percentage: share-pct, total-earned: u0 }
    )
    (ok true)
  )
)

(define-public (distribute-payment (artwork-id uint) (sale-amount uint))
  (let
    ((artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found)))
    (map-set artworks
      { artwork-id: artwork-id }
      (merge artwork { total-sales: (+ (get total-sales artwork) sale-amount) })
    )
    (ok sale-amount)
  )
)

(define-public (claim-royalty (artwork-id uint))
  (let
    ((contrib (unwrap! (map-get? contributors { artwork-id: artwork-id, contributor: tx-sender }) err-not-found))
     (artwork (unwrap! (map-get? artworks { artwork-id: artwork-id }) err-not-found))
     (share (/ (* (get total-sales artwork) (get share-percentage contrib)) u100))
     (unclaimed (- share (get total-earned contrib))))
    (map-set contributors
      { artwork-id: artwork-id, contributor: tx-sender }
      (merge contrib { total-earned: share })
    )
    (ok unclaimed)
  )
)

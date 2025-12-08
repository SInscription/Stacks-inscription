;; By https://stacksinscription.com
(use-trait commission-trait .commission-trait.commission)

(define-constant ERR_NO_AUTHORITY (err u101))
(define-constant ERR_INVALID_ID (err u102))
(define-constant ERR_INVALID_PRICE (err u103))
(define-constant ERR_INVALID_STATUS (err u104))
(define-constant ERR_INVALID_INSC (err u105))
(define-constant ERR_INVALID_DEADLINE (err u106))
(define-constant ERR_PRICE_INSAME (err u107))
(define-constant ERR_AS_CONTRACT (err u108))

(define-constant MIN_PRICE u10000)
(define-constant FEE_MANAGER tx-sender)

(define-data-var mFeeRate uint u500)
(define-data-var mBidCounter uint u0)
(define-map mapBid
  uint
  {
    inscId: uint,
    price: uint,
    deadline: uint,
    offer: principal,
    status: uint
  }
)

(define-map mapOfferCounter principal uint)
(define-map mapOffer
  {offer: principal, index: uint}
  uint  ;; bidId
)

(define-public (bid (inscId uint) (price uint) (deadline uint))
  (let
    (
      (nftHolder (unwrap! (unwrap-panic (contract-call? .inscription-v3 get-owner inscId)) ERR_INVALID_ID))
      (bidId (+ (var-get mBidCounter) u1))
      (offerIndex (+ (default-to u0 (map-get? mapOfferCounter contract-caller)) u1))
    )
    (asserts! (>= price MIN_PRICE) ERR_INVALID_PRICE)
    (asserts! (>= deadline burn-block-height) ERR_INVALID_DEADLINE)
    (var-set mBidCounter bidId)
    (map-set mapBid bidId {
      inscId: inscId,
      price: price,
      deadline: deadline,
      offer: contract-caller,
      status: u1
    })
    (map-set mapOfferCounter contract-caller offerIndex)
    (map-set mapOffer {offer: contract-caller, index: offerIndex} bidId)
    (try! (stx-transfer? price tx-sender (unwrap-panic (as-contract? () tx-sender))))
    (try! (stx-transfer? u1 tx-sender nftHolder))
    (print {
      t: "bid",
      bidId: bidId,
      inscId: inscId,
      price: price,
      deadline: deadline
    })
    (ok true)
  )
)

(define-public (acceptBid (bidId uint) (price uint))
  (let
    (
      (bidInfo (unwrap! (map-get? mapBid bidId) ERR_INVALID_ID))
      (nftHolder (unwrap! (unwrap-panic (contract-call? .inscription-v3 get-owner (get inscId bidInfo))) ERR_INVALID_INSC))
      (bidPrice (get price bidInfo))
      (fee (/ (* price (var-get mFeeRate)) u10000))
    )
    (asserts! (is-eq (get status bidInfo) u1) ERR_INVALID_STATUS)
    (asserts! (is-eq nftHolder contract-caller) ERR_NO_AUTHORITY)
    (asserts! (is-eq bidPrice price) ERR_PRICE_INSAME)
    (map-set mapBid bidId (merge bidInfo {status: u3}))
    (unwrap! (as-contract?
      ((with-stx (get price bidInfo)))
      (begin
        (try! (stx-transfer? (- price fee) tx-sender (get offer bidInfo)))
        (try! (stx-transfer? fee tx-sender .inscription-profit))
      )
    ) ERR_AS_CONTRACT)
    (print {
      t: "acceptBid",
      bidId: bidId,
      inscId: (get inscId bidInfo)
    })
    (ok true)
  )
)

(define-public (changeBid (bidId uint) (price uint) (deadline uint))
  (let
    (
      (bidInfo (unwrap! (map-get? mapBid bidId) ERR_INVALID_ID))
    )
    (asserts! (is-eq (get status bidInfo) u1) ERR_INVALID_STATUS)
    (asserts! (is-eq (get offer bidInfo) contract-caller) ERR_NO_AUTHORITY)
    (asserts! (> price MIN_PRICE) ERR_INVALID_PRICE)
    (asserts! (>= deadline burn-block-height) ERR_INVALID_DEADLINE)
    (if (> price (get price bidInfo))
      (try! (stx-transfer? (- price (get price bidInfo)) (get offer bidInfo) (unwrap-panic (as-contract? () tx-sender))))
      (if (< price (get price bidInfo))
        (unwrap! (as-contract? () (try! (stx-transfer? (- (get price bidInfo) price) tx-sender (get offer bidInfo)))) ERR_AS_CONTRACT)
        true
      )
    )
    (print {
      t: "changeBid",
      bidId: bidId,
      inscId: (get inscId bidInfo),
      price: price,
      deadline: deadline,
    })
    (ok true)
  )
)

(define-public (cancelBid (bidId uint))
  (let
    (
      (bidInfo (unwrap! (map-get? mapBid bidId) ERR_INVALID_ID))
    )
    (asserts! (is-eq (get status bidInfo) u1) ERR_INVALID_STATUS)
    (asserts! (is-eq (get offer bidInfo) contract-caller) ERR_NO_AUTHORITY)
    (map-set mapBid bidId (merge bidInfo {status: u2}))
    (unwrap! (as-contract?
      ((with-stx (get price bidInfo)))
      (try! (stx-transfer? (get price bidInfo) tx-sender (get offer bidInfo)))
    ) ERR_AS_CONTRACT)
    (print {
      t: "cancelBid",
      bidId: bidId,
      inscId: (get inscId bidInfo)
    })
    (ok true)
  )
)

(define-public (setFeeRate (feeRate uint))
  (begin
    (asserts! (is-eq contract-caller FEE_MANAGER) ERR_NO_AUTHORITY)
    (ok (var-set mFeeRate feeRate))
  )
)

(define-read-only (getSummary)
  {
    mFeeRate: (var-get mFeeRate),
    mBidCounter: (var-get mBidCounter),    
  }
)

(define-read-only (getBid (bidId uint))
  (map-get? mapBid bidId)
)

(define-read-only (getBids (bidIds (list 100 uint)))
  (map getBid bidIds)
)

(define-read-only (getOfferCount (user principal))
  (default-to u0 (map-get? mapOfferCounter user))
)

(define-read-only (getOfferBidId (info {offer: principal, index: uint}))
  (default-to u0 (map-get? mapOffer info))
)

(define-read-only (getOfferBidIds (infos (list 100 {offer: principal, index: uint})))
  (map getOfferBidId infos)
)

;; todo
(define-read-only (getDes)
  (principal-destruct? 'SP1BMZTS416A3VTMN0SYTRMEJSCHW75RRAKXWF4DZ)
)

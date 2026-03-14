;; title: auto_auction_bidding_registry
;; version: 1.0.0
;; summary: Smart contract for Auto Auction Bidding Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-BID u400)
(define-constant ERR-AUCTION-CLOSED u403)
(define-constant ERR-INSUFFICIENT-AMOUNT u402)

(define-map auctions
  {auction-id: uint}
  {vehicle-vin: (string-ascii 20), seller: principal, start-price: uint, highest-bid: uint, highest-bidder: principal, closed: bool, created-at: uint}
)

(define-map bids
  {auction-id: uint, bidder: principal}
  {bid-amount: uint, bid-time: uint}
)

(define-map user-bidding-history
  {user: principal}
  {total-bids: uint, total-amount: uint, wins: uint}
)

(define-data-var auction-counter uint u0)

(define-read-only (get-auction (auction-id uint))
  (ok (map-get? auctions {auction-id: auction-id}))
)

(define-read-only (get-bidder-history (user principal))
  (ok (map-get? user-bidding-history {user: user}))
)

(define-read-only (get-auction-highest-bid (auction-id uint))
  (let ((auction (map-get? auctions {auction-id: auction-id})))
    (if (is-some auction)
      (ok (get highest-bid (unwrap-panic auction)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (create-auction (vehicle-vin (string-ascii 20)) (start-price uint))
  (let ((new-auction-id (+ (var-get auction-counter) u1)))
    (map-set auctions
      {auction-id: new-auction-id}
      {vehicle-vin: vehicle-vin, seller: tx-sender, start-price: start-price, highest-bid: start-price, highest-bidder: tx-sender, closed: false, created-at: burn-block-height}
    )
    (var-set auction-counter new-auction-id)
    (ok new-auction-id)
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let ((auction (map-get? auctions {auction-id: auction-id})))
    (if (is-none auction)
      (err ERR-NOT-FOUND)
      (let ((auction-data (unwrap-panic auction)))
        (if (get closed auction-data)
          (err ERR-AUCTION-CLOSED)
          (if (< bid-amount (get highest-bid auction-data))
            (err ERR-INVALID-BID)
            (let ((current-history (default-to {total-bids: u0, total-amount: u0, wins: u0} (map-get? user-bidding-history {user: tx-sender}))))
              (begin
                (map-set auctions
                  {auction-id: auction-id}
                  (merge auction-data {highest-bid: bid-amount, highest-bidder: tx-sender})
                )
                (map-set bids
                  {auction-id: auction-id, bidder: tx-sender}
                  {bid-amount: bid-amount, bid-time: burn-block-height}
                )
                (map-set user-bidding-history
                  {user: tx-sender}
                  {total-bids: (+ (get total-bids current-history) u1), total-amount: (+ (get total-amount current-history) bid-amount), wins: (get wins current-history)}
                )
                (ok true)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (close-auction (auction-id uint))
  (let ((auction (map-get? auctions {auction-id: auction-id})))
    (if (is-none auction)
      (err ERR-NOT-FOUND)
      (let ((auction-data (unwrap-panic auction)))
        (if (not (is-eq (get seller auction-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (let ((winner-history (default-to {total-bids: u0, total-amount: u0, wins: u0} (map-get? user-bidding-history {user: (get highest-bidder auction-data)}))))
            (begin
              (map-set auctions
                {auction-id: auction-id}
                (merge auction-data {closed: true})
              )
              (map-set user-bidding-history
                {user: (get highest-bidder auction-data)}
                {total-bids: (get total-bids winner-history), total-amount: (get total-amount winner-history), wins: (+ (get wins winner-history) u1)}
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (cancel-auction (auction-id uint))
  (let ((auction (map-get? auctions {auction-id: auction-id})))
    (if (is-none auction)
      (err ERR-NOT-FOUND)
      (let ((auction-data (unwrap-panic auction)))
        (if (not (is-eq (get seller auction-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set auctions
              {auction-id: auction-id}
              (merge auction-data {closed: true})
            )
            (ok true)
          )
        )
      )
    )
  )
)

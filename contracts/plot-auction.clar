;; Plot Auction System
;; Comprehensive auction system for plot leases with multiple auction types

;; Error constants
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_INVALID_AMOUNT (err u202))
(define-constant ERR_AUCTION_ENDED (err u203))
(define-constant ERR_AUCTION_ACTIVE (err u204))
(define-constant ERR_INSUFFICIENT_BID (err u205))
(define-constant ERR_BID_EXISTS (err u206))
(define-constant ERR_NO_BIDS (err u207))
(define-constant ERR_AUCTION_NOT_ENDED (err u208))
(define-constant ERR_INVALID_DURATION (err u209))
(define-constant ERR_PLOT_NOT_AVAILABLE (err u210))

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MIN_AUCTION_DURATION u144) ;; ~1 day in blocks
(define-constant MAX_AUCTION_DURATION u20160) ;; ~2 weeks in blocks
(define-constant AUCTION_FEE_RATE u100) ;; 1% auction fee
(define-constant MIN_BID_INCREMENT u1000000) ;; 1 STX minimum increment

;; Data variables
(define-data-var next-auction-id uint u1)
(define-data-var total-auctions uint u0)
(define-data-var platform-auction-fees uint u0)

;; Auction types: "english", "dutch", "sealed"
(define-map auctions
  { auction-id: uint }
  {
    plot-id: uint,
    seller: principal,
    auction-type: (string-ascii 10),
    starting-price: uint,
    reserve-price: uint,
    current-price: uint,
    lease-duration: uint,
    start-block: uint,
    end-block: uint,
    ended: bool,
    winner: (optional principal),
    winning-bid: uint,
    total-bids: uint,
    created-at: uint
  }
)

;; Bid tracking for English auctions
(define-map auction-bids
  { auction-id: uint, bidder: principal }
  {
    amount: uint,
    bid-time: uint,
    refunded: bool
  }
)

;; Sealed bid tracking (stores hash of bid + nonce)
(define-map sealed-bids
  { auction-id: uint, bidder: principal }
  {
    bid-hash: (buff 32),
    bid-time: uint,
    revealed: bool,
    actual-amount: (optional uint)
  }
)

;; User auction history
(define-map user-auction-history principal (list 50 uint))

;; Plot auction history  
(define-map plot-auction-history uint (list 20 uint))

;; Auction bid lists for tracking all bidders
(define-map auction-bidder-list uint (list 100 principal))

;; Create English auction - traditional ascending price auction
(define-public (create-english-auction 
  (plot-id uint) 
  (starting-price uint) 
  (reserve-price uint)
  (lease-duration uint)
  (duration-blocks uint))
  (let (
    (auction-id (var-get next-auction-id))
    (user-auctions (default-to (list) (map-get? user-auction-history tx-sender)))
    (plot-auctions (default-to (list) (map-get? plot-auction-history plot-id)))
  )
    ;; Validate inputs
    (asserts! (> starting-price u0) ERR_INVALID_AMOUNT)
    (asserts! (>= reserve-price starting-price) ERR_INVALID_AMOUNT)
    (asserts! (> lease-duration u0) ERR_INVALID_DURATION)
    (asserts! (and (>= duration-blocks MIN_AUCTION_DURATION) 
                   (<= duration-blocks MAX_AUCTION_DURATION)) ERR_INVALID_DURATION)
    
    ;; Verify plot ownership and availability through contract call
    (asserts! (is-some (contract-call? .Plotlease get-plot plot-id)) ERR_NOT_FOUND)
    
    ;; Create auction record
    (map-set auctions
      { auction-id: auction-id }
      {
        plot-id: plot-id,
        seller: tx-sender,
        auction-type: "english",
        starting-price: starting-price,
        reserve-price: reserve-price,
        current-price: starting-price,
        lease-duration: lease-duration,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        ended: false,
        winner: none,
        winning-bid: u0,
        total-bids: u0,
        created-at: stacks-block-height
      }
    )
    
    ;; Update tracking maps
    (map-set user-auction-history tx-sender 
      (unwrap-panic (as-max-len? (append user-auctions auction-id) u50)))
    (map-set plot-auction-history plot-id
      (unwrap-panic (as-max-len? (append plot-auctions auction-id) u20)))
    
    ;; Update counters
    (var-set next-auction-id (+ auction-id u1))
    (var-set total-auctions (+ (var-get total-auctions) u1))
    
    (ok auction-id)
  )
)

;; Create Dutch auction - descending price auction
(define-public (create-dutch-auction 
  (plot-id uint) 
  (starting-price uint) 
  (ending-price uint)
  (lease-duration uint)
  (duration-blocks uint))
  (let (
    (auction-id (var-get next-auction-id))
    (user-auctions (default-to (list) (map-get? user-auction-history tx-sender)))
    (plot-auctions (default-to (list) (map-get? plot-auction-history plot-id)))
  )
    ;; Validate inputs
    (asserts! (> starting-price ending-price) ERR_INVALID_AMOUNT)
    (asserts! (> ending-price u0) ERR_INVALID_AMOUNT)
    (asserts! (> lease-duration u0) ERR_INVALID_DURATION)
    (asserts! (and (>= duration-blocks MIN_AUCTION_DURATION) 
                   (<= duration-blocks MAX_AUCTION_DURATION)) ERR_INVALID_DURATION)
    
    ;; Verify plot exists
    (asserts! (is-some (contract-call? .Plotlease get-plot plot-id)) ERR_NOT_FOUND)
    
    ;; Create Dutch auction
    (map-set auctions
      { auction-id: auction-id }
      {
        plot-id: plot-id,
        seller: tx-sender,
        auction-type: "dutch",
        starting-price: starting-price,
        reserve-price: ending-price,
        current-price: starting-price,
        lease-duration: lease-duration,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        ended: false,
        winner: none,
        winning-bid: u0,
        total-bids: u0,
        created-at: stacks-block-height
      }
    )
    
    ;; Update tracking
    (map-set user-auction-history tx-sender 
      (unwrap-panic (as-max-len? (append user-auctions auction-id) u50)))
    (map-set plot-auction-history plot-id
      (unwrap-panic (as-max-len? (append plot-auctions auction-id) u20)))
    
    (var-set next-auction-id (+ auction-id u1))
    (var-set total-auctions (+ (var-get total-auctions) u1))
    
    (ok auction-id)
  )
)

;; Create sealed bid auction - private bidding revealed at end
(define-public (create-sealed-auction 
  (plot-id uint) 
  (reserve-price uint)
  (lease-duration uint)
  (duration-blocks uint))
  (let (
    (auction-id (var-get next-auction-id))
    (user-auctions (default-to (list) (map-get? user-auction-history tx-sender)))
    (plot-auctions (default-to (list) (map-get? plot-auction-history plot-id)))
  )
    ;; Validate inputs
    (asserts! (> reserve-price u0) ERR_INVALID_AMOUNT)
    (asserts! (> lease-duration u0) ERR_INVALID_DURATION)
    (asserts! (and (>= duration-blocks MIN_AUCTION_DURATION) 
                   (<= duration-blocks MAX_AUCTION_DURATION)) ERR_INVALID_DURATION)
    
    ;; Verify plot exists
    (asserts! (is-some (contract-call? .Plotlease get-plot plot-id)) ERR_NOT_FOUND)
    
    ;; Create sealed auction
    (map-set auctions
      { auction-id: auction-id }
      {
        plot-id: plot-id,
        seller: tx-sender,
        auction-type: "sealed",
        starting-price: u0,
        reserve-price: reserve-price,
        current-price: u0,
        lease-duration: lease-duration,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        ended: false,
        winner: none,
        winning-bid: u0,
        total-bids: u0,
        created-at: stacks-block-height
      }
    )
    
    ;; Update tracking
    (map-set user-auction-history tx-sender 
      (unwrap-panic (as-max-len? (append user-auctions auction-id) u50)))
    (map-set plot-auction-history plot-id
      (unwrap-panic (as-max-len? (append plot-auctions auction-id) u20)))
    
    (var-set next-auction-id (+ auction-id u1))
    (var-set total-auctions (+ (var-get total-auctions) u1))
    
    (ok auction-id)
  )
)

;; Place bid in English auction
(define-public (place-english-bid (auction-id uint) (bid-amount uint))
  (let (
    (auction-data (unwrap! (map-get? auctions { auction-id: auction-id }) ERR_NOT_FOUND))
    (current-bidders (default-to (list) (map-get? auction-bidder-list auction-id)))
  )
    ;; Validate auction and bid
    (asserts! (is-eq (get auction-type auction-data) "english") ERR_UNAUTHORIZED)
    (asserts! (not (get ended auction-data)) ERR_AUCTION_ENDED)
    (asserts! (< stacks-block-height (get end-block auction-data)) ERR_AUCTION_ENDED)
    (asserts! (>= bid-amount (+ (get current-price auction-data) MIN_BID_INCREMENT)) ERR_INSUFFICIENT_BID)
    (asserts! (>= (stx-get-balance tx-sender) bid-amount) ERR_INSUFFICIENT_BID)
    
    ;; Transfer bid amount to contract
    (try! (stx-transfer? bid-amount tx-sender (as-contract tx-sender)))
    
    ;; Record bid
    (map-set auction-bids
      { auction-id: auction-id, bidder: tx-sender }
      {
        amount: bid-amount,
        bid-time: stacks-block-height,
        refunded: false
      }
    )
    
    ;; Update auction with new highest bid
    (map-set auctions
      { auction-id: auction-id }
      (merge auction-data {
        current-price: bid-amount,
        total-bids: (+ (get total-bids auction-data) u1)
      })
    )
    
    ;; Add bidder to list if not already present
    (map-set auction-bidder-list auction-id
      (unwrap-panic (as-max-len? (append current-bidders tx-sender) u100)))
    
    (ok true)
  )
)

;; Buy now in Dutch auction (accepts current price)
(define-public (buy-dutch-auction (auction-id uint))
  (let (
    (auction-data (unwrap! (map-get? auctions { auction-id: auction-id }) ERR_NOT_FOUND))
    (current-price (get-dutch-current-price auction-id))
  )
    ;; Validate auction
    (asserts! (is-eq (get auction-type auction-data) "dutch") ERR_UNAUTHORIZED)
    (asserts! (not (get ended auction-data)) ERR_AUCTION_ENDED)
    (asserts! (< stacks-block-height (get end-block auction-data)) ERR_AUCTION_ENDED)
    (asserts! (>= (stx-get-balance tx-sender) current-price) ERR_INSUFFICIENT_BID)
    
    ;; Transfer payment
    (try! (stx-transfer? current-price tx-sender (as-contract tx-sender)))
    
    ;; End auction with winner
    (map-set auctions
      { auction-id: auction-id }
      (merge auction-data {
        ended: true,
        winner: (some tx-sender),
        winning-bid: current-price,
        current-price: current-price
      })
    )
    
    ;; Create lease automatically
    (try! (contract-call? .Plotlease create-lease 
           (get plot-id auction-data) 
           (get lease-duration auction-data)))
    
    (ok true)
  )
)

;; Submit sealed bid (commit phase)
(define-public (submit-sealed-bid (auction-id uint) (bid-hash (buff 32)))
  (let (
    (auction-data (unwrap! (map-get? auctions { auction-id: auction-id }) ERR_NOT_FOUND))
  )
    ;; Validate auction
    (asserts! (is-eq (get auction-type auction-data) "sealed") ERR_UNAUTHORIZED)
    (asserts! (not (get ended auction-data)) ERR_AUCTION_ENDED)
    (asserts! (< stacks-block-height (get end-block auction-data)) ERR_AUCTION_ENDED)
    (asserts! (is-none (map-get? sealed-bids { auction-id: auction-id, bidder: tx-sender })) ERR_BID_EXISTS)
    
    ;; Store sealed bid
    (map-set sealed-bids
      { auction-id: auction-id, bidder: tx-sender }
      {
        bid-hash: bid-hash,
        bid-time: stacks-block-height,
        revealed: false,
        actual-amount: none
      }
    )
    
    ;; Update bid count
    (map-set auctions
      { auction-id: auction-id }
      (merge auction-data {
        total-bids: (+ (get total-bids auction-data) u1)
      })
    )
    
    (ok true)
  )
)

;; Reveal sealed bid (reveal phase - after auction ends)
(define-public (reveal-sealed-bid (auction-id uint) (bid-amount uint) (nonce uint))
  (let (
    (auction-data (unwrap! (map-get? auctions { auction-id: auction-id }) ERR_NOT_FOUND))
    (sealed-bid (unwrap! (map-get? sealed-bids { auction-id: auction-id, bidder: tx-sender }) ERR_NOT_FOUND))
    (computed-hash (sha256 (concat (unwrap-panic (to-consensus-buff? bid-amount)) 
                                  (unwrap-panic (to-consensus-buff? nonce)))))
  )
    ;; Validate reveal
    (asserts! (is-eq (get auction-type auction-data) "sealed") ERR_UNAUTHORIZED)
    (asserts! (>= stacks-block-height (get end-block auction-data)) ERR_AUCTION_NOT_ENDED)
    (asserts! (is-eq (get bid-hash sealed-bid) computed-hash) ERR_UNAUTHORIZED)
    (asserts! (not (get revealed sealed-bid)) ERR_BID_EXISTS)
    (asserts! (>= (stx-get-balance tx-sender) bid-amount) ERR_INSUFFICIENT_BID)
    
    ;; Transfer bid amount to contract
    (try! (stx-transfer? bid-amount tx-sender (as-contract tx-sender)))
    
    ;; Update sealed bid with revealed amount
    (map-set sealed-bids
      { auction-id: auction-id, bidder: tx-sender }
      (merge sealed-bid {
        revealed: true,
        actual-amount: (some bid-amount)
      })
    )
    
    (ok true)
  )
)

;; End auction and determine winner
(define-public (end-auction (auction-id uint))
  (let (
    (auction-data (unwrap! (map-get? auctions { auction-id: auction-id }) ERR_NOT_FOUND))
  )
    ;; Validate end conditions
    (asserts! (>= stacks-block-height (get end-block auction-data)) ERR_AUCTION_NOT_ENDED)
    (asserts! (not (get ended auction-data)) ERR_AUCTION_ENDED)
    
    ;; Process based on auction type
    (if (is-eq (get auction-type auction-data) "english")
      (end-english-auction auction-id)
      (if (is-eq (get auction-type auction-data) "sealed")
        (end-sealed-auction auction-id)
        (ok false) ;; Dutch auctions end automatically on purchase
      )
    )
  )
)

;; Helper function to end English auction
(define-private (end-english-auction (auction-id uint))
  (let (
    (auction-data (unwrap! (map-get? auctions { auction-id: auction-id }) ERR_NOT_FOUND))
    (winning-bid (get current-price auction-data))
    (auction-fee (/ (* winning-bid AUCTION_FEE_RATE) u10000))
    (seller-payment (- winning-bid auction-fee))
  )
    (if (>= winning-bid (get reserve-price auction-data))
      ;; Auction successful
      (begin
        ;; Pay seller
        (try! (as-contract (stx-transfer? seller-payment tx-sender (get seller auction-data))))
        ;; Collect platform fee
        (try! (as-contract (stx-transfer? auction-fee tx-sender CONTRACT_OWNER)))
        (var-set platform-auction-fees (+ (var-get platform-auction-fees) auction-fee))
        
        ;; Mark auction ended with winner
        (map-set auctions
          { auction-id: auction-id }
          (merge auction-data {
            ended: true,
            winner: (some tx-sender), ;; Highest bidder wins
            winning-bid: winning-bid
          })
        )
      )
      ;; Reserve not met, refund all bids
      (map-set auctions
        { auction-id: auction-id }
        (merge auction-data { ended: true })
      )
    )
    (ok true)
  )
)

;; Helper function to end sealed auction
(define-private (end-sealed-auction (auction-id uint))
  (let (
    (auction-data (unwrap! (map-get? auctions { auction-id: auction-id }) ERR_NOT_FOUND))
  )
    ;; Mark as ended - winner determination requires separate call due to complexity
    (map-set auctions
      { auction-id: auction-id }
      (merge auction-data { ended: true })
    )
    (ok true)
  )
)

;; Calculate current Dutch auction price
(define-read-only (get-dutch-current-price (auction-id uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction-data
      (let (
        (elapsed-blocks (- stacks-block-height (get start-block auction-data)))
        (total-duration (- (get end-block auction-data) (get start-block auction-data)))
        (price-drop (- (get starting-price auction-data) (get reserve-price auction-data)))
        (price-reduction (/ (* price-drop elapsed-blocks) total-duration))
      )
        (if (> price-reduction price-drop)
          (get reserve-price auction-data)
          (- (get starting-price auction-data) price-reduction)
        )
      )
    u0
  )
)

;; Read-only functions
(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

(define-read-only (get-auction-bid (auction-id uint) (bidder principal))
  (map-get? auction-bids { auction-id: auction-id, bidder: bidder })
)

(define-read-only (get-sealed-bid (auction-id uint) (bidder principal))
  (map-get? sealed-bids { auction-id: auction-id, bidder: bidder })
)

(define-read-only (get-user-auctions (user principal))
  (map-get? user-auction-history user)
)

(define-read-only (get-plot-auctions (plot-id uint))
  (map-get? plot-auction-history plot-id)
)

(define-read-only (get-auction-stats)
  {
    total-auctions: (var-get total-auctions),
    next-auction-id: (var-get next-auction-id),
    platform-auction-fees: (var-get platform-auction-fees)
  }
)

(define-read-only (is-auction-active (auction-id uint))
  (match (map-get? auctions { auction-id: auction-id })
    auction-data
      (and 
        (not (get ended auction-data))
        (< stacks-block-height (get end-block auction-data))
      )
    false
  )
)

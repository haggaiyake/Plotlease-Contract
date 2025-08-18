(define-fungible-token plot-lease-token)

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_LEASE_EXPIRED (err u103))
(define-constant ERR_LEASE_ACTIVE (err u104))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u105))
(define-constant ERR_ALREADY_EXISTS (err u106))
(define-constant ERR_INVALID_COORDINATES (err u107))
(define-constant ERR_DISPUTE_EXISTS (err u108))

(define-data-var next-lease-id uint u1)
(define-data-var total-plots uint u0)
(define-data-var platform-fee-rate uint u250)

(define-map plots
  { plot-id: uint }
  {
    owner: principal,
    coordinates: { x: uint, y: uint },
    size-sqm: uint,
    lease-rate-per-block: uint,
    available: bool,
    created-at: uint
  }
)

(define-map leases
  { lease-id: uint }
  {
    plot-id: uint,
    lessee: principal,
    lessor: principal,
    start-block: uint,
    duration-blocks: uint,
    rate-per-block: uint,
    total-amount: uint,
    paid-amount: uint,
    active: bool,
    created-at: uint
  }
)

(define-map lease-tokens
  { token-id: uint }
  {
    lease-id: uint,
    owner: principal,
    transferable: bool
  }
)

(define-map disputes
  { dispute-id: uint }
  {
    lease-id: uint,
    complainant: principal,
    reason: (string-ascii 256),
    status: (string-ascii 20),
    created-at: uint,
    resolved-at: (optional uint)
  }
)

(define-map user-plots principal (list 50 uint))
(define-map user-leases principal (list 50 uint))
(define-map plot-lease-history uint (list 20 uint))

(define-data-var next-dispute-id uint u1)
(define-data-var next-token-id uint u1)

(define-public (register-plot (coordinates { x: uint, y: uint }) (size-sqm uint) (lease-rate-per-block uint))
  (let (
    (plot-id (var-get total-plots))
    (current-plots (default-to (list) (map-get? user-plots tx-sender)))
  )
    (asserts! (> size-sqm u0) ERR_INVALID_AMOUNT)
    (asserts! (> lease-rate-per-block u0) ERR_INVALID_AMOUNT)
    (asserts! (and (< (get x coordinates) u1000000) (< (get y coordinates) u1000000)) ERR_INVALID_COORDINATES)
    
    (asserts! (map-set plots
      { plot-id: plot-id }
      {
        owner: tx-sender,
        coordinates: coordinates,
        size-sqm: size-sqm,
        lease-rate-per-block: lease-rate-per-block,
        available: true,
        created-at: stacks-block-height
      }
    ) ERR_ALREADY_EXISTS)
    
    (map-set user-plots tx-sender (unwrap-panic (as-max-len? (append current-plots plot-id) u50)))
    (var-set total-plots (+ plot-id u1))
    (ok plot-id)
  )
)

(define-public (create-lease (plot-id uint) (duration-blocks uint))
  (let (
    (plot-data (unwrap! (map-get? plots { plot-id: plot-id }) ERR_NOT_FOUND))
    (lease-id (var-get next-lease-id))
    (rate-per-block (get lease-rate-per-block plot-data))
    (total-amount (* rate-per-block duration-blocks))
    (current-leases (default-to (list) (map-get? user-leases tx-sender)))
    (plot-history (default-to (list) (map-get? plot-lease-history plot-id)))
  )
    (asserts! (get available plot-data) ERR_LEASE_ACTIVE)
    (asserts! (> duration-blocks u0) ERR_INVALID_AMOUNT)
    (asserts! (>= (stx-get-balance tx-sender) total-amount) ERR_INSUFFICIENT_PAYMENT)
    
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    (asserts! (map-set leases
      { lease-id: lease-id }
      {
        plot-id: plot-id,
        lessee: tx-sender,
        lessor: (get owner plot-data),
        start-block: stacks-block-height,
        duration-blocks: duration-blocks,
        rate-per-block: rate-per-block,
        total-amount: total-amount,
        paid-amount: total-amount,
        active: true,
        created-at: stacks-block-height
      }
    ) ERR_ALREADY_EXISTS)
    
    (map-set plots
      { plot-id: plot-id }
      (merge plot-data { available: false })
    )
    
    (map-set user-leases tx-sender (unwrap-panic (as-max-len? (append current-leases lease-id) u50)))
    (map-set plot-lease-history plot-id (unwrap-panic (as-max-len? (append plot-history lease-id) u20)))
    
    (var-set next-lease-id (+ lease-id u1))
    (ok lease-id)
  )
)

(define-public (tokenize-lease (lease-id uint))
  (let (
    (lease-data (unwrap! (map-get? leases { lease-id: lease-id }) ERR_NOT_FOUND))
    (token-id (var-get next-token-id))
  )
    (asserts! (is-eq tx-sender (get lessee lease-data)) ERR_UNAUTHORIZED)
    (asserts! (get active lease-data) ERR_LEASE_EXPIRED)
    
    (try! (ft-mint? plot-lease-token u1000000 tx-sender))
    
    (asserts! (map-set lease-tokens
      { token-id: token-id }
      {
        lease-id: lease-id,
        owner: tx-sender,
        transferable: true
      }
    ) ERR_ALREADY_EXISTS)
    
    (var-set next-token-id (+ token-id u1))
    (ok token-id)
  )
)

(define-public (transfer-lease-token (token-id uint) (recipient principal))
  (let (
    (token-data (unwrap! (map-get? lease-tokens { token-id: token-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner token-data)) ERR_UNAUTHORIZED)
    (asserts! (get transferable token-data) ERR_UNAUTHORIZED)
    
    (map-set lease-tokens
      { token-id: token-id }
      (merge token-data { owner: recipient })
    )
    
    (try! (ft-transfer? plot-lease-token u1000000 tx-sender recipient))
    (ok true)
  )
)

(define-public (end-lease (lease-id uint))
  (let (
    (lease-data (unwrap! (map-get? leases { lease-id: lease-id }) ERR_NOT_FOUND))
    (plot-data (unwrap! (map-get? plots { plot-id: (get plot-id lease-data) }) ERR_NOT_FOUND))
    (end-block (+ (get start-block lease-data) (get duration-blocks lease-data)))
    (platform-fee (/ (* (get paid-amount lease-data) (var-get platform-fee-rate)) u10000))
    (lessor-payment (- (get paid-amount lease-data) platform-fee))
  )
    (asserts! (or 
      (is-eq tx-sender (get lessee lease-data))
      (is-eq tx-sender (get lessor lease-data))
      (>= stacks-block-height end-block)
    ) ERR_UNAUTHORIZED)
    (asserts! (get active lease-data) ERR_LEASE_EXPIRED)
    
    (try! (as-contract (stx-transfer? lessor-payment tx-sender (get lessor lease-data))))
    (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT_OWNER)))
    
    (map-set leases
      { lease-id: lease-id }
      (merge lease-data { active: false })
    )
    
    (map-set plots
      { plot-id: (get plot-id lease-data) }
      (merge plot-data { available: true })
    )
    
    (ok true)
  )
)

(define-public (create-dispute (lease-id uint) (reason (string-ascii 256)))
  (let (
    (lease-data (unwrap! (map-get? leases { lease-id: lease-id }) ERR_NOT_FOUND))
    (dispute-id (var-get next-dispute-id))
  )
    (asserts! (or 
      (is-eq tx-sender (get lessee lease-data))
      (is-eq tx-sender (get lessor lease-data))
    ) ERR_UNAUTHORIZED)
    (asserts! (get active lease-data) ERR_LEASE_EXPIRED)
    
    (map-set disputes
      { dispute-id: dispute-id }
      {
        lease-id: lease-id,
        complainant: tx-sender,
        reason: reason,
        status: "open",
        created-at: stacks-block-height,
        resolved-at: none
      }
    )
    
    (var-set next-dispute-id (+ dispute-id u1))
    (ok dispute-id)
  )
)

(define-public (resolve-dispute (dispute-id uint) (resolution (string-ascii 20)))
  (let (
    (dispute-data (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute-data { 
        status: resolution,
        resolved-at: (some stacks-block-height)
      })
    )
    
    (ok true)
  )
)

(define-public (update-plot-rate (plot-id uint) (new-rate uint))
  (let (
    (plot-data (unwrap! (map-get? plots { plot-id: plot-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner plot-data)) ERR_UNAUTHORIZED)
    (asserts! (get available plot-data) ERR_LEASE_ACTIVE)
    (asserts! (> new-rate u0) ERR_INVALID_AMOUNT)
    
    (map-set plots
      { plot-id: plot-id }
      (merge plot-data { lease-rate-per-block: new-rate })
    )

    (ok true)
  )
)

(define-read-only (get-plot (plot-id uint))
  (map-get? plots { plot-id: plot-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-lease-token (token-id uint))
  (map-get? lease-tokens { token-id: token-id })
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-user-plots (user principal))
  (map-get? user-plots user)
)

(define-read-only (get-user-leases (user principal))
  (map-get? user-leases user)
)

(define-read-only (get-plot-lease-history (plot-id uint))
  (map-get? plot-lease-history plot-id)
)

(define-read-only (is-lease-active (lease-id uint))
  (match (map-get? leases { lease-id: lease-id })
    lease-data
      (let (
        (end-block (+ (get start-block lease-data) (get duration-blocks lease-data)))
      )
        (and (get active lease-data) (< stacks-block-height end-block))
      )
    false
  )
)

(define-read-only (get-platform-stats)
  {
    total-plots: (var-get total-plots),
    next-lease-id: (var-get next-lease-id),
    next-token-id: (var-get next-token-id),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

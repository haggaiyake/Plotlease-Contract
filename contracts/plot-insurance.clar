;; Plot Insurance System for Plotlease
;; Provides risk protection for plot owners and lessees

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u400))
(define-constant err-not-found (err u401))
(define-constant err-invalid-amount (err u402))
(define-constant err-policy-exists (err u403))
(define-constant err-policy-expired (err u404))
(define-constant err-claim-exists (err u405))
(define-constant err-insufficient-coverage (err u406))
(define-constant err-invalid-coverage-type (err u407))

;; Insurance configuration constants
(define-constant base-premium-rate u500)      ;; 5% base premium rate (in basis points)
(define-constant max-coverage-amount u100000000) ;; 100 STX maximum coverage
(define-constant min-coverage-amount u1000000)   ;; 1 STX minimum coverage
(define-constant policy-duration-blocks u144000) ;; ~100 days default policy duration
(define-constant claim-processing-period u1440)  ;; ~10 days claim processing time

;; Coverage types: "dispute", "damage", "default", "comprehensive"
;; Risk multipliers for different coverage types
(define-constant dispute-risk-multiplier u100)      ;; 1.0x base rate
(define-constant damage-risk-multiplier u150)       ;; 1.5x base rate  
(define-constant default-risk-multiplier u200)      ;; 2.0x base rate
(define-constant comprehensive-risk-multiplier u300) ;; 3.0x base rate

;; Data variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-premiums-collected uint u0)
(define-data-var total-claims-paid uint u0)
(define-data-var insurance-pool-balance uint u0)

;; Insurance policies
(define-map insurance-policies
  { policy-id: uint }
  {
    policy-holder: principal,
    plot-id: (optional uint),
    lease-id: (optional uint),
    coverage-type: (string-ascii 20),
    coverage-amount: uint,
    premium-paid: uint,
    start-block: uint,
    end-block: uint,
    active: bool,
    claims-count: uint
  }
)

;; Insurance claims
(define-map insurance-claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-type: (string-ascii 20),
    description: (string-ascii 300),
    claimed-amount: uint,
    evidence-hash: (optional (buff 32)),
    status: (string-ascii 20),
    submitted-at: uint,
    processed-at: (optional uint),
    approved-amount: uint
  }
)

;; Risk assessment data
(define-map plot-risk-factors
  { plot-id: uint }
  {
    dispute-history: uint,
    damage-incidents: uint,
    default-rate: uint,
    risk-score: uint,
    last-updated: uint
  }
)

;; User insurance history
(define-map user-insurance-history
  { user: principal }
  {
    total-policies: uint,
    active-policies: uint,
    total-claims: uint,
    approved-claims: uint,
    total-premiums-paid: uint,
    total-payouts-received: uint
  }
)

;; Policy coverage tracking
(define-map coverage-utilization
  { policy-id: uint }
  {
    total-coverage: uint,
    used-coverage: uint,
    remaining-coverage: uint
  }
)

;; Helper functions
(define-private (calculate-premium (coverage-amount uint) (coverage-type (string-ascii 20)) (risk-score uint))
  (let (
    (base-premium (/ (* coverage-amount base-premium-rate) u10000))
    (risk-multiplier (get-risk-multiplier coverage-type))
    (risk-adjustment (/ (* risk-score u10) u100))
  )
    (+ base-premium (/ (* base-premium (+ risk-multiplier risk-adjustment)) u100))
  )
)

(define-private (get-risk-multiplier (coverage-type (string-ascii 20)))
  (if (is-eq coverage-type "dispute")
    dispute-risk-multiplier
    (if (is-eq coverage-type "damage")
      damage-risk-multiplier
      (if (is-eq coverage-type "default")
        default-risk-multiplier
        comprehensive-risk-multiplier
      )
    )
  )
)

(define-private (validate-coverage-type (coverage-type (string-ascii 20)))
  (or 
    (is-eq coverage-type "dispute")
    (is-eq coverage-type "damage")
    (is-eq coverage-type "default")
    (is-eq coverage-type "comprehensive")
  )
)

;; Read-only functions
(define-read-only (get-insurance-policy (policy-id uint))
  (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-insurance-claim (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-plot-risk-factors (plot-id uint))
  (default-to
    { dispute-history: u0, damage-incidents: u0, default-rate: u0, risk-score: u50, last-updated: u0 }
    (map-get? plot-risk-factors { plot-id: plot-id })
  )
)

(define-read-only (get-user-insurance-history (user principal))
  (default-to
    { total-policies: u0, active-policies: u0, total-claims: u0, approved-claims: u0, total-premiums-paid: u0, total-payouts-received: u0 }
    (map-get? user-insurance-history { user: user })
  )
)

(define-read-only (calculate-insurance-quote (coverage-amount uint) (coverage-type (string-ascii 20)) (plot-id (optional uint)))
  (let (
    (risk-score (match plot-id
      some-plot-id (get risk-score (get-plot-risk-factors some-plot-id))
      u50 ;; Default risk score if no plot specified
    ))
    (premium (calculate-premium coverage-amount coverage-type risk-score))
  )
    {
      coverage-amount: coverage-amount,
      coverage-type: coverage-type,
      premium-amount: premium,
      risk-score: risk-score,
      policy-duration: policy-duration-blocks
    }
  )
)

;; Public functions
(define-public (purchase-insurance-policy 
  (coverage-amount uint)
  (coverage-type (string-ascii 20))
  (plot-id (optional uint))
  (lease-id (optional uint)))
  (let (
    (policy-id (var-get next-policy-id))
    (risk-score (match plot-id
      some-plot-id (get risk-score (get-plot-risk-factors some-plot-id))
      u50
    ))
    (premium (calculate-premium coverage-amount coverage-type risk-score))
    (user-history (get-user-insurance-history tx-sender))
  )
    ;; Validate inputs
    (asserts! (validate-coverage-type coverage-type) err-invalid-coverage-type)
    (asserts! (and (>= coverage-amount min-coverage-amount) (<= coverage-amount max-coverage-amount)) err-invalid-amount)
    (asserts! (>= (stx-get-balance tx-sender) premium) err-insufficient-coverage)
    
    ;; Transfer premium to insurance pool
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    
    ;; Create insurance policy
    (map-set insurance-policies
      { policy-id: policy-id }
      {
        policy-holder: tx-sender,
        plot-id: plot-id,
        lease-id: lease-id,
        coverage-type: coverage-type,
        coverage-amount: coverage-amount,
        premium-paid: premium,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height policy-duration-blocks),
        active: true,
        claims-count: u0
      }
    )
    
    ;; Initialize coverage utilization
    (map-set coverage-utilization
      { policy-id: policy-id }
      {
        total-coverage: coverage-amount,
        used-coverage: u0,
        remaining-coverage: coverage-amount
      }
    )
    
    ;; Update user history
    (map-set user-insurance-history
      { user: tx-sender }
      (merge user-history {
        total-policies: (+ (get total-policies user-history) u1),
        active-policies: (+ (get active-policies user-history) u1),
        total-premiums-paid: (+ (get total-premiums-paid user-history) premium)
      })
    )
    
    ;; Update system totals
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) premium))
    (var-set insurance-pool-balance (+ (var-get insurance-pool-balance) premium))
    
    (ok policy-id)
  )
)

(define-public (submit-insurance-claim
  (policy-id uint)
  (claim-type (string-ascii 20))
  (description (string-ascii 300))
  (claimed-amount uint)
  (evidence-hash (optional (buff 32))))
  (let (
    (policy (unwrap! (get-insurance-policy policy-id) err-not-found))
    (claim-id (var-get next-claim-id))
    (coverage-util (unwrap! (map-get? coverage-utilization { policy-id: policy-id }) err-not-found))
  )
    ;; Validate claim
    (asserts! (is-eq tx-sender (get policy-holder policy)) err-unauthorized)
    (asserts! (get active policy) err-policy-expired)
    (asserts! (< stacks-block-height (get end-block policy)) err-policy-expired)
    (asserts! (<= claimed-amount (get remaining-coverage coverage-util)) err-insufficient-coverage)
    (asserts! (> claimed-amount u0) err-invalid-amount)
    
    ;; Create claim record
    (map-set insurance-claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        claim-type: claim-type,
        description: description,
        claimed-amount: claimed-amount,
        evidence-hash: evidence-hash,
        status: "pending",
        submitted-at: stacks-block-height,
        processed-at: none,
        approved-amount: u0
      }
    )
    
    ;; Update policy claims count
    (map-set insurance-policies
      { policy-id: policy-id }
      (merge policy { claims-count: (+ (get claims-count policy) u1) })
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (process-insurance-claim
  (claim-id uint)
  (approved bool)
  (approved-amount uint))
  (let (
    (claim (unwrap! (get-insurance-claim claim-id) err-not-found))
    (policy (unwrap! (get-insurance-policy (get policy-id claim)) err-not-found))
    (coverage-util (unwrap! (map-get? coverage-utilization { policy-id: (get policy-id claim) }) err-not-found))
    (user-history (get-user-insurance-history (get claimant claim)))
  )
    ;; Only contract owner can process claims
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (is-eq (get status claim) "pending") err-claim-exists)
    
    (if approved
      (begin
        ;; Validate approved amount
        (asserts! (<= approved-amount (get claimed-amount claim)) err-invalid-amount)
        (asserts! (<= approved-amount (get remaining-coverage coverage-util)) err-insufficient-coverage)
        
        ;; Pay claim
        (try! (as-contract (stx-transfer? approved-amount tx-sender (get claimant claim))))
        
        ;; Update coverage utilization
        (map-set coverage-utilization
          { policy-id: (get policy-id claim) }
          (merge coverage-util {
            used-coverage: (+ (get used-coverage coverage-util) approved-amount),
            remaining-coverage: (- (get remaining-coverage coverage-util) approved-amount)
          })
        )
        
        ;; Update user history
        (map-set user-insurance-history
          { user: (get claimant claim) }
          (merge user-history {
            approved-claims: (+ (get approved-claims user-history) u1),
            total-payouts-received: (+ (get total-payouts-received user-history) approved-amount)
          })
        )
        
        ;; Update system totals
        (var-set total-claims-paid (+ (var-get total-claims-paid) approved-amount))
        (var-set insurance-pool-balance (- (var-get insurance-pool-balance) approved-amount))
      )
      true ;; Claim rejected, no payout
    )
    
    ;; Update claim status
    (map-set insurance-claims
      { claim-id: claim-id }
      (merge claim {
        status: (if approved "approved" "rejected"),
        processed-at: (some stacks-block-height),
        approved-amount: (if approved approved-amount u0)
      })
    )
    
    ;; Update user total claims
    (map-set user-insurance-history
      { user: (get claimant claim) }
      (merge user-history {
        total-claims: (+ (get total-claims user-history) u1)
      })
    )
    
    (ok approved)
  )
)

(define-public (update-plot-risk-assessment
  (plot-id uint)
  (dispute-incidents uint)
  (damage-incidents uint)
  (default-incidents uint))
  (let (
    (current-risk (get-plot-risk-factors plot-id))
    (total-incidents (+ dispute-incidents damage-incidents default-incidents))
    (new-risk-score (min (+ u20 (* total-incidents u15)) u100))
  )
    ;; Only contract owner can update risk assessments
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    
    (map-set plot-risk-factors
      { plot-id: plot-id }
      {
        dispute-history: dispute-incidents,
        damage-incidents: damage-incidents,
        default-rate: default-incidents,
        risk-score: new-risk-score,
        last-updated: stacks-block-height
      }
    )
    (ok new-risk-score)
  )
)

(define-public (auto-renew-policy (policy-id uint))
  (let (
    (policy (unwrap! (get-insurance-policy policy-id) err-not-found))
    (risk-score (match (get plot-id policy)
      some-plot-id (get risk-score (get-plot-risk-factors some-plot-id))
      u50
    ))
    (new-premium (calculate-premium (get coverage-amount policy) (get coverage-type policy) risk-score))
  )
    ;; Only policy holder can renew
    (asserts! (is-eq tx-sender (get policy-holder policy)) err-unauthorized)
    (asserts! (>= stacks-block-height (- (get end-block policy) u1440)) err-policy-expired) ;; Allow renewal 10 days before expiry
    (asserts! (>= (stx-get-balance tx-sender) new-premium) err-insufficient-coverage)
    
    ;; Transfer renewal premium
    (try! (stx-transfer? new-premium tx-sender (as-contract tx-sender)))
    
    ;; Extend policy
    (map-set insurance-policies
      { policy-id: policy-id }
      (merge policy {
        premium-paid: (+ (get premium-paid policy) new-premium),
        end-block: (+ (get end-block policy) policy-duration-blocks)
      })
    )
    
    ;; Update totals
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) new-premium))
    (var-set insurance-pool-balance (+ (var-get insurance-pool-balance) new-premium))
    
    (ok true)
  )
)

(define-public (cancel-policy (policy-id uint))
  (let (
    (policy (unwrap! (get-insurance-policy policy-id) err-not-found))
    (user-history (get-user-insurance-history tx-sender))
    (remaining-blocks (- (get end-block policy) stacks-block-height))
    (total-duration (- (get end-block policy) (get start-block policy)))
    (refund-rate (/ remaining-blocks total-duration))
    (refund-amount (/ (* (get premium-paid policy) refund-rate) u1))
  )
    ;; Only policy holder can cancel
    (asserts! (is-eq tx-sender (get policy-holder policy)) err-unauthorized)
    (asserts! (get active policy) err-policy-expired)
    (asserts! (is-eq (get claims-count policy) u0) err-claim-exists) ;; No claims filed
    
    ;; Calculate and transfer refund (proportional to remaining time)
    (if (and (> refund-amount u0) (>= (var-get insurance-pool-balance) refund-amount))
      (begin
        (try! (as-contract (stx-transfer? refund-amount tx-sender (get policy-holder policy))))
        (var-set insurance-pool-balance (- (var-get insurance-pool-balance) refund-amount))
      )
      true
    )
    
    ;; Deactivate policy
    (map-set insurance-policies
      { policy-id: policy-id }
      (merge policy { active: false })
    )
    
    ;; Update user history
    (map-set user-insurance-history
      { user: tx-sender }
      (merge user-history {
        active-policies: (- (get active-policies user-history) u1)
      })
    )
    
    (ok refund-amount)
  )
)

;; Helper function for min calculation
(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)

;; Analytics and reporting functions
(define-read-only (get-insurance-pool-status)
  {
    total-premiums-collected: (var-get total-premiums-collected),
    total-claims-paid: (var-get total-claims-paid),
    current-pool-balance: (var-get insurance-pool-balance),
    total-policies-issued: (- (var-get next-policy-id) u1),
    total-claims-submitted: (- (var-get next-claim-id) u1)
  }
)

(define-read-only (get-coverage-utilization (policy-id uint))
  (map-get? coverage-utilization { policy-id: policy-id })
)

(define-read-only (is-policy-active (policy-id uint))
  (match (get-insurance-policy policy-id)
    policy-data
      (and 
        (get active policy-data)
        (< stacks-block-height (get end-block policy-data))
      )
    false
  )
)

(define-read-only (get-insurance-dashboard)
  {
    active-policies: (- (var-get next-policy-id) u1),
    pool-balance: (var-get insurance-pool-balance),
    claims-ratio: (if (> (var-get total-premiums-collected) u0)
      (/ (* (var-get total-claims-paid) u100) (var-get total-premiums-collected))
      u0
    ),
    coverage-types: (list "dispute" "damage" "default" "comprehensive")
  }
)

;; Administrative functions
(define-public (withdraw-excess-reserves (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (> (var-get insurance-pool-balance) (* (var-get total-premiums-collected) u2)) err-insufficient-coverage) ;; Keep 200% reserves
    (asserts! (<= amount (- (var-get insurance-pool-balance) (* (var-get total-premiums-collected) u2))) err-invalid-amount)
    
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set insurance-pool-balance (- (var-get insurance-pool-balance) amount))
    (ok amount)
  )
)

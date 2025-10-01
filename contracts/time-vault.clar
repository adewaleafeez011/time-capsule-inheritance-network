;; time-vault
;; Time Capsule Inheritance Network - Multi-generational digital asset and message storage

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-CAPSULE-LOCKED (err u105))
(define-constant ERR-NOT-RELEASED (err u106))
(define-constant ERR-VERIFICATION-FAILED (err u107))
(define-constant ERR-FUNDING-INSUFFICIENT (err u108))
(define-constant ERR-INVALID-SCHEDULE (err u109))
(define-constant ERR-DESCENDANT-NOT-VERIFIED (err u110))

;; data maps and vars
(define-map time-capsules
  { capsule-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    encrypted-content-hash: (string-ascii 128),
    storage-funding: uint,
    perpetual-fund: uint,
    created-at: uint,
    release-schedule-type: (string-ascii 30),
    release-block-height: (optional uint),
    status: (string-ascii 30)
  }
)

(define-map release-schedules
  { capsule-id: uint }
  {
    release-type: (string-ascii 30),
    target-block-height: (optional uint),
    target-generation: (optional uint),
    target-age: (optional uint),
    event-condition: (optional (string-ascii 100)),
    requires-verification: bool,
    verification-method: (string-ascii 50)
  }
)

(define-map verified-descendants
  { capsule-id: uint, descendant: principal }
  {
    verification-type: (string-ascii 30),
    verification-hash: (string-ascii 128),
    verified-at: uint,
    verifier: principal,
    generation-level: uint,
    relationship-proof: (string-ascii 200)
  }
)

(define-map asset-allocations
  { capsule-id: uint, beneficiary: principal }
  {
    allocation-percentage: uint,
    asset-type: (string-ascii 50),
    asset-amount: uint,
    conditions: (string-ascii 200),
    claimed: bool,
    claimed-at: (optional uint)
  }
)

(define-map family-trees
  { capsule-id: uint }
  {
    root-creator: principal,
    generation-map: (string-ascii 500),
    max-generations: uint,
    family-name: (string-ascii 50),
    created-at: uint
  }
)

(define-map perpetual-storage-funds
  { capsule-id: uint }
  {
    total-funding: uint,
    annual-cost: uint,
    years-funded: uint,
    last-payment: uint,
    auto-renewal: bool,
    funding-source: principal
  }
)

(define-map legacy-messages
  { capsule-id: uint, message-id: uint }
  {
    sender: principal,
    recipient-generation: uint,
    encrypted-message: (string-ascii 1000),
    message-type: (string-ascii 30),
    release-conditions: (string-ascii 200),
    created-at: uint,
    released: bool
  }
)

;; Global counters and vars
(define-data-var next-capsule-id uint u1)
(define-data-var next-message-id uint u1)
(define-data-var total-capsules uint u0)
(define-data-var total-active-capsules uint u0)
(define-data-var contract-balance uint u0)
(define-data-var storage-cost-per-year uint u1000000) ;; 1 STX per year

;; private functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (get-capsule-by-id (capsule-id uint))
  (map-get? time-capsules { capsule-id: capsule-id })
)

(define-private (calculate-storage-cost (years uint))
  (* years (var-get storage-cost-per-year))
)

(define-private (is-release-condition-met (capsule-id uint))
  (match (get-capsule-by-id capsule-id)
    capsule
      (match (map-get? release-schedules { capsule-id: capsule-id })
        schedule
          (if (is-eq (get release-type schedule) "block-height")
            (match (get target-block-height schedule)
              target-block (>= block-height target-block)
              false
            )
            (if (is-eq (get release-type schedule) "immediate")
              true
              false ;; Other release types need custom logic
            )
          )
        false
      )
    false
  )
)

(define-private (update-contract-balance (amount uint) (add bool))
  (if add
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (if (>= (var-get contract-balance) amount)
      (var-set contract-balance (- (var-get contract-balance) amount))
      false
    )
  )
)

(define-private (is-verified-descendant (capsule-id uint) (descendant principal))
  (is-some (map-get? verified-descendants { capsule-id: capsule-id, descendant: descendant }))
)

;; public functions
(define-public (create-time-capsule
    (title (string-ascii 100))
    (description (string-ascii 500))
    (encrypted-content-hash (string-ascii 128))
    (storage-years uint)
    (release-type (string-ascii 30))
    (target-block-height (optional uint))
  )
  (let 
    (
      (capsule-id (var-get next-capsule-id))
      (storage-cost (calculate-storage-cost storage-years))
    )
    (asserts! (> storage-years u0) ERR-INVALID-AMOUNT)
    (asserts! (>= storage-cost u1000000) ERR-FUNDING-INSUFFICIENT) ;; Minimum 1 year
    
    ;; Create the main time capsule record
    (map-set time-capsules
      { capsule-id: capsule-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        encrypted-content-hash: encrypted-content-hash,
        storage-funding: storage-cost,
        perpetual-fund: u0,
        created-at: block-height,
        release-schedule-type: release-type,
        release-block-height: target-block-height,
        status: "active"
      }
    )
    
    ;; Set up release schedule
    (map-set release-schedules
      { capsule-id: capsule-id }
      {
        release-type: release-type,
        target-block-height: target-block-height,
        target-generation: none,
        target-age: none,
        event-condition: none,
        requires-verification: false,
        verification-method: "none"
      }
    )
    
    ;; Initialize family tree
    (map-set family-trees
      { capsule-id: capsule-id }
      {
        root-creator: tx-sender,
        generation-map: "generation-0",
        max-generations: u5, ;; Default 5 generations
        family-name: "Family",
        created-at: block-height
      }
    )
    
    ;; Set up perpetual storage funding
    (map-set perpetual-storage-funds
      { capsule-id: capsule-id }
      {
        total-funding: storage-cost,
        annual-cost: (var-get storage-cost-per-year),
        years-funded: storage-years,
        last-payment: block-height,
        auto-renewal: false,
        funding-source: tx-sender
      }
    )
    
    (var-set next-capsule-id (+ capsule-id u1))
    (var-set total-capsules (+ (var-get total-capsules) u1))
    (var-set total-active-capsules (+ (var-get total-active-capsules) u1))
    (update-contract-balance storage-cost true)
    (ok capsule-id)
  )
)

(define-public (add-legacy-message
    (capsule-id uint)
    (recipient-generation uint)
    (encrypted-message (string-ascii 1000))
    (message-type (string-ascii 30))
    (release-conditions (string-ascii 200))
  )
  (let 
    (
      (message-id (var-get next-message-id))
      (capsule (unwrap! (get-capsule-by-id capsule-id) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get creator capsule) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> recipient-generation u0) ERR-INVALID-AMOUNT)
    
    (map-set legacy-messages
      { capsule-id: capsule-id, message-id: message-id }
      {
        sender: tx-sender,
        recipient-generation: recipient-generation,
        encrypted-message: encrypted-message,
        message-type: message-type,
        release-conditions: release-conditions,
        created-at: block-height,
        released: false
      }
    )
    
    (var-set next-message-id (+ message-id u1))
    (ok message-id)
  )
)

(define-public (verify-descendant
    (capsule-id uint)
    (descendant principal)
    (verification-type (string-ascii 30))
    (verification-hash (string-ascii 128))
    (generation-level uint)
    (relationship-proof (string-ascii 200))
  )
  (let 
    (
      (capsule (unwrap! (get-capsule-by-id capsule-id) ERR-NOT-FOUND))
    )
    (asserts! (or 
      (is-eq (get creator capsule) tx-sender)
      (is-contract-owner)
      (is-verified-descendant capsule-id tx-sender)
    ) ERR-UNAUTHORIZED)
    
    (map-set verified-descendants
      { capsule-id: capsule-id, descendant: descendant }
      {
        verification-type: verification-type,
        verification-hash: verification-hash,
        verified-at: block-height,
        verifier: tx-sender,
        generation-level: generation-level,
        relationship-proof: relationship-proof
      }
    )
    
    (ok true)
  )
)

(define-public (allocate-assets
    (capsule-id uint)
    (beneficiary principal)
    (allocation-percentage uint)
    (asset-type (string-ascii 50))
    (asset-amount uint)
    (conditions (string-ascii 200))
  )
  (let 
    (
      (capsule (unwrap! (get-capsule-by-id capsule-id) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get creator capsule) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (<= allocation-percentage u100) ERR-INVALID-AMOUNT)
    (asserts! (> asset-amount u0) ERR-INVALID-AMOUNT)
    
    (map-set asset-allocations
      { capsule-id: capsule-id, beneficiary: beneficiary }
      {
        allocation-percentage: allocation-percentage,
        asset-type: asset-type,
        asset-amount: asset-amount,
        conditions: conditions,
        claimed: false,
        claimed-at: none
      }
    )
    
    (ok true)
  )
)

(define-public (release-time-capsule (capsule-id uint))
  (let 
    (
      (capsule (unwrap! (get-capsule-by-id capsule-id) ERR-NOT-FOUND))
    )
    (asserts! (is-release-condition-met capsule-id) ERR-NOT-RELEASED)
    (asserts! (is-eq (get status capsule) "active") ERR-CAPSULE-LOCKED)
    
    ;; Update capsule status to released
    (map-set time-capsules
      { capsule-id: capsule-id }
      (merge capsule { status: "released" })
    )
    
    (var-set total-active-capsules (- (var-get total-active-capsules) u1))
    (ok true)
  )
)

(define-public (claim-inheritance
    (capsule-id uint)
  )
  (let 
    (
      (capsule (unwrap! (get-capsule-by-id capsule-id) ERR-NOT-FOUND))
      (allocation (unwrap! 
        (map-get? asset-allocations { capsule-id: capsule-id, beneficiary: tx-sender })
        ERR-NOT-FOUND
      ))
    )
    (asserts! (is-eq (get status capsule) "released") ERR-NOT-RELEASED)
    (asserts! (is-verified-descendant capsule-id tx-sender) ERR-DESCENDANT-NOT-VERIFIED)
    (asserts! (not (get claimed allocation)) ERR-ALREADY-EXISTS)
    
    ;; Mark allocation as claimed
    (map-set asset-allocations
      { capsule-id: capsule-id, beneficiary: tx-sender }
      (merge allocation {
        claimed: true,
        claimed-at: (some block-height)
      })
    )
    
    (ok (get asset-amount allocation))
  )
)

(define-public (extend-storage-funding
    (capsule-id uint)
    (additional-years uint)
    (funding-amount uint)
  )
  (let 
    (
      (capsule (unwrap! (get-capsule-by-id capsule-id) ERR-NOT-FOUND))
      (storage-fund (unwrap! 
        (map-get? perpetual-storage-funds { capsule-id: capsule-id })
        ERR-NOT-FOUND
      ))
      (required-funding (calculate-storage-cost additional-years))
    )
    (asserts! (>= funding-amount required-funding) ERR-FUNDING-INSUFFICIENT)
    (asserts! (or 
      (is-eq (get creator capsule) tx-sender)
      (is-verified-descendant capsule-id tx-sender)
    ) ERR-UNAUTHORIZED)
    
    ;; Update storage funding
    (map-set perpetual-storage-funds
      { capsule-id: capsule-id }
      (merge storage-fund {
        total-funding: (+ (get total-funding storage-fund) funding-amount),
        years-funded: (+ (get years-funded storage-fund) additional-years),
        last-payment: block-height
      })
    )
    
    (update-contract-balance funding-amount true)
    (ok additional-years)
  )
)

(define-public (update-release-schedule
    (capsule-id uint)
    (new-release-type (string-ascii 30))
    (new-target-block-height (optional uint))
    (target-generation (optional uint))
    (requires-verification bool)
  )
  (let 
    (
      (capsule (unwrap! (get-capsule-by-id capsule-id) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get creator capsule) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status capsule) "active") ERR-CAPSULE-LOCKED)
    
    (map-set release-schedules
      { capsule-id: capsule-id }
      {
        release-type: new-release-type,
        target-block-height: new-target-block-height,
        target-generation: target-generation,
        target-age: none,
        event-condition: none,
        requires-verification: requires-verification,
        verification-method: "genetic"
      }
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-capsule-details (capsule-id uint))
  (map-get? time-capsules { capsule-id: capsule-id })
)

(define-read-only (get-release-schedule (capsule-id uint))
  (map-get? release-schedules { capsule-id: capsule-id })
)

(define-read-only (get-descendant-verification (capsule-id uint) (descendant principal))
  (map-get? verified-descendants { capsule-id: capsule-id, descendant: descendant })
)

(define-read-only (get-asset-allocation (capsule-id uint) (beneficiary principal))
  (map-get? asset-allocations { capsule-id: capsule-id, beneficiary: beneficiary })
)

(define-read-only (get-family-tree (capsule-id uint))
  (map-get? family-trees { capsule-id: capsule-id })
)

(define-read-only (get-storage-funding (capsule-id uint))
  (map-get? perpetual-storage-funds { capsule-id: capsule-id })
)

(define-read-only (get-legacy-message (capsule-id uint) (message-id uint))
  (map-get? legacy-messages { capsule-id: capsule-id, message-id: message-id })
)

(define-read-only (get-contract-stats)
  {
    total-capsules: (var-get total-capsules),
    total-active-capsules: (var-get total-active-capsules),
    contract-balance: (var-get contract-balance),
    next-capsule-id: (var-get next-capsule-id),
    storage-cost-per-year: (var-get storage-cost-per-year)
  }
)

(define-read-only (is-capsule-released (capsule-id uint))
  (match (get-capsule-by-id capsule-id)
    capsule (is-eq (get status capsule) "released")
    false
  )
)

(define-read-only (can-claim-inheritance (capsule-id uint) (claimant principal))
  (and
    (is-capsule-released capsule-id)
    (is-verified-descendant capsule-id claimant)
    (is-some (map-get? asset-allocations { capsule-id: capsule-id, beneficiary: claimant }))
  )
)

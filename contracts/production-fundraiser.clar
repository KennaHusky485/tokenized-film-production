;; title: production-fundraiser
;; version: 1.0.0
;; summary: A tokenized film production crowdfunding platform
;; description: Manages fundraising campaigns, investor tiers, perks, milestones,
;;              and revenue sharing for decentralized film production.

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-campaign-closed (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-goal-not-met (err u106))

;; Campaign statuses
(define-constant status-active u1)
(define-constant status-funded u2)
(define-constant status-production u3)
(define-constant status-completed u4)
(define-constant status-cancelled u5)

;; data vars
(define-data-var campaign-count uint u0)
(define-data-var investment-count uint u0)

;; data maps

;; Film production campaigns
(define-map campaigns
  uint
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    total-raised: uint,
    deadline: uint,
    created-at: uint,
    status: uint,
    revenue-share-pool: uint,
    total-investors: uint
  }
)

;; Investor tiers
(define-map campaign-tiers
  { campaign-id: uint, tier-level: uint }
  {
    name: (string-ascii 50),
    min-investment: uint,
    perks: (string-ascii 300),
    revenue-share-percent: uint,
    max-backers: uint,
    current-backers: uint
  }
)

;; Investments
(define-map investments
  uint
  {
    campaign-id: uint,
    investor: principal,
    amount: uint,
    tier-level: uint,
    invested-at: uint,
    revenue-claimed: uint
  }
)

;; Investor campaign index
(define-map investor-investments
  { investor: principal, index: uint }
  uint
)

;; Production milestones
(define-map milestones
  { campaign-id: uint, milestone-id: uint }
  {
    description: (string-ascii 200),
    target-date: uint,
    completed: bool,
    completed-at: uint,
    funds-released: uint
  }
)

;; Campaign updates
(define-map updates
  { campaign-id: uint, update-id: uint }
  {
    title: (string-ascii 100),
    content: (string-ascii 500),
    posted-at: uint,
    posted-by: principal
  }
)

;; Investor stats
(define-map investor-stats
  principal
  {
    total-invested: uint,
    total-campaigns: uint,
    total-revenue-claimed: uint
  }
)

;; public functions

;; Create fundraising campaign
(define-public (create-campaign
    (title (string-ascii 100))
    (description (string-ascii 500))
    (funding-goal uint)
    (duration-days uint)
  )
  (let
    (
      (creator tx-sender)
      (campaign-id (var-get campaign-count))
      (current-time stacks-block-height)
      (deadline (+ current-time (* duration-days u144)))
    )
    (asserts! (> (len title) u0) err-invalid-data)
    (asserts! (> funding-goal u0) err-invalid-data)
    
    (map-set campaigns campaign-id {
      creator: creator,
      title: title,
      description: description,
      funding-goal: funding-goal,
      total-raised: u0,
      deadline: deadline,
      created-at: current-time,
      status: status-active,
      revenue-share-pool: u0,
      total-investors: u0
    })
    
    (var-set campaign-count (+ campaign-id u1))
    (ok campaign-id)
  )
)

;; Create investor tier
(define-public (create-tier
    (campaign-id uint)
    (tier-level uint)
    (name (string-ascii 50))
    (min-investment uint)
    (perks (string-ascii 300))
    (revenue-share uint)
    (max-backers uint)
  )
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
    )
    (asserts! (is-eq (get creator campaign) tx-sender) err-unauthorized)
    (asserts! (> min-investment u0) err-invalid-data)
    
    (map-set campaign-tiers { campaign-id: campaign-id, tier-level: tier-level } {
      name: name,
      min-investment: min-investment,
      perks: perks,
      revenue-share-percent: revenue-share,
      max-backers: max-backers,
      current-backers: u0
    })
    
    (ok true)
  )
)

;; Invest in campaign
(define-public (invest (campaign-id uint) (tier-level uint) (amount uint))
  (let
    (
      (investor tx-sender)
      (investment-id (var-get investment-count))
      (current-time stacks-block-height)
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
      (tier (unwrap! (map-get? campaign-tiers { campaign-id: campaign-id, tier-level: tier-level })
                     err-not-found))
      (investor-investment-count (default-to u0 
        (get total-campaigns (map-get? investor-stats investor))))
    )
    (asserts! (is-eq (get status campaign) status-active) err-campaign-closed)
    (asserts! (>= amount (get min-investment tier)) err-insufficient-funds)
    (asserts! (< (get current-backers tier) (get max-backers tier)) err-campaign-closed)
    
    (map-set investments investment-id {
      campaign-id: campaign-id,
      investor: investor,
      amount: amount,
      tier-level: tier-level,
      invested-at: current-time,
      revenue-claimed: u0
    })
    
    (map-set investor-investments { investor: investor, index: investor-investment-count } investment-id)
    
    (map-set campaigns campaign-id (merge campaign {
      total-raised: (+ (get total-raised campaign) amount),
      total-investors: (+ (get total-investors campaign) u1)
    }))
    
    (map-set campaign-tiers { campaign-id: campaign-id, tier-level: tier-level }
             (merge tier { current-backers: (+ (get current-backers tier) u1) }))
    
    (update-investor-stats investor amount)
    
    (var-set investment-count (+ investment-id u1))
    (ok investment-id)
  )
)

;; Complete milestone
(define-public (complete-milestone (campaign-id uint) (milestone-id uint) (funds-released uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
      (current-time stacks-block-height)
    )
    (asserts! (is-eq (get creator campaign) tx-sender) err-unauthorized)
    
    (map-set milestones { campaign-id: campaign-id, milestone-id: milestone-id } {
      description: "",
      target-date: u0,
      completed: true,
      completed-at: current-time,
      funds-released: funds-released
    })
    
    (ok true)
  )
)

;; Post campaign update
(define-public (post-update
    (campaign-id uint)
    (update-id uint)
    (title (string-ascii 100))
    (content (string-ascii 500))
  )
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
      (current-time stacks-block-height)
    )
    (asserts! (is-eq (get creator campaign) tx-sender) err-unauthorized)
    
    (map-set updates { campaign-id: campaign-id, update-id: update-id } {
      title: title,
      content: content,
      posted-at: current-time,
      posted-by: tx-sender
    })
    
    (ok true)
  )
)

;; Finalize campaign
(define-public (finalize-campaign (campaign-id uint))
  (let
    (
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
      (current-time stacks-block-height)
    )
    (asserts! (is-eq (get creator campaign) tx-sender) err-unauthorized)
    (asserts! (>= (get total-raised campaign) (get funding-goal campaign)) err-goal-not-met)
    
    (map-set campaigns campaign-id (merge campaign { status: status-funded }))
    (ok true)
  )
)

;; read only functions

(define-read-only (get-campaign (campaign-id uint))
  (ok (map-get? campaigns campaign-id))
)

(define-read-only (get-tier (campaign-id uint) (tier-level uint))
  (ok (map-get? campaign-tiers { campaign-id: campaign-id, tier-level: tier-level }))
)

(define-read-only (get-investment (investment-id uint))
  (ok (map-get? investments investment-id))
)

(define-read-only (get-investor-investment (investor principal) (index uint))
  (let
    (
      (investment-id (map-get? investor-investments { investor: investor, index: index }))
    )
    (match investment-id
      id (ok (map-get? investments id))
      (ok none)
    )
  )
)

(define-read-only (get-milestone (campaign-id uint) (milestone-id uint))
  (ok (map-get? milestones { campaign-id: campaign-id, milestone-id: milestone-id }))
)

(define-read-only (get-update (campaign-id uint) (update-id uint))
  (ok (map-get? updates { campaign-id: campaign-id, update-id: update-id }))
)

(define-read-only (get-investor-stats (investor principal))
  (ok (map-get? investor-stats investor))
)

(define-read-only (get-total-campaigns)
  (ok (var-get campaign-count))
)

(define-read-only (get-total-investments)
  (ok (var-get investment-count))
)

;; private functions

(define-private (update-investor-stats (investor principal) (amount uint))
  (match (map-get? investor-stats investor)
    stats
    (begin
      (map-set investor-stats investor (merge stats {
        total-invested: (+ (get total-invested stats) amount),
        total-campaigns: (+ (get total-campaigns stats) u1)
      }))
      true
    )
    (begin
      (map-set investor-stats investor {
        total-invested: amount,
        total-campaigns: u1,
        total-revenue-claimed: u0
      })
      true
    )
  )
)

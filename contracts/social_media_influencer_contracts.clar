;; title: social_media_influencer_contracts
;; version: 1.0.0
;; summary: Smart contract for Social Media Influencer Contracts

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-CONTRACT (err u400))
(define-constant ERR-CONTRACT-EXPIRED (err u402))
(define-constant ERR-INSUFFICIENT-BALANCE (err u403))
(define-constant ERR-ALREADY-EXISTS (err u409))

(define-data-var contract-counter uint u0)
(define-data-var total-volume uint u0)

(define-map influencers
  { influencer: principal }
  {
    name: (string-ascii 256),
    bio: (string-ascii 1024),
    followers: uint,
    rating: uint,
    total-earnings: uint,
    created-at: uint,
    verified: bool
  }
)

(define-map campaigns
  { campaign-id: uint }
  {
    brand: principal,
    influencer: principal,
    title: (string-ascii 256),
    description: (string-ascii 1024),
    budget: uint,
    deliverables: (string-ascii 512),
    status: (string-ascii 20),
    start-block: uint,
    end-block: uint,
    created-at: uint,
    amount-paid: uint
  }
)

(define-map campaign-milestones
  { campaign-id: uint, milestone-index: uint }
  {
    description: (string-ascii 256),
    target-metric: uint,
    reward: uint,
    completed: bool,
    completed-at: uint
  }
)

(define-map influencer-stats
  { influencer: principal, campaign-id: uint }
  {
    impressions: uint,
    engagements: uint,
    conversions: uint,
    content-posted: uint,
    performance-score: uint
  }
)

(define-map escrow-accounts
  { campaign-id: uint }
  {
    amount: uint,
    released: bool,
    release-block: uint
  }
)

(define-read-only (get-influencer (influencer principal))
  (map-get? influencers { influencer: influencer })
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-campaign-milestone (campaign-id uint) (milestone-index uint))
  (map-get? campaign-milestones { campaign-id: campaign-id, milestone-index: milestone-index })
)

(define-read-only (get-influencer-stats (influencer principal) (campaign-id uint))
  (map-get? influencer-stats { influencer: influencer, campaign-id: campaign-id })
)

(define-read-only (get-contract-counter)
  (var-get contract-counter)
)

(define-read-only (get-total-volume)
  (var-get total-volume)
)

(define-public (register-influencer (name (string-ascii 256)) (bio (string-ascii 1024)) (followers uint))
  (let ((existing (map-get? influencers { influencer: tx-sender })))
    (if (is-some existing)
      ERR-ALREADY-EXISTS
      (begin
        (map-set influencers
          { influencer: tx-sender }
          {
            name: name,
            bio: bio,
            followers: followers,
            rating: u0,
            total-earnings: u0,
            created-at: block-height,
            verified: false
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (update-influencer-stats (influencer principal) (campaign-id uint) (impressions uint) (engagements uint) (conversions uint))
  (let ((influencer-data (map-get? influencers { influencer: influencer })))
    (if (is-none influencer-data)
      ERR-NOT-FOUND
      (begin
        (map-set influencer-stats
          { influencer: influencer, campaign-id: campaign-id }
          {
            impressions: impressions,
            engagements: engagements,
            conversions: conversions,
            content-posted: u0,
            performance-score: (+ engagements conversions)
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (create-campaign (influencer principal) (title (string-ascii 256)) (description (string-ascii 1024)) (budget uint) (deliverables (string-ascii 512)) (duration-blocks uint))
  (let ((campaign-id (+ (var-get contract-counter) u1)) (current-block block-height))
    (if (is-none (map-get? influencers { influencer: influencer }))
      ERR-NOT-FOUND
      (begin
        (map-set campaigns
          { campaign-id: campaign-id }
          {
            brand: tx-sender,
            influencer: influencer,
            title: title,
            description: description,
            budget: budget,
            deliverables: deliverables,
            status: "active",
            start-block: current-block,
            end-block: (+ current-block duration-blocks),
            created-at: current-block,
            amount-paid: u0
          }
        )
        (map-set escrow-accounts
          { campaign-id: campaign-id }
          {
            amount: budget,
            released: false,
            release-block: (+ current-block duration-blocks)
          }
        )
        (var-set contract-counter campaign-id)
        (var-set total-volume (+ (var-get total-volume) budget))
        (ok campaign-id)
      )
    )
  )
)

(define-public (add-milestone (campaign-id uint) (milestone-index uint) (description (string-ascii 256)) (target-metric uint) (reward uint))
  (let ((campaign (map-get? campaigns { campaign-id: campaign-id })))
    (if (is-none campaign)
      ERR-NOT-FOUND
      (if (not (is-eq tx-sender (get brand (unwrap! campaign ERR-NOT-FOUND))))
        ERR-UNAUTHORIZED
        (begin
          (map-set campaign-milestones
            { campaign-id: campaign-id, milestone-index: milestone-index }
            {
              description: description,
              target-metric: target-metric,
              reward: reward,
              completed: false,
              completed-at: u0
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (mark-milestone-complete (campaign-id uint) (milestone-index uint))
  (let ((campaign (map-get? campaigns { campaign-id: campaign-id })) (milestone (map-get? campaign-milestones { campaign-id: campaign-id, milestone-index: milestone-index })))
    (if (or (is-none campaign) (is-none milestone))
      ERR-NOT-FOUND
      (if (not (is-eq tx-sender (get influencer (unwrap! campaign ERR-NOT-FOUND))))
        ERR-UNAUTHORIZED
        (begin
          (map-set campaign-milestones
            { campaign-id: campaign-id, milestone-index: milestone-index }
            (merge (unwrap! milestone ERR-NOT-FOUND) { completed: true, completed-at: block-height })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (release-escrow-payment (campaign-id uint))
  (let (
    (campaign (map-get? campaigns { campaign-id: campaign-id }))
    (escrow (map-get? escrow-accounts { campaign-id: campaign-id }))
    (current-block block-height)
  )
    (if (or (is-none campaign) (is-none escrow))
      ERR-NOT-FOUND
      (let (
        (campaign-data (unwrap! campaign ERR-NOT-FOUND))
        (escrow-data (unwrap! escrow ERR-NOT-FOUND))
      )
        (if (not (is-eq tx-sender (get brand campaign-data)))
          ERR-UNAUTHORIZED
          (if (get released escrow-data)
            ERR-INVALID-CONTRACT
            (begin
              (map-set escrow-accounts
                { campaign-id: campaign-id }
                (merge escrow-data { released: true, release-block: current-block })
              )
              (map-set campaigns
                { campaign-id: campaign-id }
                (merge campaign-data { status: "completed", amount-paid: (get amount escrow-data) })
              )
              (map-set influencers
                { influencer: (get influencer campaign-data) }
                (merge (unwrap! (map-get? influencers { influencer: (get influencer campaign-data) }) ERR-NOT-FOUND)
                  { total-earnings: (+ (get total-earnings (unwrap! (map-get? influencers { influencer: (get influencer campaign-data) }) ERR-NOT-FOUND)) (get amount escrow-data)) }
                )
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

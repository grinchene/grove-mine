;; Grove Mine - Living Collectibles Platform
;; A decentralized creator economy platform with dynamic NFTs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-creativity (err u104))
(define-constant err-invalid-input (err u105))
(define-constant err-transfer-failed (err u106))

;; Data Variables
(define-data-var last-nft-id uint u0)
(define-data-var last-grove-id uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points

;; Data Maps

;; Grove (themed creator spaces)
(define-map groves
    { grove-id: uint }
    {
        creator: principal,
        name: (string-ascii 64),
        description: (string-utf8 256),
        total-collectibles: uint,
        active: bool
    }
)

;; Living Collectibles (Dynamic NFTs)
(define-map collectibles
    { nft-id: uint }
    {
        owner: principal,
        creator: principal,
        grove-id: uint,
        uri: (string-ascii 256),
        evolution-stage: uint,
        engagement-score: uint,
        last-evolved: uint,
        royalty-percentage: uint, ;; in basis points (e.g., 1000 = 10%)
        minted-at: uint
    }
)

;; Creator Proof of Creativity tracking
(define-map creator-metrics
    { creator: principal }
    {
        creativity-score: uint,
        total-output: uint,
        last-contribution: uint,
        active-groves: uint,
        penalty-count: uint
    }
)

;; Engagement tracking for adaptive royalties
(define-map collectible-engagement
    { nft-id: uint }
    {
        total-transfers: uint,
        unique-owners: uint,
        community-interactions: uint,
        last-sale-price: uint
    }
)

;; Multi-creator revenue splits
(define-map collaborative-splits
    { nft-id: uint, creator: principal }
    {
        split-percentage: uint
    }
)

;; NFT ownership
(define-map nft-owners
    { nft-id: uint }
    { owner: principal }
)

;; Read-only functions

(define-read-only (get-last-nft-id)
    (ok (var-get last-nft-id))
)

(define-read-only (get-last-grove-id)
    (ok (var-get last-grove-id))
)

(define-read-only (get-grove (grove-id uint))
    (ok (map-get? groves { grove-id: grove-id }))
)

(define-read-only (get-collectible (nft-id uint))
    (ok (map-get? collectibles { nft-id: nft-id }))
)

(define-read-only (get-nft-owner (nft-id uint))
    (ok (map-get? nft-owners { nft-id: nft-id }))
)

(define-read-only (get-creator-metrics (creator principal))
    (ok (map-get? creator-metrics { creator: creator }))
)

(define-read-only (get-collectible-engagement (nft-id uint))
    (ok (map-get? collectible-engagement { nft-id: nft-id }))
)

(define-read-only (get-collaborative-split (nft-id uint) (creator principal))
    (ok (map-get? collaborative-splits { nft-id: nft-id, creator: creator }))
)

;; Calculate adaptive royalty based on engagement
(define-read-only (calculate-adaptive-royalty (nft-id uint))
    (let (
        (collectible (unwrap! (map-get? collectibles { nft-id: nft-id }) (err err-not-found)))
        (engagement (default-to 
            { total-transfers: u0, unique-owners: u0, community-interactions: u0, last-sale-price: u0 }
            (map-get? collectible-engagement { nft-id: nft-id })))
        (base-royalty (get royalty-percentage collectible))
        (transfer-bonus (/ (* (get total-transfers engagement) u10) u100))
        (engagement-bonus (/ (* (get community-interactions engagement) u5) u100))
    )
        (ok (+ base-royalty (+ transfer-bonus engagement-bonus)))
    )
)

;; Public functions

;; Create a new Grove
(define-public (create-grove (name (string-ascii 64)) (description (string-utf8 256)))
    (let (
        (new-grove-id (+ (var-get last-grove-id) u1))
    )
        (map-set groves
            { grove-id: new-grove-id }
            {
                creator: tx-sender,
                name: name,
                description: description,
                total-collectibles: u0,
                active: true
            }
        )
        (map-set creator-metrics
            { creator: tx-sender }
            (merge 
                (default-to 
                    { creativity-score: u0, total-output: u0, last-contribution: u0, active-groves: u0, penalty-count: u0 }
                    (map-get? creator-metrics { creator: tx-sender }))
                { active-groves: (+ (default-to u0 (get active-groves (map-get? creator-metrics { creator: tx-sender }))) u1) }
            )
        )
        (var-set last-grove-id new-grove-id)
        (ok new-grove-id)
    )
)

;; Mint a Living Collectible
(define-public (mint-collectible 
    (grove-id uint) 
    (uri (string-ascii 256)) 
    (royalty-percentage uint))
    (let (
        (new-nft-id (+ (var-get last-nft-id) u1))
        (grove (unwrap! (map-get? groves { grove-id: grove-id }) err-not-found))
        (creator-data (default-to 
            { creativity-score: u0, total-output: u0, last-contribution: u0, active-groves: u0, penalty-count: u0 }
            (map-get? creator-metrics { creator: tx-sender })))
    )
        ;; Verify creator has sufficient creativity score (Proof of Creativity)
        (asserts! (>= (get creativity-score creator-data) u10) err-insufficient-creativity)
        (asserts! (is-eq (get creator grove) tx-sender) err-unauthorized)
        (asserts! (get active grove) err-unauthorized)
        (asserts! (<= royalty-percentage u2000) err-invalid-input) ;; Max 20% royalty
        
        ;; Create collectible
        (map-set collectibles
            { nft-id: new-nft-id }
            {
                owner: tx-sender,
                creator: tx-sender,
                grove-id: grove-id,
                uri: uri,
                evolution-stage: u1,
                engagement-score: u0,
                last-evolved: block-height,
                royalty-percentage: royalty-percentage,
                minted-at: block-height
            }
        )
        
        (map-set nft-owners
            { nft-id: new-nft-id }
            { owner: tx-sender }
        )
        
        (map-set collectible-engagement
            { nft-id: new-nft-id }
            { total-transfers: u0, unique-owners: u1, community-interactions: u0, last-sale-price: u0 }
        )
        
        ;; Update grove
        (map-set groves
            { grove-id: grove-id }
            (merge grove { total-collectibles: (+ (get total-collectibles grove) u1) })
        )
        
        ;; Update creator metrics
        (map-set creator-metrics
            { creator: tx-sender }
            (merge creator-data {
                total-output: (+ (get total-output creator-data) u1),
                last-contribution: block-height
            })
        )
        
        (var-set last-nft-id new-nft-id)
        (ok new-nft-id)
    )
)

;; Transfer collectible with royalty payment
(define-public (transfer-collectible (nft-id uint) (recipient principal) (price uint))
    (let (
        (collectible (unwrap! (map-get? collectibles { nft-id: nft-id }) err-not-found))
        (current-owner (unwrap! (map-get? nft-owners { nft-id: nft-id }) err-not-found))
        (adaptive-royalty (unwrap! (calculate-adaptive-royalty nft-id) err-not-found))
        (royalty-amount (/ (* price adaptive-royalty) u10000))
        (platform-fee (/ (* price (var-get platform-fee-percentage)) u10000))
        (seller-amount (- (- price royalty-amount) platform-fee))
        (engagement (unwrap! (map-get? collectible-engagement { nft-id: nft-id }) err-not-found))
    )
        (asserts! (is-eq (get owner current-owner) tx-sender) err-unauthorized)
        
        ;; Transfer payment to creator (royalty)
        (try! (stx-transfer? royalty-amount tx-sender (get creator collectible)))
        
        ;; Transfer platform fee
        (try! (stx-transfer? platform-fee tx-sender contract-owner))
        
        ;; Transfer remaining to seller
        (try! (stx-transfer? seller-amount tx-sender (get owner current-owner)))
        
        ;; Update ownership
        (map-set nft-owners
            { nft-id: nft-id }
            { owner: recipient }
        )
        
        (map-set collectibles
            { nft-id: nft-id }
            (merge collectible { owner: recipient })
        )
        
        ;; Update engagement metrics
        (map-set collectible-engagement
            { nft-id: nft-id }
            (merge engagement {
                total-transfers: (+ (get total-transfers engagement) u1),
                unique-owners: (+ (get unique-owners engagement) u1),
                last-sale-price: price
            })
        )
        
        (ok true)
    )
)

;; Evolve collectible based on engagement milestones
(define-public (evolve-collectible (nft-id uint) (new-uri (string-ascii 256)))
    (let (
        (collectible (unwrap! (map-get? collectibles { nft-id: nft-id }) err-not-found))
        (engagement (unwrap! (map-get? collectible-engagement { nft-id: nft-id }) err-not-found))
    )
        (asserts! (is-eq (get creator collectible) tx-sender) err-unauthorized)
        ;; Require minimum engagement for evolution
        (asserts! (>= (get engagement-score collectible) (* (get evolution-stage collectible) u100)) err-insufficient-creativity)
        
        (map-set collectibles
            { nft-id: nft-id }
            (merge collectible {
                uri: new-uri,
                evolution-stage: (+ (get evolution-stage collectible) u1),
                last-evolved: block-height
            })
        )
        
        (ok true)
    )
)

;; Add creativity score (Proof of Creativity reward)
(define-public (add-creativity-score (creator principal) (score-increase uint))
    (let (
        (creator-data (default-to 
            { creativity-score: u0, total-output: u0, last-contribution: u0, active-groves: u0, penalty-count: u0 }
            (map-get? creator-metrics { creator: creator })))
    )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set creator-metrics
            { creator: creator }
            (merge creator-data {
                creativity-score: (+ (get creativity-score creator-data) score-increase)
            })
        )
        
        (ok true)
    )
)

;; Increase engagement score for community interaction
(define-public (increase-engagement (nft-id uint) (interaction-count uint))
    (let (
        (collectible (unwrap! (map-get? collectibles { nft-id: nft-id }) err-not-found))
        (engagement (unwrap! (map-get? collectible-engagement { nft-id: nft-id }) err-not-found))
    )
        (map-set collectibles
            { nft-id: nft-id }
            (merge collectible {
                engagement-score: (+ (get engagement-score collectible) interaction-count)
            })
        )
        
        (map-set collectible-engagement
            { nft-id: nft-id }
            (merge engagement {
                community-interactions: (+ (get community-interactions engagement) interaction-count)
            })
        )
        
        (ok true)
    )
)

;; Admin: Update platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-input) ;; Max 10%
        (var-set platform-fee-percentage new-fee)
        (ok true)
    )
)
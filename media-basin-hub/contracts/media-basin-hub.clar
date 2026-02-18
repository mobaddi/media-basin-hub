;; Media Basin Hub - Resonance Contract
;; Clarity Version: 2
;; Epoch: 2.1
;;
;; A decentralized music streaming platform contract that handles:
;;   - Song minting as fractional ownership tokens (NFTs + fungible shares)
;;   - Royalty distribution to artists and shareholders
;;   - Proof-of-listen staking and listener rewards
;;   - Subscription tiers
;;   - Collaborative royalty splits (royalty trees)

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-PARAM (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-ZERO-SHARES (err u106))
(define-constant ERR-SHARE-OVERFLOW (err u107))

;; Basis points denominator (10000 = 100%)
(define-constant BASIS-POINTS u10000)

;; Minimum stake required to submit a listen proof
(define-constant MIN-LISTEN-STAKE u1000000) ;; 1 STX in micro-STX

;; Platform fee in basis points (250 = 2.5%)
(define-constant PLATFORM-FEE-BPS u250)

;; Subscription tier prices in micro-STX per month
(define-constant TIER-FREE-PRICE u0)
(define-constant TIER-STANDARD-PRICE u5000000)   ;; 5 STX
(define-constant TIER-PREMIUM-PRICE u15000000)   ;; 15 STX

;; ============================================================
;; DATA VARS
;; ============================================================

(define-data-var next-song-id uint u1)
(define-data-var platform-balance uint u0)

;; ============================================================
;; FUNGIBLE & NON-FUNGIBLE TOKENS
;; ============================================================

;; Each unique song is an NFT
(define-non-fungible-token song-nft uint)

;; Platform utility token used for staking and rewards
(define-fungible-token resonance-token)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Core song metadata and ownership info
(define-map songs
  uint  ;; song-id
  {
    artist: principal,
    title: (string-ascii 128),
    audio-hash: (buff 32),       ;; SHA-256 hash of the audio file
    metadata-hash: (buff 32),    ;; SHA-256 hash of off-chain metadata
    total-shares: uint,          ;; total fractional ownership shares minted
    available-shares: uint,      ;; shares available for purchase
    share-price: uint,           ;; price per share in micro-STX
    royalty-pool: uint,          ;; accumulated royalties (micro-STX)
    stream-count: uint,
    is-active: bool
  }
)

;; Tracks how many ownership shares each principal holds per song
(define-map song-shares
  { song-id: uint, holder: principal }
  uint
)

;; Royalty splits for collaborative works
;; Each collaborator entry maps to a basis-points share of artist royalties
(define-map royalty-tree
  { song-id: uint, collaborator: principal }
  uint  ;; basis points of artist's royalty cut
)

;; List of collaborators per song (stored as a sequential index map)
(define-map royalty-tree-collaborators
  { song-id: uint, index: uint }
  principal
)

(define-map royalty-tree-size
  uint  ;; song-id
  uint  ;; number of collaborators
)

;; Listener staking: tracks staked tokens for proof-of-listen
(define-map listener-stakes
  principal
  uint  ;; staked resonance-token amount
)

;; Subscription registry
(define-map subscriptions
  principal
  {
    tier: uint,          ;; 0=free, 1=standard, 2=premium
    expires-at: uint     ;; block height when subscription expires
  }
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-song (song-id uint))
  (map-get? songs song-id)
)

(define-read-only (get-shares (song-id uint) (holder principal))
  (default-to u0 (map-get? song-shares { song-id: song-id, holder: holder }))
)

(define-read-only (get-subscription (user principal))
  (map-get? subscriptions user)
)

(define-read-only (get-listener-stake (listener principal))
  (default-to u0 (map-get? listener-stakes listener))
)

(define-read-only (get-royalty-split (song-id uint) (collaborator principal))
  (default-to u0 (map-get? royalty-tree { song-id: song-id, collaborator: collaborator }))
)

(define-read-only (get-platform-balance)
  (var-get platform-balance)
)

(define-read-only (is-subscription-active (user principal))
  (match (map-get? subscriptions user)
    sub (>= (get expires-at sub) block-height)
    false
  )
)

;; Calculates pending royalties for a shareholder
(define-read-only (get-pending-royalties (song-id uint) (holder principal))
  (match (map-get? songs song-id)
    song
      (let (
        (holder-shares (get-shares song-id holder))
        (total-shares (get total-shares song))
        (royalty-pool (get royalty-pool song))
      )
        (if (> total-shares u0)
          (/ (* royalty-pool holder-shares) total-shares)
          u0
        )
      )
    u0
  )
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (deduct-platform-fee (amount uint))
  (let (
    (fee (/ (* amount PLATFORM-FEE-BPS) BASIS-POINTS))
    (net (- amount fee))
  )
    (var-set platform-balance (+ (var-get platform-balance) fee))
    net
  )
)

;; ============================================================
;; SONG MINTING
;; ============================================================

;; Mint a new song NFT with fractional ownership shares
(define-public (mint-song
    (title (string-ascii 128))
    (audio-hash (buff 32))
    (metadata-hash (buff 32))
    (total-shares uint)
    (share-price uint))
  (let (
    (song-id (var-get next-song-id))
  )
    (asserts! (> total-shares u0) ERR-ZERO-SHARES)
    (asserts! (> share-price u0) ERR-INVALID-PARAM)

    ;; Mint the NFT to the artist
    (try! (nft-mint? song-nft song-id tx-sender))

    ;; Store song data
    (map-set songs song-id {
      artist: tx-sender,
      title: title,
      audio-hash: audio-hash,
      metadata-hash: metadata-hash,
      total-shares: total-shares,
      available-shares: total-shares,
      share-price: share-price,
      royalty-pool: u0,
      stream-count: u0,
      is-active: true
    })

    ;; Artist initially holds all shares
    (map-set song-shares { song-id: song-id, holder: tx-sender } total-shares)

    ;; Advance the ID counter
    (var-set next-song-id (+ song-id u1))

    (ok song-id)
  )
)

;; ============================================================
;; ROYALTY TREE MANAGEMENT
;; ============================================================

;; Artist adds a collaborator and their royalty share (in basis points)
;; All collaborator BPS must sum to <= 10000 (validated off-chain / by governance)
(define-public (add-collaborator (song-id uint) (collaborator principal) (share-bps uint))
  (let (
    (song (unwrap! (map-get? songs song-id) ERR-NOT-FOUND))
    (collab-count (default-to u0 (map-get? royalty-tree-size song-id)))
  )
    (asserts! (is-eq tx-sender (get artist song)) ERR-UNAUTHORIZED)
    (asserts! (<= share-bps BASIS-POINTS) ERR-INVALID-PARAM)
    (asserts! (get is-active song) ERR-UNAUTHORIZED)

    (map-set royalty-tree { song-id: song-id, collaborator: collaborator } share-bps)
    (map-set royalty-tree-collaborators { song-id: song-id, index: collab-count } collaborator)
    (map-set royalty-tree-size song-id (+ collab-count u1))

    (ok true)
  )
)

;; ============================================================
;; SHARE TRADING
;; ============================================================

;; Fan purchases fractional ownership shares of a song
(define-public (purchase-shares (song-id uint) (num-shares uint))
  (let (
    (song (unwrap! (map-get? songs song-id) ERR-NOT-FOUND))
    (total-cost (* num-shares (get share-price song)))
    (net-to-artist (deduct-platform-fee total-cost))
    (current-shares (get-shares song-id tx-sender))
    (artist-shares (get-shares song-id (get artist song)))
  )
    (asserts! (get is-active song) ERR-UNAUTHORIZED)
    (asserts! (>= (get available-shares song) num-shares) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> num-shares u0) ERR-INVALID-PARAM)

    ;; Transfer STX from buyer to artist
    (try! (stx-transfer? net-to-artist tx-sender (get artist song)))

    ;; Update available shares
    (map-set songs song-id (merge song { available-shares: (- (get available-shares song) num-shares) }))

    ;; Transfer shares from artist to buyer
    (map-set song-shares { song-id: song-id, holder: (get artist song) }
      (- artist-shares num-shares))
    (map-set song-shares { song-id: song-id, holder: tx-sender }
      (+ current-shares num-shares))

    (ok true)
  )
)

;; ============================================================
;; STREAMING & ROYALTY DISTRIBUTION
;; ============================================================

;; Listener submits a proof-of-listen by staking resonance tokens.
;; This increments stream count and deposits streaming payment into royalty pool.
(define-public (submit-listen-proof (song-id uint) (payment uint))
  (let (
    (song (unwrap! (map-get? songs song-id) ERR-NOT-FOUND))
    (stake (get-listener-stake tx-sender))
    (net-payment (deduct-platform-fee payment))
  )
    (asserts! (get is-active song) ERR-UNAUTHORIZED)
    (asserts! (>= stake MIN-LISTEN-STAKE) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> payment u0) ERR-INVALID-PARAM)

    ;; Collect streaming payment
    (try! (stx-transfer? payment tx-sender (as-contract tx-sender)))

    ;; Add net payment to royalty pool
    (map-set songs song-id (merge song {
      royalty-pool: (+ (get royalty-pool song) net-payment),
      stream-count: (+ (get stream-count song) u1)
    }))

    ;; Reward listener with resonance tokens for genuine engagement
    (try! (ft-mint? resonance-token u100 tx-sender))

    (ok true)
  )
)

;; Shareholder claims their proportional share of accumulated royalties
(define-public (claim-royalties (song-id uint))
  (let (
    (song (unwrap! (map-get? songs song-id) ERR-NOT-FOUND))
    (holder-shares (get-shares song-id tx-sender))
    (total-shares (get total-shares song))
    (royalty-pool (get royalty-pool song))
    (claimable (if (> total-shares u0)
                 (/ (* royalty-pool holder-shares) total-shares)
                 u0))
  )
    (asserts! (> holder-shares u0) ERR-UNAUTHORIZED)
    (asserts! (> claimable u0) ERR-INSUFFICIENT-BALANCE)

    ;; Reduce pool proportionally before transfer
    (map-set songs song-id (merge song {
      royalty-pool: (- royalty-pool claimable)
    }))

    ;; Pay claimant from contract
    (try! (as-contract (stx-transfer? claimable tx-sender tx-sender)))

    (ok claimable)
  )
)

;; ============================================================
;; PROOF-OF-LISTEN STAKING
;; ============================================================

;; Listener stakes resonance tokens to participate in proof-of-listen
(define-public (stake-for-listen (amount uint))
  (begin
    (asserts! (>= amount MIN-LISTEN-STAKE) ERR-INVALID-PARAM)
    (try! (ft-transfer? resonance-token amount tx-sender (as-contract tx-sender)))
    (map-set listener-stakes tx-sender
      (+ (get-listener-stake tx-sender) amount))
    (ok true)
  )
)

;; Listener unstakes resonance tokens
(define-public (unstake-listen-tokens (amount uint))
  (let (
    (current-stake (get-listener-stake tx-sender))
  )
    (asserts! (>= current-stake amount) ERR-INSUFFICIENT-BALANCE)
    (try! (as-contract (ft-transfer? resonance-token amount tx-sender tx-sender)))
    (map-set listener-stakes tx-sender (- current-stake amount))
    (ok true)
  )
)

;; ============================================================
;; SUBSCRIPTION MANAGEMENT
;; ============================================================

;; User subscribes to a platform tier (0=free, 1=standard, 2=premium)
;; Subscription lasts approx 30 days (~4320 blocks at 10 min/block)
(define-public (subscribe (tier uint))
  (let (
    (price (if (is-eq tier u1)
              TIER-STANDARD-PRICE
              (if (is-eq tier u2)
                TIER-PREMIUM-PRICE
                TIER-FREE-PRICE)))
    (duration u4320)  ;; approx 30 days in blocks
    (expires (+ block-height duration))
  )
    (asserts! (<= tier u2) ERR-INVALID-PARAM)

    (if (> price u0)
      (begin
        (try! (stx-transfer? price tx-sender (as-contract tx-sender)))
        (var-set platform-balance (+ (var-get platform-balance) price))
      )
      true
    )

    (map-set subscriptions tx-sender { tier: tier, expires-at: expires })
    (ok expires)
  )
)

;; ============================================================
;; PLATFORM GOVERNANCE (OWNER ONLY)
;; ============================================================

;; Withdraw accumulated platform fees (contract owner only)
(define-public (withdraw-platform-fees (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (asserts! (<= amount (var-get platform-balance)) ERR-INSUFFICIENT-BALANCE)
    (var-set platform-balance (- (var-get platform-balance) amount))
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (ok true)
  )
)

;; Deactivate a song (owner or original artist)
(define-public (deactivate-song (song-id uint))
  (let (
    (song (unwrap! (map-get? songs song-id) ERR-NOT-FOUND))
  )
    (asserts!
      (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender (get artist song)))
      ERR-UNAUTHORIZED)
    (map-set songs song-id (merge song { is-active: false }))
    (ok true)
  )
)

;; Mint initial resonance tokens (owner bootstraps the supply)
(define-public (bootstrap-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (ft-mint? resonance-token amount recipient)
  )
)

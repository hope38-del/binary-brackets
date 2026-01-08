;; Binary Brackets - Decentralized Tournament Platform
;; A smart contract for managing tournament brackets, NFTs, and prize distributions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-tournament-ended (err u106))
(define-constant err-tournament-active (err u107))

;; Data Variables
(define-data-var tournament-counter uint u0)
(define-data-var bracket-nft-counter uint u0)
(define-data-var platform-fee-percent uint u5) ;; 5% platform fee

;; NFT Definition for Bracket Positions
(define-non-fungible-token bracket-position-nft uint)

;; Data Maps
(define-map tournaments
  uint
  {
    organizer: principal,
    name: (string-ascii 50),
    prize-pool: uint,
    entry-fee: uint,
    max-players: uint,
    current-players: uint,
    status: (string-ascii 20), ;; "open", "active", "completed"
    winner: (optional principal),
    created-at: uint
  }
)

(define-map tournament-players
  { tournament-id: uint, player: principal }
  {
    elo-rating: uint,
    seed-position: uint,
    bracket-nft-id: uint,
    matches-won: uint,
    matches-lost: uint,
    earnings: uint
  }
)

(define-map bracket-nfts
  uint
  {
    tournament-id: uint,
    owner: principal,
    bracket-position: uint,
    current-value: uint,
    performance-score: uint,
    last-updated: uint
  }
)

(define-map player-ratings
  principal
  {
    global-elo: uint,
    tournaments-played: uint,
    total-earnings: uint,
    win-rate: uint
  }
)

(define-map match-results
  { tournament-id: uint, match-id: uint }
  {
    player1: principal,
    player2: principal,
    winner: principal,
    score: (string-ascii 20),
    verified: bool,
    timestamp: uint
  }
)

;; Read-only functions
(define-read-only (get-tournament (tournament-id uint))
  (map-get? tournaments tournament-id)
)

(define-read-only (get-player-stats (player principal))
  (map-get? player-ratings player)
)

(define-read-only (get-bracket-nft-data (nft-id uint))
  (map-get? bracket-nfts nft-id)
)

(define-read-only (get-tournament-player (tournament-id uint) (player principal))
  (map-get? tournament-players { tournament-id: tournament-id, player: player })
)

(define-read-only (get-platform-fee)
  (ok (var-get platform-fee-percent))
)

(define-read-only (get-nft-owner (nft-id uint))
  (ok (nft-get-owner? bracket-position-nft nft-id))
)

;; Public functions

;; Create a new tournament
(define-public (create-tournament (name (string-ascii 50)) (prize-pool uint) (entry-fee uint) (max-players uint))
  (let
    (
      (tournament-id (+ (var-get tournament-counter) u1))
    )
    (asserts! (> max-players u1) err-invalid-params)
    (asserts! (> prize-pool u0) err-invalid-params)
    
    (try! (stx-transfer? prize-pool tx-sender (as-contract tx-sender)))
    
    (map-set tournaments tournament-id
      {
        organizer: tx-sender,
        name: name,
        prize-pool: prize-pool,
        entry-fee: entry-fee,
        max-players: max-players,
        current-players: u0,
        status: "open",
        winner: none,
        created-at: block-height
      }
    )
    
    (var-set tournament-counter tournament-id)
    (ok tournament-id)
  )
)

;; Join a tournament
(define-public (join-tournament (tournament-id uint))
  (let
    (
      (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
      (player-rating (default-to { global-elo: u1000, tournaments-played: u0, total-earnings: u0, win-rate: u0 }
                      (map-get? player-ratings tx-sender)))
      (bracket-id (+ (var-get bracket-nft-counter) u1))
      (current-count (get current-players tournament))
    )
    (asserts! (is-eq (get status tournament) "open") err-tournament-active)
    (asserts! (< current-count (get max-players tournament)) err-invalid-params)
    (asserts! (is-none (map-get? tournament-players { tournament-id: tournament-id, player: tx-sender })) 
              err-already-exists)
    
    ;; Transfer entry fee
    (try! (stx-transfer? (get entry-fee tournament) tx-sender (as-contract tx-sender)))
    
    ;; Mint bracket NFT
    (try! (nft-mint? bracket-position-nft bracket-id tx-sender))
    
    ;; Add player to tournament
    (map-set tournament-players
      { tournament-id: tournament-id, player: tx-sender }
      {
        elo-rating: (get global-elo player-rating),
        seed-position: (+ current-count u1),
        bracket-nft-id: bracket-id,
        matches-won: u0,
        matches-lost: u0,
        earnings: u0
      }
    )
    
    ;; Store bracket NFT data
    (map-set bracket-nfts bracket-id
      {
        tournament-id: tournament-id,
        owner: tx-sender,
        bracket-position: (+ current-count u1),
        current-value: (get entry-fee tournament),
        performance-score: u0,
        last-updated: block-height
      }
    )
    
    ;; Update tournament
    (map-set tournaments tournament-id
      (merge tournament { current-players: (+ current-count u1) })
    )
    
    (var-set bracket-nft-counter bracket-id)
    (ok bracket-id)
  )
)

;; Start tournament (only organizer)
(define-public (start-tournament (tournament-id uint))
  (let
    (
      (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer tournament)) err-unauthorized)
    (asserts! (is-eq (get status tournament) "open") err-tournament-active)
    (asserts! (>= (get current-players tournament) u2) err-invalid-params)
    
    (map-set tournaments tournament-id
      (merge tournament { status: "active" })
    )
    (ok true)
  )
)

;; Submit match result
(define-public (submit-match-result 
               (tournament-id uint) 
               (match-id uint)
               (player1 principal)
               (player2 principal)
               (winner principal)
               (score (string-ascii 20)))
  (let
    (
      (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
      (p1-data (unwrap! (map-get? tournament-players { tournament-id: tournament-id, player: player1 }) err-not-found))
      (p2-data (unwrap! (map-get? tournament-players { tournament-id: tournament-id, player: player2 }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get organizer tournament)) err-unauthorized)
    (asserts! (is-eq (get status tournament) "active") err-tournament-ended)
    (asserts! (or (is-eq winner player1) (is-eq winner player2)) err-invalid-params)
    
    ;; Record match result
    (map-set match-results
      { tournament-id: tournament-id, match-id: match-id }
      {
        player1: player1,
        player2: player2,
        winner: winner,
        score: score,
        verified: true,
        timestamp: block-height
      }
    )
    
    ;; Update winner stats
    (if (is-eq winner player1)
      (map-set tournament-players
        { tournament-id: tournament-id, player: player1 }
        (merge p1-data { matches-won: (+ (get matches-won p1-data) u1) })
      )
      (map-set tournament-players
        { tournament-id: tournament-id, player: player2 }
        (merge p2-data { matches-won: (+ (get matches-won p2-data) u1) })
      )
    )
    
    ;; Update loser stats
    (if (is-eq winner player1)
      (map-set tournament-players
        { tournament-id: tournament-id, player: player2 }
        (merge p2-data { matches-lost: (+ (get matches-lost p2-data) u1) })
      )
      (map-set tournament-players
        { tournament-id: tournament-id, player: player1 }
        (merge p1-data { matches-lost: (+ (get matches-lost p1-data) u1) })
      )
    )
    
    (ok true)
  )
)

;; Complete tournament and distribute prizes
(define-public (complete-tournament (tournament-id uint) (winner principal))
  (let
    (
      (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
      (platform-fee (/ (* (get prize-pool tournament) (var-get platform-fee-percent)) u100))
      (winner-prize (- (get prize-pool tournament) platform-fee))
      (player-data (unwrap! (map-get? tournament-players { tournament-id: tournament-id, player: winner }) err-not-found))
      (player-rating (default-to { global-elo: u1000, tournaments-played: u0, total-earnings: u0, win-rate: u0 }
                      (map-get? player-ratings winner)))
    )
    (asserts! (is-eq tx-sender (get organizer tournament)) err-unauthorized)
    (asserts! (is-eq (get status tournament) "active") err-tournament-ended)
    
    ;; Transfer prize to winner
    (try! (as-contract (stx-transfer? winner-prize tx-sender winner)))
    
    ;; Transfer platform fee
    (try! (as-contract (stx-transfer? platform-fee tx-sender contract-owner)))
    
    ;; Update tournament
    (map-set tournaments tournament-id
      (merge tournament { 
        status: "completed",
        winner: (some winner)
      })
    )
    
    ;; Update winner earnings
    (map-set tournament-players
      { tournament-id: tournament-id, player: winner }
      (merge player-data { earnings: winner-prize })
    )
    
    ;; Update global player stats
    (map-set player-ratings winner
      {
        global-elo: (+ (get global-elo player-rating) u50),
        tournaments-played: (+ (get tournaments-played player-rating) u1),
        total-earnings: (+ (get total-earnings player-rating) winner-prize),
        win-rate: u100
      }
    )
    
    (ok true)
  )
)

;; Transfer bracket NFT
(define-public (transfer-bracket-nft (nft-id uint) (recipient principal))
  (let
    (
      (nft-data (unwrap! (map-get? bracket-nfts nft-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner nft-data)) err-unauthorized)
    
    (try! (nft-transfer? bracket-position-nft nft-id tx-sender recipient))
    
    (map-set bracket-nfts nft-id
      (merge nft-data { owner: recipient, last-updated: block-height })
    )
    
    (ok true)
  )
)

;; Update platform fee (owner only)
(define-public (update-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-params) ;; Max 20% fee
    (var-set platform-fee-percent new-fee)
    (ok true)
  )
)
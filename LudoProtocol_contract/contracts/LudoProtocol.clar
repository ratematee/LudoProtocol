;; title: LudoProtocol
;; version: 1.0.0
;; summary: Participatory entertainment protocol for tokenized gaming economics
;; description: Tokenizes incentivized gameplay economics, immersive world adoption rates,
;;              and blockchain-integrated gaming revenue streams

;; traits
;;

;; token definitions
(define-fungible-token ludo-token)

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-game-not-found (err u104))
(define-constant err-game-already-exists (err u105))
(define-constant err-session-not-found (err u106))
(define-constant err-session-already-active (err u107))
(define-constant err-session-not-active (err u108))
(define-constant err-invalid-amount (err u109))
(define-constant err-unauthorized (err u110))
(define-constant err-world-not-found (err u111))
(define-constant err-invalid-reward-rate (err u112))

;; Initial token supply: 1 billion tokens
(define-constant initial-supply u1000000000000000)
;; Platform fee: 2.5% (represented as 25 out of 1000)
(define-constant platform-fee-rate u25)
(define-constant fee-denominator u1000)

;; data vars
(define-data-var total-players uint u0)
(define-data-var total-games uint u0)
(define-data-var total-worlds uint u0)
(define-data-var total-sessions uint u0)
(define-data-var platform-treasury uint u0)
(define-data-var token-initialized bool false)

;; data maps

;; Player profiles
(define-map players
    principal
    {
        username: (string-ascii 32),
        registered-at: uint,
        total-games-played: uint,
        total-earnings: uint,
        total-staked: uint,
        reputation-score: uint,
        is-active: bool
    }
)

;; Game definitions (game worlds/titles)
(define-map games
    uint
    {
        name: (string-ascii 64),
        creator: principal,
        created-at: uint,
        min-stake: uint,
        max-stake: uint,
        reward-pool: uint,
        total-sessions: uint,
        active-players: uint,
        revenue-generated: uint,
        is-active: bool
    }
)

;; Game sessions (individual play sessions)
(define-map game-sessions
    uint
    {
        game-id: uint,
        player: principal,
        stake-amount: uint,
        started-at: uint,
        ended-at: uint,
        reward-earned: uint,
        is-active: bool,
        outcome: (string-ascii 16)
    }
)

;; Player active sessions tracker
(define-map player-active-session
    { player: principal, game-id: uint }
    uint
)

;; World adoption metrics
(define-map world-metrics
    uint
    {
        world-id: uint,
        name: (string-ascii 64),
        total-players: uint,
        daily-active-users: uint,
        total-revenue: uint,
        adoption-score: uint,
        created-at: uint
    }
)

;; Revenue distribution records
(define-map revenue-shares
    { game-id: uint, recipient: principal }
    {
        total-earned: uint,
        pending-withdrawal: uint,
        last-claim-at: uint
    }
)

;; public functions

;; Initialize token supply (can only be called once by owner)
(define-public (initialize-tokens)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (var-get token-initialized)) err-unauthorized)
        (try! (ft-mint? ludo-token initial-supply contract-owner))
        (var-set token-initialized true)
        (ok true)
    )
)

;; Register a new player
(define-public (register-player (username (string-ascii 32)))
    (let
        (
            (caller tx-sender)
            (current-block stacks-block-height)
        )
        (asserts! (is-none (map-get? players caller)) err-already-registered)
        (map-set players caller {
            username: username,
            registered-at: current-block,
            total-games-played: u0,
            total-earnings: u0,
            total-staked: u0,
            reputation-score: u100,
            is-active: true
        })
        (var-set total-players (+ (var-get total-players) u1))
        (ok true)
    )
)

;; Create a new game
(define-public (create-game (name (string-ascii 64)) (min-stake uint) (max-stake uint))
    (let
        (
            (caller tx-sender)
            (game-id (var-get total-games))
            (current-block stacks-block-height)
        )
        (asserts! (is-some (map-get? players caller)) err-not-registered)
        (asserts! (> max-stake min-stake) err-invalid-amount)
        (map-set games game-id {
            name: name,
            creator: caller,
            created-at: current-block,
            min-stake: min-stake,
            max-stake: max-stake,
            reward-pool: u0,
            total-sessions: u0,
            active-players: u0,
            revenue-generated: u0,
            is-active: true
        })
        (var-set total-games (+ game-id u1))
        (ok game-id)
    )
)

;; Start a game session with stake
(define-public (start-session (game-id uint) (stake-amount uint))
    (let
        (
            (caller tx-sender)
            (session-id (var-get total-sessions))
            (current-block stacks-block-height)
            (game (unwrap! (map-get? games game-id) err-game-not-found))
            (player-data (unwrap! (map-get? players caller) err-not-registered))
        )
        ;; Validate stake amount
        (asserts! (>= stake-amount (get min-stake game)) err-invalid-amount)
        (asserts! (<= stake-amount (get max-stake game)) err-invalid-amount)
        (asserts! (get is-active game) err-game-not-found)

        ;; Check no active session for this game
        (asserts! (is-none (map-get? player-active-session { player: caller, game-id: game-id })) err-session-already-active)

        ;; Transfer stake from player to contract
        (try! (ft-transfer? ludo-token stake-amount caller (as-contract tx-sender)))

        ;; Create session
        (map-set game-sessions session-id {
            game-id: game-id,
            player: caller,
            stake-amount: stake-amount,
            started-at: current-block,
            ended-at: u0,
            reward-earned: u0,
            is-active: true,
            outcome: "pending"
        })

        ;; Track active session
        (map-set player-active-session { player: caller, game-id: game-id } session-id)

        ;; Update game stats
        (map-set games game-id (merge game {
            active-players: (+ (get active-players game) u1),
            total-sessions: (+ (get total-sessions game) u1)
        }))

        ;; Update player stats
        (map-set players caller (merge player-data {
            total-staked: (+ (get total-staked player-data) stake-amount)
        }))

        (var-set total-sessions (+ session-id u1))
        (ok session-id)
    )
)

;; End a game session (called by game creator or player)
(define-public (end-session (session-id uint) (won bool))
    (let
        (
            (caller tx-sender)
            (current-block stacks-block-height)
            (session (unwrap! (map-get? game-sessions session-id) err-session-not-found))
            (game (unwrap! (map-get? games (get game-id session)) err-game-not-found))
            (player-data (unwrap! (map-get? players (get player session)) err-not-registered))
            (stake (get stake-amount session))
            (reward (if won (calculate-reward stake) u0))
            (platform-fee (/ (* stake platform-fee-rate) fee-denominator))
            (final-payout (if won (- (+ stake reward) platform-fee) u0))
        )
        ;; Only game creator or contract owner can end sessions
        (asserts! (or (is-eq caller (get creator game)) (is-eq caller contract-owner)) err-unauthorized)
        (asserts! (get is-active session) err-session-not-active)

        ;; Update session
        (map-set game-sessions session-id (merge session {
            ended-at: current-block,
            reward-earned: reward,
            is-active: false,
            outcome: (if won "won" "lost")
        }))

        ;; Remove active session tracker
        (map-delete player-active-session { player: (get player session), game-id: (get game-id session) })

        ;; Process payout if won
        (if won
            (begin
                (try! (as-contract (ft-transfer? ludo-token final-payout tx-sender (get player session))))
                ;; Update platform treasury
                (var-set platform-treasury (+ (var-get platform-treasury) platform-fee))
                ;; Update player earnings
                (map-set players (get player session) (merge player-data {
                    total-games-played: (+ (get total-games-played player-data) u1),
                    total-earnings: (+ (get total-earnings player-data) reward),
                    reputation-score: (+ (get reputation-score player-data) u5)
                }))
                (ok final-payout)
            )
            (begin
                ;; Lost - stake goes to reward pool
                (map-set games (get game-id session) (merge game {
                    reward-pool: (+ (get reward-pool game) stake),
                    revenue-generated: (+ (get revenue-generated game) stake),
                    active-players: (- (get active-players game) u1)
                }))
                ;; Update player stats
                (map-set players (get player session) (merge player-data {
                    total-games-played: (+ (get total-games-played player-data) u1),
                    reputation-score: (if (> (get reputation-score player-data) u2)
                                         (- (get reputation-score player-data) u2)
                                         u0)
                }))
                (ok u0)
            )
        )
    )
)

;; Add tokens to game reward pool
(define-public (fund-reward-pool (game-id uint) (amount uint))
    (let
        (
            (caller tx-sender)
            (game (unwrap! (map-get? games game-id) err-game-not-found))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (try! (ft-transfer? ludo-token amount caller (as-contract tx-sender)))
        (map-set games game-id (merge game {
            reward-pool: (+ (get reward-pool game) amount)
        }))
        (ok true)
    )
)

;; Create a new world for adoption tracking
(define-public (create-world (name (string-ascii 64)))
    (let
        (
            (caller tx-sender)
            (world-id (var-get total-worlds))
            (current-block stacks-block-height)
        )
        (asserts! (is-eq caller contract-owner) err-owner-only)
        (map-set world-metrics world-id {
            world-id: world-id,
            name: name,
            total-players: u0,
            daily-active-users: u0,
            total-revenue: u0,
            adoption-score: u0,
            created-at: current-block
        })
        (var-set total-worlds (+ world-id u1))
        (ok world-id)
    )
)

;; Update world metrics (owner only)
(define-public (update-world-metrics (world-id uint) (new-players uint) (new-dau uint) (new-revenue uint))
    (let
        (
            (world (unwrap! (map-get? world-metrics world-id) err-world-not-found))
            (updated-total-players (+ (get total-players world) new-players))
            (adoption-score (calculate-adoption-score updated-total-players new-dau new-revenue))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set world-metrics world-id (merge world {
            total-players: updated-total-players,
            daily-active-users: new-dau,
            total-revenue: (+ (get total-revenue world) new-revenue),
            adoption-score: adoption-score
        }))
        (ok true)
    )
)

;; Transfer tokens
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
    (begin
        (asserts! (is-eq tx-sender sender) err-unauthorized)
        (asserts! (> amount u0) err-invalid-amount)
        (try! (ft-transfer? ludo-token amount sender recipient))
        (match memo to-print (print to-print) 0x)
        (ok true)
    )
)

;; Withdraw from platform treasury (owner only)
(define-public (withdraw-treasury (amount uint) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= amount (var-get platform-treasury)) err-insufficient-balance)
        (try! (as-contract (ft-transfer? ludo-token amount tx-sender recipient)))
        (var-set platform-treasury (- (var-get platform-treasury) amount))
        (ok true)
    )
)

;; Deactivate a game (creator or owner only)
(define-public (deactivate-game (game-id uint))
    (let
        (
            (game (unwrap! (map-get? games game-id) err-game-not-found))
        )
        (asserts! (or (is-eq tx-sender (get creator game)) (is-eq tx-sender contract-owner)) err-unauthorized)
        (map-set games game-id (merge game { is-active: false }))
        (ok true)
    )
)

;; read only functions

;; Get player information
(define-read-only (get-player (player principal))
    (map-get? players player)
)

;; Get game information
(define-read-only (get-game (game-id uint))
    (map-get? games game-id)
)

;; Get session information
(define-read-only (get-session (session-id uint))
    (map-get? game-sessions session-id)
)

;; Get world metrics
(define-read-only (get-world-metrics (world-id uint))
    (map-get? world-metrics world-id)
)

;; Get player's active session for a game
(define-read-only (get-player-active-session (player principal) (game-id uint))
    (map-get? player-active-session { player: player, game-id: game-id })
)

;; Get token balance
(define-read-only (get-balance (account principal))
    (ok (ft-get-balance ludo-token account))
)

;; Get total token supply
(define-read-only (get-total-supply)
    (ok (ft-get-supply ludo-token))
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    (ok {
        total-players: (var-get total-players),
        total-games: (var-get total-games),
        total-worlds: (var-get total-worlds),
        total-sessions: (var-get total-sessions),
        platform-treasury: (var-get platform-treasury)
    })
)

;; Get token name
(define-read-only (get-name)
    (ok "Ludo Protocol Token")
)

;; Get token symbol
(define-read-only (get-symbol)
    (ok "LUDO")
)

;; Get token decimals
(define-read-only (get-decimals)
    (ok u6)
)

;; Get token URI
(define-read-only (get-token-uri)
    (ok (some u"https://ludoprotocol.io/token-metadata.json"))
)

;; private functions

;; Calculate reward based on stake (50% bonus for winners)
(define-private (calculate-reward (stake uint))
    (/ (* stake u50) u100)
)

;; Calculate adoption score based on metrics
(define-private (calculate-adoption-score (player-count uint) (dau uint) (revenue uint))
    (let
        (
            (player-weight (/ player-count u100))
            (dau-weight (* dau u10))
            (revenue-weight (/ revenue u1000000))
        )
        (+ (+ player-weight dau-weight) revenue-weight)
    )
)

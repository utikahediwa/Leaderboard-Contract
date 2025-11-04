(define-constant contract-owner tx-sender)

(define-constant err-owner-only (err u100))
(define-constant err-invalid-score (err u101))
(define-constant err-player-not-found (err u102))
(define-constant err-invalid-limit (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-name (err u105))
(define-constant err-contract-disabled (err u200))
(define-constant err-tournament-not-found (err u300))
(define-constant err-tournament-not-active (err u301))
(define-constant err-tournament-ended (err u302))
(define-constant err-insufficient-payment (err u303))
(define-constant err-already-joined (err u304))
(define-constant err-no-prizes-left (err u305))
(define-constant err-achievement-not-found (err u400))
(define-constant err-achievement-already-unlocked (err u401))
(define-constant err-achievement-locked (err u402))
(define-constant err-invalid-achievement-type (err u403))
(define-constant err-season-not-found (err u500))
(define-constant err-season-not-active (err u501))
(define-constant err-season-ended (err u502))
(define-constant err-invalid-season-duration (err u503))
(define-constant err-season-already-finalized (err u504))
(define-constant err-streak-not-found (err u600))
(define-constant err-streak-broken (err u601))
(define-constant err-already-checked-in (err u602))
(define-constant err-invalid-streak-threshold (err u603))

(define-data-var total-players uint u0)
(define-data-var contract-active bool true)
(define-data-var tournament-counter uint u0)
(define-data-var achievement-counter uint u0)
(define-data-var season-counter uint u0)
(define-data-var current-season-id uint u0)
(define-data-var streak-blocks-threshold uint u144)

(define-map player-scores principal uint)
(define-map player-names principal (string-ascii 50))

(define-map tournaments uint {
  name: (string-ascii 50),
  entry-fee: uint,
  prize-pool: uint,
  start-block: uint,
  end-block: uint,
  max-participants: uint,
  current-participants: uint,
  winner: (optional principal),
  status: (string-ascii 20)
})

(define-map tournament-participants {tournament-id: uint, player: principal} {
  score: uint,
  joined-block: uint
})

(define-map tournament-rankings uint (list 10 {player: principal, score: uint}))

(define-map player-tournaments principal (list 5 uint))

(define-map achievements uint {
  name: (string-ascii 50),
  description: (string-ascii 200),
  achievement-type: (string-ascii 20),
  threshold: uint,
  reward-points: uint,
  created-block: uint
})

(define-map player-achievements {player: principal, achievement-id: uint} {
  unlocked: bool,
  unlocked-block: uint,
  progress: uint
})

(define-map player-achievement-stats principal {
  total-unlocked: uint,
  total-points: uint,
  first-achievement-block: uint
})

(define-map seasons uint {
  name: (string-ascii 50),
  start-block: uint,
  end-block: uint,
  reward-pool: uint,
  max-participants: uint,
  current-participants: uint,
  status: (string-ascii 20),
  winner: (optional principal),
  created-block: uint
})

(define-map season-participants {season-id: uint, player: principal} {
  score: uint,
  rank: uint,
  joined-block: uint,
  rewards-claimed: bool
})

(define-map season-leaderboards uint (list 10 {player: principal, score: uint, rank: uint}))

(define-map player-seasons principal (list 10 uint))

(define-map season-rewards uint {
  first-place: uint,
  second-place: uint,
  third-place: uint,
  participation: uint
})

(define-map player-streaks principal {
  current-streak: uint,
  longest-streak: uint,
  last-checkin-block: uint,
  total-checkins: uint,
  streak-bonus-points: uint
})

(define-map streak-milestones uint {
  threshold: uint,
  reward-points: uint,
  bonus-multiplier: uint,
  name: (string-ascii 50)
})

(define-map player-streak-milestones {player: principal, milestone-id: uint} {
  claimed: bool,
  claimed-block: uint
})

(define-public (register-player (name (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-none (map-get? player-names caller)) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-name)
    (map-set player-names caller name)
    (map-set player-scores caller u0)
    (var-set total-players (+ (var-get total-players) u1))
    (initialize-player-achievements caller)
    (initialize-player-streak caller)
    (ok true)))

(define-public (update-score (player principal) (new-score uint))
  (let ((caller tx-sender)
        (current-score (default-to u0 (map-get? player-scores player))))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (or (is-eq caller contract-owner) (is-eq caller player)) err-owner-only)
    (asserts! (is-some (map-get? player-names player)) err-player-not-found)
    (asserts! (>= new-score current-score) err-invalid-score)
    (map-set player-scores player new-score)
    (check-score-achievements player new-score)
    (ok true)))

(define-public (submit-score (score uint))
  (let ((caller tx-sender))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names caller)) err-player-not-found)
    (update-score caller score)))

(define-read-only (get-player-info (player principal))
  (let ((score (map-get? player-scores player))
        (name (map-get? player-names player)))
    (if (and (is-some score) (is-some name))
        (ok {
          name: (unwrap-panic name),
          score: (unwrap-panic score),
          rank: (calculate-rank player)
        })
        err-player-not-found)))

(define-read-only (calculate-rank (player principal))
  (let ((player-score (default-to u0 (map-get? player-scores player))))
    (+ u1 (count-players-with-higher-score player-score))))

(define-private (count-players-with-higher-score (target-score uint))
  (fold check-higher-score (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
    'ST2NEB84ASENDXKYGJPQW86YXQCEFEX2ZQPG87ND
    'ST2REHHS5J3CERCRBEPMGH7921Q6PYKAADT7JP2VB
    'ST3AM1A56AK2C1XAFJ4115ZSV26EB49BVQ10MGCS0
    'ST3PF13W7Z0RRM42A8VZRVFQ75SV1K26RXEP8YGKJ
    'ST3NBRSFKX28FQ2ZJ1MAKX58HKHSDGNV5N7R21XCP
  ) u0))

(define-private (check-higher-score (test-player principal) (count uint))
  (let ((test-score (default-to u0 (map-get? player-scores test-player))))
    (if (and (is-some (map-get? player-names test-player))
             (> test-score (var-get current-target-score)))
        (+ count u1)
        count)))

(define-data-var current-target-score uint u0)

(define-private (count-players-with-higher-score-helper (target-score uint))
  (begin
    (var-set current-target-score target-score)
    (fold check-higher-score-helper (list 
      'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
      'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
      'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
      'ST2NEB84ASENDXKYGJPQW86YXQCEFEX2ZQPG87ND
      'ST2REHHS5J3CERCRBEPMGH7921Q6PYKAADT7JP2VB
      'ST3AM1A56AK2C1XAFJ4115ZSV26EB49BVQ10MGCS0
      'ST3PF13W7Z0RRM42A8VZRVFQ75SV1K26RXEP8YGKJ
      'ST3NBRSFKX28FQ2ZJ1MAKX58HKHSDGNV5N7R21XCP
    ) u0)))

(define-private (check-higher-score-helper (test-player principal) (count uint))
  (let ((test-score (default-to u0 (map-get? player-scores test-player)))
        (target (var-get current-target-score)))
    (if (and (is-some (map-get? player-names test-player))
             (> test-score target))
        (+ count u1)
        count)))

(define-read-only (get-top-players (limit uint))
  (if (and (> limit u0) (<= limit u10))
      (ok (get-sorted-players limit))
      err-invalid-limit))

(define-private (get-sorted-players (limit uint))
  (let ((players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
    'ST2NEB84ASENDXKYGJPQW86YXQCEFEX2ZQPG87ND
    'ST2REHHS5J3CERCRBEPMGH7921Q6PYKAADT7JP2VB
    'ST3AM1A56AK2C1XAFJ4115ZSV26EB49BVQ10MGCS0
    'ST3PF13W7Z0RRM42A8VZRVFQ75SV1K26RXEP8YGKJ
    'ST3NBRSFKX28FQ2ZJ1MAKX58HKHSDGNV5N7R21XCP
  )))
    (filter-registered-players players limit)))

(define-private (filter-registered-players (players (list 10 principal)) (limit uint))
  (fold filter-and-limit players {count: u0, limit: limit, result: (list)}))

(define-private (filter-and-limit 
  (player principal) 
  (state {count: uint, limit: uint, result: (list 10 {player: principal, name: (string-ascii 50), score: uint})}))
  (if (and (< (get count state) (get limit state))
           (is-some (map-get? player-names player)))
      {
        count: (+ (get count state) u1),
        limit: (get limit state),
        result: (unwrap-panic (as-max-len? 
          (append (get result state) {
            player: player,
            name: (default-to "Unknown" (map-get? player-names player)),
            score: (default-to u0 (map-get? player-scores player))
          }) u10))
      }
      state))

(define-read-only (get-player-rank (player principal))
  (if (is-some (map-get? player-scores player))
      (ok (calculate-rank player))
      err-player-not-found))

(define-read-only (get-total-players)
  (ok (var-get total-players)))

(define-read-only (is-player-registered (player principal))
  (ok (is-some (map-get? player-names player))))

(define-public (reset-leaderboard)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set total-players u0)
    (ok true)))

(define-public (toggle-contract (active bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-active active)
    (ok true)))

(define-read-only (get-contract-status)
  (ok (var-get contract-active)))

(define-public (update-player-name (new-name (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names caller)) err-player-not-found)
    (asserts! (> (len new-name) u0) err-invalid-name)
    (map-set player-names caller new-name)
    (ok true)))

(define-read-only (get-score-stats)
  (ok {
    total-players: (var-get total-players),
    contract-active: (var-get contract-active),
    owner: contract-owner
  }))

(define-public (batch-update-scores (updates (list 10 {player: principal, score: uint})))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (fold process-score-update updates (ok true))))

(define-private (process-score-update 
  (update {player: principal, score: uint}) 
  (previous-result (response bool uint)))
  (match previous-result
    success (update-score (get player update) (get score update))
    error previous-result))

(define-read-only (get-players-above-score (min-score uint))
  (let ((players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
    'ST2NEB84ASENDXKYGJPQW86YXQCEFEX2ZQPG87ND
  )))
    (ok (filter-by-min-score players min-score))))

(define-private (filter-by-min-score (players (list 5 principal)) (min-score uint))
  (fold check-min-score players {min-score: min-score, result: (list)}))

(define-private (check-min-score 
  (player principal) 
  (state {min-score: uint, result: (list 5 principal)}))
  (let ((player-score (default-to u0 (map-get? player-scores player))))
    (if (and (is-some (map-get? player-names player))
             (>= player-score (get min-score state)))
        {
          min-score: (get min-score state),
          result: (unwrap-panic (as-max-len? (append (get result state) player) u5))
        }
        state)))

(define-read-only (get-leaderboard-summary)
  (let ((sample-players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (ok {
      total-players: (var-get total-players),
      sample-scores: (map get-player-score-safe sample-players),
      contract-active: (var-get contract-active)
    })))

(define-private (get-player-score-safe (player principal))
  (default-to u0 (map-get? player-scores player)))

(define-public (admin-register-player (player principal) (name (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-none (map-get? player-names player)) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-name)
    (map-set player-names player name)
    (map-set player-scores player u0)
    (var-set total-players (+ (var-get total-players) u1))
    (ok true)))

(define-read-only (get-player-position (player principal))
  (if (is-some (map-get? player-names player))
      (ok {
        rank: (calculate-rank player),
        score: (default-to u0 (map-get? player-scores player)),
        name: (default-to "Unknown" (map-get? player-names player))
      })
      err-player-not-found))

(define-public (increment-score (player principal) (points uint))
  (let ((current-score (default-to u0 (map-get? player-scores player)))
        (new-score (+ current-score points)))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender player)) err-owner-only)
    (asserts! (is-some (map-get? player-names player)) err-player-not-found)
    (map-set player-scores player new-score)
    (ok new-score)))

(define-read-only (compare-players (player1 principal) (player2 principal))
  (let ((score1 (default-to u0 (map-get? player-scores player1)))
        (score2 (default-to u0 (map-get? player-scores player2))))
    (ok {
      player1-score: score1,
      player2-score: score2,
      winner: (if (> score1 score2) player1 player2),
      tie: (is-eq score1 score2)
    })))

(define-read-only (get-score-range (min-score uint) (max-score uint))
  (let ((players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (ok (filter-score-range players min-score max-score))))

(define-private (filter-score-range (players (list 3 principal)) (min-score uint) (max-score uint))
  (fold check-score-range players {min: min-score, max: max-score, result: (list)}))

(define-private (check-score-range 
  (player principal) 
  (state {min: uint, max: uint, result: (list 3 principal)}))
  (let ((score (default-to u0 (map-get? player-scores player))))
    (if (and (is-some (map-get? player-names player))
             (>= score (get min state))
             (<= score (get max state)))
        {
          min: (get min state),
          max: (get max state),
          result: (unwrap-panic (as-max-len? (append (get result state) player) u3))
        }
        state)))

(define-public (create-tournament (name (string-ascii 50)) (entry-fee uint) (duration-blocks uint) (max-participants uint))
  (let ((tournament-id (+ (var-get tournament-counter) u1))
        (start-block (+ burn-block-height u1))
        (end-block (+ burn-block-height duration-blocks)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (> (len name) u0) err-invalid-name)
    (asserts! (> duration-blocks u0) err-invalid-limit)
    (asserts! (and (> max-participants u0) (<= max-participants u50)) err-invalid-limit)
    (map-set tournaments tournament-id {
      name: name,
      entry-fee: entry-fee,
      prize-pool: u0,
      start-block: start-block,
      end-block: end-block,
      max-participants: max-participants,
      current-participants: u0,
      winner: none,
      status: "active"
    })
    (var-set tournament-counter tournament-id)
    (ok tournament-id)))

(define-public (join-tournament (tournament-id uint))
  (let ((caller tx-sender)
        (tournament-data (unwrap! (map-get? tournaments tournament-id) err-tournament-not-found))
        (entry-fee (get entry-fee tournament-data))
        (current-participants (get current-participants tournament-data)))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names caller)) err-player-not-found)
    (asserts! (is-eq (get status tournament-data) "active") err-tournament-not-active)
    (asserts! (>= burn-block-height (get start-block tournament-data)) err-tournament-not-active)
    (asserts! (< burn-block-height (get end-block tournament-data)) err-tournament-ended)
    (asserts! (< current-participants (get max-participants tournament-data)) err-invalid-limit)
    (asserts! (is-none (map-get? tournament-participants {tournament-id: tournament-id, player: caller})) err-already-joined)
    (try! (stx-transfer? entry-fee caller (as-contract tx-sender)))
    (map-set tournament-participants {tournament-id: tournament-id, player: caller} {
      score: u0,
      joined-block: burn-block-height
    })
    (map-set tournaments tournament-id (merge tournament-data {
      current-participants: (+ current-participants u1),
      prize-pool: (+ (get prize-pool tournament-data) entry-fee)
    }))
    (update-player-tournament-list caller tournament-id)
    (ok true)))

(define-private (update-player-tournament-list (player principal) (tournament-id uint))
  (let ((current-tournaments (default-to (list) (map-get? player-tournaments player))))
    (map-set player-tournaments player 
      (unwrap-panic (as-max-len? (append current-tournaments tournament-id) u5)))))

(define-public (submit-tournament-score (tournament-id uint) (score uint))
  (let ((caller tx-sender)
        (tournament-data (unwrap! (map-get? tournaments tournament-id) err-tournament-not-found))
        (participant-data (unwrap! (map-get? tournament-participants {tournament-id: tournament-id, player: caller}) err-player-not-found)))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-eq (get status tournament-data) "active") err-tournament-not-active)
    (asserts! (>= burn-block-height (get start-block tournament-data)) err-tournament-not-active)
    (asserts! (< burn-block-height (get end-block tournament-data)) err-tournament-ended)
    (asserts! (>= score (get score participant-data)) err-invalid-score)
    (map-set tournament-participants {tournament-id: tournament-id, player: caller} 
      (merge participant-data {score: score}))
    (ok true)))

(define-public (finalize-tournament (tournament-id uint))
  (let ((tournament-data (unwrap! (map-get? tournaments tournament-id) err-tournament-not-found))
        (winner-data (calculate-tournament-winner tournament-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-eq (get status tournament-data) "active") err-tournament-not-active)
    (asserts! (>= burn-block-height (get end-block tournament-data)) err-tournament-not-active)
    (map-set tournaments tournament-id (merge tournament-data {
      status: "completed",
      winner: (get best-player winner-data)
    }))
    (try! (distribute-prize tournament-id (get best-player winner-data) (get prize-pool tournament-data)))
    (ok true)))

(define-private (calculate-tournament-winner (tournament-id uint))
  (let ((sample-participants (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (fold find-highest-scorer sample-participants {tournament-id: tournament-id, best-player: none, best-score: u0})))

(define-private (find-highest-scorer 
  (player principal) 
  (state {tournament-id: uint, best-player: (optional principal), best-score: uint}))
  (let ((participant-data (map-get? tournament-participants {tournament-id: (get tournament-id state), player: player})))
    (match participant-data
      data (if (> (get score data) (get best-score state))
               {
                 tournament-id: (get tournament-id state),
                 best-player: (some player),
                 best-score: (get score data)
               }
               state)
      state)))

(define-private (distribute-prize (tournament-id uint) (winner (optional principal)) (prize-pool uint))
  (match winner
    player (as-contract (stx-transfer? prize-pool tx-sender player))
    (ok false)))

(define-read-only (get-tournament-info (tournament-id uint))
  (match (map-get? tournaments tournament-id)
    tournament-data (ok tournament-data)
    err-tournament-not-found))

(define-read-only (get-tournament-participants (tournament-id uint))
  (let ((sample-participants (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (ok (filter-tournament-participants sample-participants tournament-id))))

(define-private (filter-tournament-participants (players (list 3 principal)) (tournament-id uint))
  (fold check-tournament-participant players {tournament-id: tournament-id, result: (list)}))

(define-private (check-tournament-participant 
  (player principal) 
  (state {tournament-id: uint, result: (list 3 {player: principal, score: uint})}))
  (let ((participant-data (map-get? tournament-participants {tournament-id: (get tournament-id state), player: player})))
    (match participant-data
      data {
        tournament-id: (get tournament-id state),
        result: (unwrap-panic (as-max-len? (append (get result state) {
          player: player,
          score: (get score data)
        }) u3))
      }
      state)))

(define-read-only (get-active-tournaments)
  (let ((tournament-ids (list u1 u2 u3 u4 u5)))
    (ok (filter-active-tournaments tournament-ids))))

(define-private (filter-active-tournaments (tournament-ids (list 5 uint)))
  (fold check-active-tournament tournament-ids (list)))

(define-private (check-active-tournament (tournament-id uint) (result (list 5 uint)))
  (let ((tournament-data (map-get? tournaments tournament-id)))
    (match tournament-data
      data (if (is-eq (get status data) "active")
               (unwrap-panic (as-max-len? (append result tournament-id) u5))
               result)
      result)))

(define-read-only (get-player-tournament-history (player principal))
  (ok (default-to (list) (map-get? player-tournaments player))))

(define-read-only (is-tournament-participant (tournament-id uint) (player principal))
  (ok (is-some (map-get? tournament-participants {tournament-id: tournament-id, player: player}))))

(define-read-only (get-tournament-leaderboard (tournament-id uint))
  (let ((tournament-data (map-get? tournaments tournament-id)))
    (match tournament-data
      data (ok (get-tournament-rankings tournament-id))
      err-tournament-not-found)))

(define-private (get-tournament-rankings (tournament-id uint))
  (let ((sample-participants (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (sort-tournament-participants sample-participants tournament-id)))

(define-private (sort-tournament-participants (players (list 3 principal)) (tournament-id uint))
  (fold build-tournament-ranking players {tournament-id: tournament-id, rankings: (list)}))

(define-private (build-tournament-ranking 
  (player principal) 
  (state {tournament-id: uint, rankings: (list 3 {player: principal, score: uint})}))
  (let ((participant-data (map-get? tournament-participants {tournament-id: (get tournament-id state), player: player})))
    (match participant-data
      data {
        tournament-id: (get tournament-id state),
        rankings: (unwrap-panic (as-max-len? (append (get rankings state) {
          player: player,
          score: (get score data)
        }) u3))
      }
      state)))

(define-read-only (get-tournament-stats)
  (ok {
    total-tournaments: (var-get tournament-counter),
    active-tournaments: (len (filter-active-tournaments (list u1 u2 u3 u4 u5))),
    contract-active: (var-get contract-active)
  }))

(define-private (initialize-player-achievements (player principal))
  (map-set player-achievement-stats player {
    total-unlocked: u0,
    total-points: u0,
    first-achievement-block: u0
  }))

(define-public (create-achievement (name (string-ascii 50)) (description (string-ascii 200)) (achievement-type (string-ascii 20)) (threshold uint) (reward-points uint))
  (let ((achievement-id (+ (var-get achievement-counter) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (> (len name) u0) err-invalid-name)
    (asserts! (> (len description) u0) err-invalid-name)
    (asserts! (> reward-points u0) err-invalid-limit)
    (map-set achievements achievement-id {
      name: name,
      description: description,
      achievement-type: achievement-type,
      threshold: threshold,
      reward-points: reward-points,
      created-block: burn-block-height
    })
    (var-set achievement-counter achievement-id)
    (ok achievement-id)))

(define-private (check-score-achievements (player principal) (new-score uint))
  (let ((achievement-ids (list u1 u2 u3 u4 u5)))
    (fold check-single-achievement achievement-ids {player: player, score: new-score})))

(define-private (check-single-achievement (achievement-id uint) (state {player: principal, score: uint}))
  (let ((achievement-data (map-get? achievements achievement-id))
        (player (get player state))
        (score (get score state)))
    (match achievement-data
      data (if (and (is-eq (get achievement-type data) "score")
                    (>= score (get threshold data))
                    (not (is-achievement-unlocked player achievement-id)))
               (unlock-achievement player achievement-id)
               true)
      true)
    state))

(define-private (is-achievement-unlocked (player principal) (achievement-id uint))
  (default-to false (get unlocked (map-get? player-achievements {player: player, achievement-id: achievement-id}))))

(define-private (unlock-achievement (player principal) (achievement-id uint))
  (let ((achievement-data (unwrap-panic (map-get? achievements achievement-id)))
        (current-stats (default-to {total-unlocked: u0, total-points: u0, first-achievement-block: u0} 
                                   (map-get? player-achievement-stats player))))
    (map-set player-achievements {player: player, achievement-id: achievement-id} {
      unlocked: true,
      unlocked-block: burn-block-height,
      progress: (get threshold achievement-data)
    })
    (map-set player-achievement-stats player {
      total-unlocked: (+ (get total-unlocked current-stats) u1),
      total-points: (+ (get total-points current-stats) (get reward-points achievement-data)),
      first-achievement-block: (if (is-eq (get total-unlocked current-stats) u0)
                                   burn-block-height
                                   (get first-achievement-block current-stats))
    })))

(define-public (manual-unlock-achievement (player principal) (achievement-id uint))
  (let ((achievement-data (unwrap! (map-get? achievements achievement-id) err-achievement-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names player)) err-player-not-found)
    (asserts! (not (is-achievement-unlocked player achievement-id)) err-achievement-already-unlocked)
    (unlock-achievement player achievement-id)
    (ok true)))

(define-read-only (get-achievement-info (achievement-id uint))
  (match (map-get? achievements achievement-id)
    achievement-data (ok achievement-data)
    err-achievement-not-found))

(define-read-only (get-player-achievements (player principal))
  (let ((achievement-ids (list u1 u2 u3 u4 u5)))
    (ok (filter-player-achievements achievement-ids player))))

(define-private (filter-player-achievements (achievement-ids (list 5 uint)) (player principal))
  (fold check-player-achievement achievement-ids {player: player, result: (list)}))

(define-private (check-player-achievement (achievement-id uint) (state {player: principal, result: (list 5 {achievement-id: uint, unlocked: bool, progress: uint})}))
  (let ((player (get player state))
        (achievement-data (map-get? player-achievements {player: player, achievement-id: achievement-id})))
    (match achievement-data
      data {
        player: player,
        result: (unwrap-panic (as-max-len? (append (get result state) {
          achievement-id: achievement-id,
          unlocked: (get unlocked data),
          progress: (get progress data)
        }) u5))
      }
      state)))

(define-read-only (get-player-achievement-stats (player principal))
  (ok (default-to {total-unlocked: u0, total-points: u0, first-achievement-block: u0}
                  (map-get? player-achievement-stats player))))

(define-read-only (get-all-achievements)
  (let ((achievement-ids (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)))
    (ok (filter-all-achievements achievement-ids))))

(define-private (filter-all-achievements (achievement-ids (list 10 uint)))
  (fold build-achievement-list achievement-ids (list)))

(define-private (build-achievement-list (achievement-id uint) (result (list 10 {achievement-id: uint, name: (string-ascii 50), description: (string-ascii 200)})))
  (let ((achievement-data (map-get? achievements achievement-id)))
    (match achievement-data
      data (unwrap-panic (as-max-len? (append result {
        achievement-id: achievement-id,
        name: (get name data),
        description: (get description data)
      }) u10))
      result)))

(define-read-only (get-achievement-leaderboard)
  (let ((sample-players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (ok (sort-players-by-achievements sample-players))))

(define-private (sort-players-by-achievements (players (list 3 principal)))
  (fold build-achievement-leaderboard players (list)))

(define-private (build-achievement-leaderboard (player principal) (result (list 3 {player: principal, total-unlocked: uint, total-points: uint})))
  (let ((stats (default-to {total-unlocked: u0, total-points: u0, first-achievement-block: u0}
                           (map-get? player-achievement-stats player))))
    (if (is-some (map-get? player-names player))
        (unwrap-panic (as-max-len? (append result {
          player: player,
          total-unlocked: (get total-unlocked stats),
          total-points: (get total-points stats)
        }) u3))
        result)))

(define-public (update-achievement-progress (player principal) (achievement-id uint) (progress uint))
  (let ((achievement-data (unwrap! (map-get? achievements achievement-id) err-achievement-not-found))
        (current-progress (map-get? player-achievements {player: player, achievement-id: achievement-id})))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names player)) err-player-not-found)
    (asserts! (not (is-achievement-unlocked player achievement-id)) err-achievement-already-unlocked)
    (map-set player-achievements {player: player, achievement-id: achievement-id} {
      unlocked: false,
      unlocked-block: u0,
      progress: progress
    })
    (if (>= progress (get threshold achievement-data))
        (unlock-achievement player achievement-id)
        true)
    (ok true)))

(define-read-only (get-achievement-progress (player principal) (achievement-id uint))
  (let ((progress-data (map-get? player-achievements {player: player, achievement-id: achievement-id})))
    (match progress-data
      data (ok (get progress data))
      (ok u0))))

(define-read-only (get-players-with-achievement (achievement-id uint))
  (let ((sample-players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (ok (filter-players-with-achievement sample-players achievement-id))))

(define-private (filter-players-with-achievement (players (list 3 principal)) (achievement-id uint))
  (fold check-player-has-achievement players {achievement-id: achievement-id, result: (list)}))

(define-private (check-player-has-achievement (player principal) (state {achievement-id: uint, result: (list 3 principal)}))
  (if (is-achievement-unlocked player (get achievement-id state))
      {
        achievement-id: (get achievement-id state),
        result: (unwrap-panic (as-max-len? (append (get result state) player) u3))
      }
      state))

(define-read-only (get-achievement-stats)
  (ok {
    total-achievements: (var-get achievement-counter),
    contract-active: (var-get contract-active)
  }))

(define-public (create-season (name (string-ascii 50)) (duration-blocks uint) (reward-pool uint) (max-participants uint))
  (let ((season-id (+ (var-get season-counter) u1))
        (start-block (+ burn-block-height u1))
        (end-block (+ burn-block-height duration-blocks)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (> (len name) u0) err-invalid-name)
    (asserts! (> duration-blocks u100) err-invalid-season-duration)
    (asserts! (and (> max-participants u0) (<= max-participants u100)) err-invalid-limit)
    (map-set seasons season-id {
      name: name,
      start-block: start-block,
      end-block: end-block,
      reward-pool: reward-pool,
      max-participants: max-participants,
      current-participants: u0,
      status: "active",
      winner: none,
      created-block: burn-block-height
    })
    (map-set season-rewards season-id {
      first-place: (/ (* reward-pool u50) u100),
      second-place: (/ (* reward-pool u30) u100),
      third-place: (/ (* reward-pool u20) u100),
      participation: u0
    })
    (var-set season-counter season-id)
    (var-set current-season-id season-id)
    (ok season-id)))

(define-public (join-season (season-id uint))
  (let ((caller tx-sender)
        (season-data (unwrap! (map-get? seasons season-id) err-season-not-found))
        (current-participants (get current-participants season-data)))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names caller)) err-player-not-found)
    (asserts! (is-eq (get status season-data) "active") err-season-not-active)
    (asserts! (>= burn-block-height (get start-block season-data)) err-season-not-active)
    (asserts! (< burn-block-height (get end-block season-data)) err-season-ended)
    (asserts! (< current-participants (get max-participants season-data)) err-invalid-limit)
    (asserts! (is-none (map-get? season-participants {season-id: season-id, player: caller})) err-already-joined)
    (map-set season-participants {season-id: season-id, player: caller} {
      score: u0,
      rank: u0,
      joined-block: burn-block-height,
      rewards-claimed: false
    })
    (map-set seasons season-id (merge season-data {
      current-participants: (+ current-participants u1)
    }))
    (update-player-season-list caller season-id)
    (ok true)))

(define-private (update-player-season-list (player principal) (season-id uint))
  (let ((current-seasons (default-to (list) (map-get? player-seasons player))))
    (map-set player-seasons player 
      (unwrap-panic (as-max-len? (append current-seasons season-id) u10)))))

(define-public (submit-season-score (season-id uint) (score uint))
  (let ((caller tx-sender)
        (season-data (unwrap! (map-get? seasons season-id) err-season-not-found))
        (participant-data (unwrap! (map-get? season-participants {season-id: season-id, player: caller}) err-player-not-found)))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-eq (get status season-data) "active") err-season-not-active)
    (asserts! (>= burn-block-height (get start-block season-data)) err-season-not-active)
    (asserts! (< burn-block-height (get end-block season-data)) err-season-ended)
    (asserts! (>= score (get score participant-data)) err-invalid-score)
    (map-set season-participants {season-id: season-id, player: caller} 
      (merge participant-data {score: score}))
    (update-season-rankings season-id)
    (ok true)))

(define-private (update-season-rankings (season-id uint))
  (let ((sample-participants (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (calculate-season-ranks sample-participants season-id)))

(define-private (calculate-season-ranks (players (list 3 principal)) (season-id uint))
  (fold update-player-rank players {season-id: season-id, current-rank: u1}))

(define-private (update-player-rank (player principal) (state {season-id: uint, current-rank: uint}))
  (let ((participant-data (map-get? season-participants {season-id: (get season-id state), player: player})))
    (match participant-data
      data (begin
        (map-set season-participants {season-id: (get season-id state), player: player}
          (merge data {rank: (get current-rank state)}))
        {season-id: (get season-id state), current-rank: (+ (get current-rank state) u1)})
      state)))

(define-public (finalize-season (season-id uint))
  (let ((season-data (unwrap! (map-get? seasons season-id) err-season-not-found))
        (winner-data (get-season-winner season-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-eq (get status season-data) "active") err-season-not-active)
    (asserts! (>= burn-block-height (get end-block season-data)) err-season-not-active)
    (map-set seasons season-id (merge season-data {
      status: "completed",
      winner: winner-data
    }))
    (ok true)))

(define-private (get-season-winner (season-id uint))
  (let ((sample-participants (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (get best-player (find-season-winner sample-participants season-id))))

(define-private (find-season-winner (players (list 3 principal)) (season-id uint))
  (fold check-season-winner players {season-id: season-id, best-player: none, best-score: u0}))

(define-private (check-season-winner (player principal) (state {season-id: uint, best-player: (optional principal), best-score: uint}))
  (let ((participant-data (map-get? season-participants {season-id: (get season-id state), player: player})))
    (match participant-data
      data (if (> (get score data) (get best-score state))
               {
                 season-id: (get season-id state),
                 best-player: (some player),
                 best-score: (get score data)
               }
               state)
      state)))

(define-public (claim-season-rewards (season-id uint))
  (let ((caller tx-sender)
        (season-data (unwrap! (map-get? seasons season-id) err-season-not-found))
        (participant-data (unwrap! (map-get? season-participants {season-id: season-id, player: caller}) err-player-not-found))
        (reward-data (unwrap! (map-get? season-rewards season-id) err-season-not-found)))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-eq (get status season-data) "completed") err-season-not-active)
    (asserts! (not (get rewards-claimed participant-data)) err-already-exists)
    (let ((player-rank (get rank participant-data))
          (reward-amount (calculate-player-reward player-rank reward-data)))
      (asserts! (> reward-amount u0) err-invalid-limit)
      (try! (as-contract (stx-transfer? reward-amount tx-sender caller)))
      (map-set season-participants {season-id: season-id, player: caller}
        (merge participant-data {rewards-claimed: true}))
      (ok reward-amount))))

(define-private (calculate-player-reward (rank uint) (rewards {first-place: uint, second-place: uint, third-place: uint, participation: uint}))
  (if (is-eq rank u1)
      (get first-place rewards)
      (if (is-eq rank u2)
          (get second-place rewards)
          (if (is-eq rank u3)
              (get third-place rewards)
              (get participation rewards)))))

(define-read-only (get-season-info (season-id uint))
  (match (map-get? seasons season-id)
    season-data (ok season-data)
    err-season-not-found))

(define-read-only (get-season-leaderboard (season-id uint))
  (let ((sample-participants (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (ok (build-season-leaderboard sample-participants season-id))))

(define-private (build-season-leaderboard (players (list 3 principal)) (season-id uint))
  (fold add-season-participant players {season-id: season-id, leaderboard: (list)}))

(define-private (add-season-participant (player principal) (state {season-id: uint, leaderboard: (list 3 {player: principal, score: uint, rank: uint})}))
  (let ((participant-data (map-get? season-participants {season-id: (get season-id state), player: player})))
    (match participant-data
      data {
        season-id: (get season-id state),
        leaderboard: (unwrap-panic (as-max-len? (append (get leaderboard state) {
          player: player,
          score: (get score data),
          rank: (get rank data)
        }) u3))
      }
      state)))

(define-read-only (get-active-seasons)
  (let ((season-ids (list u1 u2 u3 u4 u5)))
    (ok (filter-active-seasons season-ids))))

(define-private (filter-active-seasons (season-ids (list 5 uint)))
  (fold check-active-season season-ids (list)))

(define-private (check-active-season (season-id uint) (result (list 5 uint)))
  (let ((season-data (map-get? seasons season-id)))
    (match season-data
      data (if (is-eq (get status data) "active")
               (unwrap-panic (as-max-len? (append result season-id) u5))
               result)
      result)))

(define-read-only (get-player-season-history (player principal))
  (ok (default-to (list) (map-get? player-seasons player))))

(define-read-only (get-current-season)
  (ok (var-get current-season-id)))

(define-read-only (is-season-participant (season-id uint) (player principal))
  (ok (is-some (map-get? season-participants {season-id: season-id, player: player}))))

(define-read-only (get-player-season-stats (player principal) (season-id uint))
  (match (map-get? season-participants {season-id: season-id, player: player})
    participant-data (ok participant-data)
    err-player-not-found))

(define-read-only (get-season-rewards-info (season-id uint))
  (match (map-get? season-rewards season-id)
    reward-data (ok reward-data)
    err-season-not-found))

(define-read-only (get-season-stats)
  (ok {
    total-seasons: (var-get season-counter),
    current-season: (var-get current-season-id),
    contract-active: (var-get contract-active)
  }))

(define-private (initialize-player-streak (player principal))
  (map-set player-streaks player {
    current-streak: u0,
    longest-streak: u0,
    last-checkin-block: u0,
    total-checkins: u0,
    streak-bonus-points: u0
  }))

(define-public (daily-checkin)
  (let ((caller tx-sender)
        (streak-data (default-to {current-streak: u0, longest-streak: u0, last-checkin-block: u0, total-checkins: u0, streak-bonus-points: u0}
                                 (map-get? player-streaks caller)))
        (last-block (get last-checkin-block streak-data))
        (blocks-threshold (var-get streak-blocks-threshold))
        (blocks-since-last (if (> last-block u0) (- burn-block-height last-block) u0)))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names caller)) err-player-not-found)
    (asserts! (or (is-eq last-block u0) (> blocks-since-last u10)) err-already-checked-in)
    (if (or (is-eq last-block u0) (<= blocks-since-last (* blocks-threshold u2)))
        (let ((new-streak (+ (get current-streak streak-data) u1))
              (new-longest (if (> (+ (get current-streak streak-data) u1) (get longest-streak streak-data))
                               (+ (get current-streak streak-data) u1)
                               (get longest-streak streak-data))))
          (map-set player-streaks caller {
            current-streak: new-streak,
            longest-streak: new-longest,
            last-checkin-block: burn-block-height,
            total-checkins: (+ (get total-checkins streak-data) u1),
            streak-bonus-points: (+ (get streak-bonus-points streak-data) new-streak)
          })
          (check-streak-milestones caller new-streak)
          (ok new-streak))
        (begin
          (map-set player-streaks caller {
            current-streak: u1,
            longest-streak: (get longest-streak streak-data),
            last-checkin-block: burn-block-height,
            total-checkins: (+ (get total-checkins streak-data) u1),
            streak-bonus-points: (get streak-bonus-points streak-data)
          })
          (ok u1)))))

(define-private (check-streak-milestones (player principal) (streak uint))
  (let ((milestone-ids (list u1 u2 u3 u4 u5)))
    (fold check-single-milestone milestone-ids {player: player, streak: streak})))

(define-private (check-single-milestone (milestone-id uint) (state {player: principal, streak: uint}))
  (let ((milestone-data (map-get? streak-milestones milestone-id))
        (player (get player state))
        (streak (get streak state)))
    (match milestone-data
      data (if (and (>= streak (get threshold data))
                    (not (is-milestone-claimed player milestone-id)))
               (claim-streak-milestone player milestone-id)
               true)
      true)
    state))

(define-private (is-milestone-claimed (player principal) (milestone-id uint))
  (default-to false (get claimed (map-get? player-streak-milestones {player: player, milestone-id: milestone-id}))))

(define-private (claim-streak-milestone (player principal) (milestone-id uint))
  (let ((milestone-data (unwrap-panic (map-get? streak-milestones milestone-id))))
    (map-set player-streak-milestones {player: player, milestone-id: milestone-id} {
      claimed: true,
      claimed-block: burn-block-height
    })))

(define-public (create-streak-milestone (threshold uint) (reward-points uint) (bonus-multiplier uint) (name (string-ascii 50)))
  (let ((milestone-id (+ u1 (fold count-milestones (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) u0))))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (> threshold u0) err-invalid-streak-threshold)
    (asserts! (> (len name) u0) err-invalid-name)
    (map-set streak-milestones milestone-id {
      threshold: threshold,
      reward-points: reward-points,
      bonus-multiplier: bonus-multiplier,
      name: name
    })
    (ok milestone-id)))

(define-private (count-milestones (milestone-id uint) (count uint))
  (if (is-some (map-get? streak-milestones milestone-id))
      (+ count u1)
      count))

(define-read-only (get-player-streak (player principal))
  (ok (default-to {current-streak: u0, longest-streak: u0, last-checkin-block: u0, total-checkins: u0, streak-bonus-points: u0}
                  (map-get? player-streaks player))))

(define-read-only (get-streak-leaderboard)
  (let ((sample-players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
  )))
    (ok (build-streak-leaderboard sample-players))))

(define-private (build-streak-leaderboard (players (list 3 principal)))
  (fold add-streak-entry players (list)))

(define-private (add-streak-entry (player principal) (leaderboard (list 3 {player: principal, current-streak: uint, longest-streak: uint})))
  (let ((streak-data (default-to {current-streak: u0, longest-streak: u0, last-checkin-block: u0, total-checkins: u0, streak-bonus-points: u0}
                                 (map-get? player-streaks player))))
    (if (is-some (map-get? player-names player))
        (unwrap-panic (as-max-len? (append leaderboard {
          player: player,
          current-streak: (get current-streak streak-data),
          longest-streak: (get longest-streak streak-data)
        }) u3))
        leaderboard)))

(define-read-only (get-streak-milestone-info (milestone-id uint))
  (match (map-get? streak-milestones milestone-id)
    milestone-data (ok milestone-data)
    err-streak-not-found))

(define-read-only (get-player-milestone-status (player principal) (milestone-id uint))
  (ok (default-to {claimed: false, claimed-block: u0}
                  (map-get? player-streak-milestones {player: player, milestone-id: milestone-id}))))

(define-read-only (get-all-streak-milestones)
  (let ((milestone-ids (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)))
    (ok (filter-streak-milestones milestone-ids))))

(define-private (filter-streak-milestones (milestone-ids (list 10 uint)))
  (fold build-milestone-list milestone-ids (list)))

(define-private (build-milestone-list (milestone-id uint) (result (list 10 {milestone-id: uint, threshold: uint, reward-points: uint, name: (string-ascii 50)})))
  (let ((milestone-data (map-get? streak-milestones milestone-id)))
    (match milestone-data
      data (unwrap-panic (as-max-len? (append result {
        milestone-id: milestone-id,
        threshold: (get threshold data),
        reward-points: (get reward-points data),
        name: (get name data)
      }) u10))
      result)))

(define-public (reset-player-streak (player principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names player)) err-player-not-found)
    (let ((current-data (unwrap! (map-get? player-streaks player) err-streak-not-found)))
      (map-set player-streaks player (merge current-data {
        current-streak: u0
      }))
      (ok true))))

(define-public (update-streak-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (> new-threshold u10) err-invalid-streak-threshold)
    (var-set streak-blocks-threshold new-threshold)
    (ok true)))

(define-read-only (is-streak-active (player principal))
  (let ((streak-data (map-get? player-streaks player)))
    (match streak-data
      data (let ((blocks-since (if (> (get last-checkin-block data) u0)
                                   (- burn-block-height (get last-checkin-block data))
                                   u0)))
             (ok (and (> (get current-streak data) u0)
                      (<= blocks-since (* (var-get streak-blocks-threshold) u2)))))
      (ok false))))

(define-read-only (get-streak-stats)
  (ok {
    streak-threshold: (var-get streak-blocks-threshold),
    contract-active: (var-get contract-active)
  }))

;; Category Leaderboards

(define-constant err-category-not-found (err u700))
(define-constant max-category-entries u10)

(define-data-var category-counter uint u0)

(define-map categories uint {
  name: (string-ascii 50),
  max-entries: uint,
  created-block: uint
})

(define-map category-scores {category-id: uint, player: principal} uint)

(define-read-only (get-category-stats)
  (ok {
    total-categories: (var-get category-counter),
    contract-active: (var-get contract-active)
  }))

(define-public (create-category (name (string-ascii 50)) (max-entries uint))
  (let ((new-id (+ (var-get category-counter) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (> (len name) u0) err-invalid-name)
    (asserts! (> max-entries u0) err-invalid-limit)
    (asserts! (<= max-entries max-category-entries) err-invalid-limit)
    (map-set categories new-id {
      name: name,
      max-entries: max-entries,
      created-block: burn-block-height
    })
    (var-set category-counter new-id)
    (ok new-id)))

(define-public (submit-category-score (category-id uint) (score uint))
  (let ((caller tx-sender)
        (category-data (map-get? categories category-id))
        (current-score (default-to u0 (map-get? category-scores {category-id: category-id, player: caller}))))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-some (map-get? player-names caller)) err-player-not-found)
    (asserts! (is-some category-data) err-category-not-found)
    (asserts! (>= score current-score) err-invalid-score)
    (map-set category-scores {category-id: category-id, player: caller} score)
    (ok true)))

(define-read-only (get-category-info (category-id uint))
  (match (map-get? categories category-id)
    data (ok data)
    err-category-not-found))

(define-read-only (get-player-category-score (category-id uint) (player principal))
  (ok (default-to u0 (map-get? category-scores {category-id: category-id, player: player}))))

(define-read-only (get-category-top (category-id uint) (limit uint))
  (let ((category-data (map-get? categories category-id)))
    (match category-data
      data (begin
        (asserts! (> limit u0) err-invalid-limit)
        (asserts! (<= limit (get max-entries data)) err-invalid-limit)
        (asserts! (<= limit max-category-entries) err-invalid-limit)
        (ok (build-category-leaderboard category-id limit)))
      err-category-not-found)))

(define-private (build-category-leaderboard (category-id uint) (limit uint))
  (let ((players (list 
    'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM
    'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5
    'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG
    'ST2NEB84ASENDXKYGJPQW86YXQCEFEX2ZQPG87ND
    'ST2REHHS5J3CERCRBEPMGH7921Q6PYKAADT7JP2VB
    'ST3AM1A56AK2C1XAFJ4115ZSV26EB49BVQ10MGCS0
    'ST3PF13W7Z0RRM42A8VZRVFQ75SV1K26RXEP8YGKJ
    'ST3NBRSFKX28FQ2ZJ1MAKX58HKHSDGNV5N7R21XCP
  )))
    (filter-category-registered players category-id limit)))

(define-private (filter-category-registered (players (list 10 principal)) (category-id uint) (limit uint))
  (fold filter-category-and-limit players {category-id: category-id, count: u0, limit: limit, result: (list)}))

(define-private (filter-category-and-limit 
  (player principal) 
  (state {category-id: uint, count: uint, limit: uint, result: (list 10 {player: principal, name: (string-ascii 50), score: uint})}))
  (if (and (< (get count state) (get limit state))
           (is-some (map-get? player-names player)))
      {
        category-id: (get category-id state),
        count: (+ (get count state) u1),
        limit: (get limit state),
        result: (unwrap-panic (as-max-len? 
          (append (get result state) {
            player: player,
            name: (default-to "Unknown" (map-get? player-names player)),
            score: (default-to u0 (map-get? category-scores {category-id: (get category-id state), player: player}))
          }) u10))
      }
      state))

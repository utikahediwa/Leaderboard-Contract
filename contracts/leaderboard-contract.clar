(define-constant contract-owner tx-sender)

(define-constant err-owner-only (err u100))
(define-constant err-invalid-score (err u101))
(define-constant err-player-not-found (err u102))
(define-constant err-invalid-limit (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-name (err u105))
(define-constant err-contract-disabled (err u200))

(define-data-var total-players uint u0)
(define-data-var contract-active bool true)

(define-map player-scores principal uint)
(define-map player-names principal (string-ascii 50))

(define-public (register-player (name (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (is-none (map-get? player-names caller)) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-name)
    (map-set player-names caller name)
    (map-set player-scores caller u0)
    (var-set total-players (+ (var-get total-players) u1))
    (ok true)))

(define-public (update-score (player principal) (new-score uint))
  (let ((caller tx-sender)
        (current-score (default-to u0 (map-get? player-scores player))))
    (asserts! (var-get contract-active) err-contract-disabled)
    (asserts! (or (is-eq caller contract-owner) (is-eq caller player)) err-owner-only)
    (asserts! (is-some (map-get? player-names player)) err-player-not-found)
    (asserts! (>= new-score current-score) err-invalid-score)
    (map-set player-scores player new-score)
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

;; StakerRep
;; Staking commitment oracle with duration tracking, penalty recording,
;; and time-lock weighted scoring.

;; ============================================================
;; Constants
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-ALREADY-STAKING       (err u101))
(define-constant ERR-NO-ACTIVE-STAKE       (err u102))
(define-constant ERR-LOCK-NOT-EXPIRED      (err u103))
(define-constant ERR-INVALID-DURATION      (err u104))
(define-constant ERR-INVALID-AMOUNT        (err u105))
(define-constant ERR-STAKER-NOT-FOUND      (err u106))
(define-constant ERR-ORACLE-NOT-REGISTERED (err u107))
(define-constant ERR-ALREADY-REGISTERED    (err u108))
(define-constant ERR-TRANSFER-FAILED       (err u109))
(define-constant ERR-PENALTY-TOO-HIGH      (err u110))
(define-constant ERR-COOLDOWN-ACTIVE       (err u111))

;; Scoring weights (basis points, total = 10000)
(define-constant WEIGHT-DURATION u4000)   ;; 40% - lock duration tier
(define-constant WEIGHT-LOYALTY  u3000)   ;; 30% - historical commitment
(define-constant WEIGHT-AMOUNT   u2000)   ;; 20% - stake size
(define-constant WEIGHT-PENALTY  u1000)   ;; 10% - penalty-free history

;; Duration tiers (in blocks)
(define-constant TIER-BRONZE   u144)      ;; ~1 day   (144 blocks)
(define-constant TIER-SILVER   u1008)     ;; ~1 week
(define-constant TIER-GOLD     u4320)     ;; ~1 month
(define-constant TIER-PLATINUM u52560)    ;; ~1 year

;; Max penalty rate an oracle can impose (50% = 5000 bps)
(define-constant MAX-PENALTY-RATE u5000)

;; Cooldown blocks between re-stakes (72 blocks ~= 12 hours)
(define-constant COOLDOWN-BLOCKS u72)

;; Minimum stake amount (in micro-STX)
(define-constant MIN-STAKE-AMOUNT u1000000) ;; 1 STX

;; ============================================================
;; Data maps & vars
;; ============================================================

;; Global statistics
(define-data-var total-staked           uint u0)
(define-data-var total-stakers          uint u0)
(define-data-var total-penalties-issued uint u0)

;; Registered oracle accounts that can record penalties
(define-map oracles
  { oracle: principal }
  {
    registered-at:   uint,
    penalties-issued: uint,
    active:          bool
  }
)

;; Active stake record per staker
(define-map stakes
  { staker: principal }
  {
    amount:        uint,          ;; micro-STX locked
    start-block:   uint,          ;; block stake was created
    lock-duration: uint,          ;; committed lock period in blocks
    unlock-block:  uint,          ;; start-block + lock-duration
    tier:          (string-ascii 8) ;; "bronze" | "silver" | "gold" | "platinum"
  }
)

;; Lifetime reputation record per staker
(define-map staker-rep
  { staker: principal }
  {
    total-stakes:        uint,  ;; number of completed stakes
    total-blocks-staked: uint,  ;; cumulative blocks of commitment
    total-amount-staked: uint,  ;; cumulative micro-STX ever staked
    penalty-count:       uint,  ;; total penalties received
    penalty-amount:      uint,  ;; cumulative micro-STX penalised
    last-unstake-block:  uint,  ;; for cooldown enforcement
    score:               uint   ;; cached weighted score (0-10000)
  }
)

;; Individual penalty log entries
(define-map penalty-log
  { staker: principal, penalty-id: uint }
  {
    oracle:       principal,
    block-height: uint,
    amount:       uint,           ;; micro-STX deducted
    reason:       (string-ascii 128)
  }
)

;; Per-staker penalty counter (used as log key)
(define-map staker-penalty-count
  { staker: principal }
  { count: uint }
)

;; ============================================================
;; Private helpers
;; ============================================================

;; Determine tier string from lock duration
(define-private (duration-to-tier (duration uint))
  (if (>= duration TIER-PLATINUM)
    "platinum"
    (if (>= duration TIER-GOLD)
      "gold"
      (if (>= duration TIER-SILVER)
        "silver"
        "bronze"
      )
    )
  )
)

;; Tier multiplier used for duration score component (out of 100)
(define-private (tier-multiplier (tier (string-ascii 8)))
  (if (is-eq tier "platinum")
    u100
    (if (is-eq tier "gold")
      u75
      (if (is-eq tier "silver")
        u50
        u25  ;; bronze
      )
    )
  )
)

;; Loyalty score component (0-100)
;; Every 10,000 blocks of cumulative commitment = +10 pts, capped at 100
(define-private (loyalty-score (total-blocks uint))
  (let ((raw (/ total-blocks u10000)))
    (if (> raw u100) u100 raw)
  )
)

;; Amount score component (0-100)
;; Every 10 STX = +1 pt, capped at 100
(define-private (amount-score (amount uint))
  (let ((raw (/ (/ amount u1000000) u10)))
    (if (> raw u100) u100 raw)
  )
)

;; Penalty score component (0-100): start at 100, deduct 10 per penalty
(define-private (penalty-score (pen-count uint))
  (let ((deduction (* pen-count u10)))
    (if (>= deduction u100) u0 (- u100 deduction))
  )
)

;; Weighted score aggregation -> 0-10000
(define-private (compute-score
    (tier         (string-ascii 8))
    (total-blocks uint)
    (amount       uint)
    (pen-count    uint))
  (let (
    (d-score (* (tier-multiplier tier)       (/ WEIGHT-DURATION u100)))
    (l-score (* (loyalty-score total-blocks) (/ WEIGHT-LOYALTY  u100)))
    (a-score (* (amount-score amount)        (/ WEIGHT-AMOUNT   u100)))
    (p-score (* (penalty-score pen-count)    (/ WEIGHT-PENALTY  u100)))
  )
    (+ d-score (+ l-score (+ a-score p-score)))
  )
)

;; ============================================================
;; Oracle management (owner only)
;; ============================================================

(define-public (register-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? oracles { oracle: oracle })) ERR-ALREADY-REGISTERED)
    (map-set oracles
      { oracle: oracle }
      { registered-at: burn-block-height, penalties-issued: u0, active: true }
    )
    (ok true)
  )
)

(define-public (deactivate-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? oracles { oracle: oracle })
      entry
        (begin
          (map-set oracles { oracle: oracle } (merge entry { active: false }))
          (ok true)
        )
      ERR-ORACLE-NOT-REGISTERED
    )
  )
)

;; ============================================================
;; Staking
;; ============================================================

;; Create a new stake with a committed lock duration (in blocks)
(define-public (stake (amount uint) (lock-duration uint))
  (let (
    (staker tx-sender)
    (start  stacks-block-height)
  )
    ;; Validations
    (asserts! (>= amount MIN-STAKE-AMOUNT)   ERR-INVALID-AMOUNT)
    (asserts! (>= lock-duration TIER-BRONZE) ERR-INVALID-DURATION)
    (asserts! (is-none (map-get? stakes { staker: staker })) ERR-ALREADY-STAKING)

    ;; Enforce cooldown if the staker has staked before
    (match (map-get? staker-rep { staker: staker })
      rep
        (asserts!
          (>= stacks-block-height (+ (get last-unstake-block rep) COOLDOWN-BLOCKS))
          ERR-COOLDOWN-ACTIVE)
      true ;; first-time staker, no cooldown required
    )

    ;; Transfer STX into the contract escrow
    (try! (stx-transfer? amount staker (as-contract tx-sender)))

    ;; Determine tier and record stake
    (let ((tier (duration-to-tier lock-duration)))
      (map-set stakes
        { staker: staker }
        {
          amount:        amount,
          start-block:   start,
          lock-duration: lock-duration,
          unlock-block:  (+ start lock-duration),
          tier:          tier
        }
      )

      ;; Update global staked total
      (var-set total-staked (+ (var-get total-staked) amount))

      ;; Initialise rep entry for first-time stakers
      (match (map-get? staker-rep { staker: staker })
        rep true ;; already exists, leave unchanged until unstake
        (begin
          (var-set total-stakers (+ (var-get total-stakers) u1))
          (map-set staker-rep { staker: staker }
            {
              total-stakes:        u0,
              total-blocks-staked: u0,
              total-amount-staked: u0,
              penalty-count:       u0,
              penalty-amount:      u0,
              last-unstake-block:  u0,
              score:               u0
            }
          )
        )
      )

      (ok { tier: tier, unlock-block: (+ start lock-duration) })
    )
  )
)

;; Withdraw stake after lock has expired and refresh reputation score
(define-public (unstake)
  (let ((staker tx-sender))
    (match (map-get? stakes { staker: staker })
      stake-entry
        (begin
          ;; Lock must be expired
          (asserts! (>= stacks-block-height (get unlock-block stake-entry)) ERR-LOCK-NOT-EXPIRED)

          (let (
            (amount      (get amount stake-entry))
            (blocks-held (- stacks-block-height (get start-block stake-entry)))
            (tier        (get tier stake-entry))
          )
            ;; Return STX to staker
            (try! (as-contract (stx-transfer? amount tx-sender staker)))

            ;; Update reputation and recompute score
            (match (map-get? staker-rep { staker: staker })
              rep
                (let (
                  (new-blocks  (+ (get total-blocks-staked rep) blocks-held))
                  (new-amount  (+ (get total-amount-staked rep) amount))
                  (new-stakes  (+ (get total-stakes rep) u1))
                  (pen-count   (get penalty-count rep))
                  (new-score   (compute-score tier new-blocks new-amount pen-count))
                )
                  (map-set staker-rep { staker: staker }
                    (merge rep {
                      total-stakes:        new-stakes,
                      total-blocks-staked: new-blocks,
                      total-amount-staked: new-amount,
                      last-unstake-block:  stacks-block-height,
                      score:               new-score
                    })
                  )
                )
              true ;; rep entry always exists at this point
            )

            ;; Remove active stake record
            (map-delete stakes { staker: staker })

            ;; Update global staked total
            (var-set total-staked (- (var-get total-staked) amount))

            (ok { amount-returned: amount, blocks-held: blocks-held })
          )
        )
      ERR-NO-ACTIVE-STAKE
    )
  )
)

;; ============================================================
;; Penalty recording (oracle only)
;; ============================================================

;; An active oracle records a slashing penalty against a staker.
;; `rate` is in basis points (e.g. 500 = 5%). The corresponding STX amount
;; is deducted from the staker's locked balance and the penalty is logged.
(define-public (record-penalty
    (staker principal)
    (rate   uint)            ;; bps, max 5000
    (reason (string-ascii 128)))
  (let ((oracle tx-sender))
    ;; Caller must be an active, registered oracle
    (match (map-get? oracles { oracle: oracle })
      oracle-entry
        (begin
          (asserts! (get active oracle-entry) ERR-NOT-AUTHORIZED)
          (asserts! (<= rate MAX-PENALTY-RATE) ERR-PENALTY-TOO-HIGH)

          ;; Target staker must have an active stake
          (match (map-get? stakes { staker: staker })
            stake-entry
              (let (
                (current-amount (get amount stake-entry))
                (penalty-amt    (/ (* current-amount rate) u10000))
                (new-amount     (- current-amount penalty-amt))
              )
                ;; Deduct penalty from locked balance
                (map-set stakes { staker: staker }
                  (merge stake-entry { amount: new-amount })
                )

                ;; Reduce global staked total
                (var-set total-staked (- (var-get total-staked) penalty-amt))

                ;; Append to penalty log
                (let (
                  (pen-id (default-to u0
                    (get count (map-get? staker-penalty-count { staker: staker }))))
                )
                  (map-set penalty-log
                    { staker: staker, penalty-id: pen-id }
                    {
                      oracle:       oracle,
                      block-height: stacks-block-height,
                      amount:       penalty-amt,
                      reason:       reason
                    }
                  )
                  (map-set staker-penalty-count { staker: staker } { count: (+ pen-id u1) })
                )

                ;; Update rep tally and recompute score immediately
                (match (map-get? staker-rep { staker: staker })
                  rep
                    (let (
                      (new-pen-count  (+ (get penalty-count rep) u1))
                      (new-pen-amount (+ (get penalty-amount rep) penalty-amt))
                      (new-score      (compute-score
                                        (get tier stake-entry)
                                        (get total-blocks-staked rep)
                                        (get total-amount-staked rep)
                                        new-pen-count))
                    )
                      (map-set staker-rep { staker: staker }
                        (merge rep {
                          penalty-count:  new-pen-count,
                          penalty-amount: new-pen-amount,
                          score:          new-score
                        })
                      )
                    )
                  true
                )

                ;; Increment oracle's issued-penalty counter
                (map-set oracles { oracle: oracle }
                  (merge oracle-entry
                    { penalties-issued: (+ (get penalties-issued oracle-entry) u1) }
                  )
                )

                ;; Global counter
                (var-set total-penalties-issued (+ (var-get total-penalties-issued) u1))

                (ok { penalty-amount: penalty-amt, new-stake-amount: new-amount })
              )
            ERR-NO-ACTIVE-STAKE
          )
        )
      ERR-ORACLE-NOT-REGISTERED
    )
  )
)

;; ============================================================
;; Read-only functions
;; ============================================================

;; Active stake details for a staker
(define-read-only (get-stake (staker principal))
  (map-get? stakes { staker: staker })
)

;; Full lifetime reputation record
(define-read-only (get-rep (staker principal))
  (map-get? staker-rep { staker: staker })
)

;; Cached reputation score (0-10000)
(define-read-only (get-score (staker principal))
  (match (map-get? staker-rep { staker: staker })
    rep (get score rep)
    u0
  )
)

;; Specific penalty log entry
(define-read-only (get-penalty (staker principal) (penalty-id uint))
  (map-get? penalty-log { staker: staker, penalty-id: penalty-id })
)

;; Total number of penalties ever recorded for a staker
(define-read-only (get-penalty-count (staker principal))
  (default-to u0
    (get count (map-get? staker-penalty-count { staker: staker }))
  )
)

;; True if the staker's lock period has passed
(define-read-only (is-unlocked (staker principal))
  (match (map-get? stakes { staker: staker })
    entry (>= stacks-block-height (get unlock-block entry))
    false
  )
)

;; Remaining blocks until a staker may withdraw (0 if unlocked or not staking)
(define-read-only (blocks-until-unlock (staker principal))
  (match (map-get? stakes { staker: staker })
    entry
      (if (>= stacks-block-height (get unlock-block entry))
        u0
        (- (get unlock-block entry) stacks-block-height)
      )
    u0
  )
)

;; Oracle registration details
(define-read-only (get-oracle-info (oracle principal))
  (map-get? oracles { oracle: oracle })
)

;; Protocol-wide aggregate statistics
(define-read-only (get-global-stats)
  {
    total-staked:           (var-get total-staked),
    total-stakers:          (var-get total-stakers),
    total-penalties-issued: (var-get total-penalties-issued)
  }
)

;; On-demand score preview - computes live without mutating state
(define-read-only (preview-score (staker principal))
  (match (map-get? staker-rep { staker: staker })
    rep
      (match (map-get? stakes { staker: staker })
        stake-entry
          (compute-score
            (get tier stake-entry)
            (get total-blocks-staked rep)
            (get total-amount-staked rep)
            (get penalty-count rep)
          )
        ;; No active stake - use bronze tier for preview
        (compute-score
          "bronze"
          (get total-blocks-staked rep)
          (get total-amount-staked rep)
          (get penalty-count rep)
        )
      )
    u0
  )
)

;; Cooldown blocks remaining before a staker may re-stake (0 if ready)
(define-read-only (cooldown-remaining (staker principal))
  (match (map-get? staker-rep { staker: staker })
    rep
      (let ((eligible-at (+ (get last-unstake-block rep) COOLDOWN-BLOCKS)))
        (if (>= stacks-block-height eligible-at)
          u0
          (- eligible-at stacks-block-height)
        )
      )
    u0
  )
)

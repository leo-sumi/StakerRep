# StakerRep

A Stacks smart contract implementing a staking commitment oracle with duration tracking, penalty recording, and time-lock weighted reputation scoring.

---

## Description

StakerRep allows principals to lock STX for a committed duration and accumulate an on-chain reputation score based on four weighted factors: lock duration tier, loyalty (cumulative commitment history), stake size, and penalty-free history. Authorized oracles can slash a staker's locked balance for protocol violations. The resulting score (0–10000) serves as a verifiable, tamper-resistant signal of staking commitment for integrating protocols.

---

## Features

- **Time-lock staking** — STX is held in contract escrow until the committed lock duration expires.
- **Duration tiers** — Four tiers (Bronze, Silver, Gold, Platinum) with increasing score multipliers.
- **Weighted reputation score** — Score composed of duration (40%), loyalty (30%), amount (20%), and penalty history (10%).
- **Oracle penalty system** — Contract owner registers oracles that can slash staker balances and log reasons on-chain.
- **Penalty log** — Immutable per-staker log of every penalty event, keyed by staker and sequential ID.
- **Cooldown enforcement** — 72-block cooldown between unstake and re-stake prevents score manipulation.
- **Live score preview** — Read-only preview computes an up-to-date score without mutating state.
- **Global statistics** — Protocol-wide totals for staked STX, unique stakers, and penalties issued.

---

## Scoring Model

Scores are expressed in basis points (0–10000).

| Component       | Weight | Basis                                              |
|-----------------|--------|----------------------------------------------------|
| Duration tier   | 40%    | Tier multiplier: Bronze 25, Silver 50, Gold 75, Platinum 100 |
| Loyalty         | 30%    | +10 pts per 10,000 cumulative blocks staked, capped at 100 |
| Amount          | 20%    | +1 pt per 10 STX staked, capped at 100             |
| Penalty history | 10%    | Starts at 100, −10 per penalty received, floor 0  |

### Duration Tiers

| Tier     | Minimum Lock (blocks) | Approximate Duration |
|----------|-----------------------|----------------------|
| Bronze   | 144                   | ~1 day               |
| Silver   | 1,008                 | ~1 week              |
| Gold     | 4,320                 | ~1 month             |
| Platinum | 52,560                | ~1 year              |

---

## Contract Functions

### Public Functions

#### `register-oracle`
# Plan: Playoff Elimination / Clinch Calculations (Issue #92)

Branch: `fix-92-clinch_calculations` (branched from `master` @ `7ff86834`).
Supersedes the plan drafted as a comment on #92 (2026-11-24); that plan's
dependency section is now stale — see "Status update" below.

## Status update (2026-12-16)

The original plan said "#92 is blocked by #94: implement #94 first". That is
done and **merged into master**:

- PR #109 — `feat: apply official head-to-head tiebreaker before random draw (#94)`, merged 2026-12-13.
- PR #118 — `Feat 108 goal tiebreakers` (#108, the goal-differential / goals-scored follow-up), merged into master.
- Issue #94 is closed; issue #108 is closed.

Master therefore already has the full official tiebreaker chain — points,
point percentage, regulation wins, ROW, ROSW, head-to-head (#94), goal
differential, total goals (#108) — in `.rank_by_tiebreakers()` /
`.rank_by_tiebreakers_batch()` / `.compute_h2h_points()` / `buildStats()`,
with regression tests (`test-rank-tiebreakers-h2h.R`,
`test-rank-tiebreakers-batch.R`, `test-rank-tiebreakers-goals.R`,
`test-goal-sampler.R`). **No new merge work is needed to unblock #92**; this
plan covers implementing #92 on top of it.

Note: PR #108's tiebreakers went into master ahead of this plan's branch; the
branch was cut after that merge, so it builds on the complete tiebreaker code.

## Problem

Today playoff status is only inferred probabilistically: a team is "in" or
"out" based on whether ~1e6 simulations find outcomes opposite to its
standing (`summary_results$Playoffs = mean(Playoffs)` in `sim_engine()`).
Issue #92 asks for an **exact, mathematical determination**: given scores
through today and the remaining schedule, classify each NHL team as
`Clinched`, `Eliminated`, or `In race`.

Primary reference: Rosenberg et al., "CP approach for n-day lookahead playoff
clinching in the NHL" (arXiv 2605.13142) — https://arxiv.org/abs/2605.13142.
(The 2026-11-24 plan comment cited `reference/rosenberg_n-Day Lookahead
Playoff Clinchin.pdf`; no `reference/` directory is committed in this repo,
so work from the arXiv HTML/PDF.)

## Decisions carried over (confirmed 2026-11-24)

| Question | Decision |
|----------|----------|
| Scope | **0-day lookahead only** — exact status today. n-day scenarios are a follow-up (see below). |
| Implementation | **Pure-R backtracking**, no new dependencies. |
| Tiebreakers | **Full official chain** — already in master via #94/#108; #92 reuses it, no new ranking helper. |
| Integration | **Function only** — export + tests + NEWS + docs. Wiring into the daily summary / playoff-odds graphic is a follow-up (the #92 comment of 2026-12-12: show In/Out instead of 100%/0% when mathematically locked). |

## What the codebase gives us (verified 2026-12-16)

- `.rank_by_tiebreakers(df, games, h2h, gf, ga)` (`R/nhl-league-standings.R`):
  deterministic through all seven criteria; random draw only as last resort.
  H2H needs a `games` table (`HomeTeam`, `AwayTeam`, `Date`, `home_points`,
  `away_points`) with odd-meeting exclusion — handled inside
  `.compute_h2h_points()`.
- `buildStats(scores)` returns `Team, GP, Points, W, L, OTL, OTW, SOL, SOW,
  Rank, ConfRank, DivRank, Playoffs`. Caveat: **its output drops GF/GA**
  (they only feed `Rank`), so clinch math needs its own per-team stats build
  (a small internal helper or an extension), since criteria (6)–(7) and the
  simulation-search ranking need GF/GA explicitly.
- `sim_engine()` (`R/nhl-league-simulation.R`): `Playoffs = DivRank <= 3` plus
  two wildcards per conference. Qualification: top 3 in each division + best
  2 non-top-3 teams per conference by `ConfRank`. A team is eliminated iff it
  can be outranked by >= 8 conference teams (counting the other division's
  top-3 as qualifying opponents regardless).
- Data: `HockeyModel::scores` (`Date, HomeTeam, AwayTeam, HomeGoals,
  AwayGoals, OTStatus, Result, GameID, GameType, GameStatus` + NST columns),
  `HockeyModel::schedule` (future games, `GameStatus` incl. `FUT`/`PPD`).
  Postponed handling: treat remaining rows as unplayed, consistent with
  `.add_postponed_to_schedule_end()` (`R/validation-helpers.R` ~L261).
- No clinch/elimination code exists yet (only an unrelated mention in
  `R/nhl-api-fetch.R`).

## Deliverable

New exported function in a new file **`R/nhl-clinch.R`**:

```r
clinchStatus(scores = HockeyModel::scores, schedule = HockeyModel::schedule)
#> tibble: Team, Status ("Clinched" | "Eliminated" | "In race")
```

- NHL only; PWHL has a different qualification format and is out of scope.
- No new package dependencies.

## Algorithm (following Rosenberg et al., 0-day lookahead)

For each team k:

1. **Setup.** Build current per-team stats from `scores` (W, OTW, SOW, GF, GA)
   and remaining games per pair from `schedule` (postponed games included as
   unplayed).
2. **Cheap presolve** — resolves most teams with no search:
   - *Clinch check:* if k makes the playoffs even when it loses all remaining
     games in regulation (worst case), it is clinched.
   - *Elimination check:* if k cannot make the playoffs even winning all
     remaining games in regulation (best case), it is eliminated.
3. **Win-assignment search** for borderline teams: backtracking over outcomes
   of the remaining "relevant" games, asking *"can team k be eliminated?"* —
   does an outcome assignment exist under which k fails to qualify? Found ->
   not clinched; proven infeasible -> clinched. (Elimination is the symmetric
   search: does a qualifying scenario exist?)
   - Team k's own remaining games are fixed at regulation losses for the
     elimination question (worst case), per the paper.
   - Per pair, assign R/O/S win counts; dominance pruning so only outcome
     splits that can change rankings are explored.
   - Ranking uses the official chain through all seven criteria (H2H from
     played games only, as the simulation engine does); ties beyond criterion
     (7) are resolved by the search itself (both orderings remain possible),
     never by a coin flip.
   - Elimination condition: k outranked by >= 8 conference teams, with the
     wildcard logic from `sim_engine()` (`d_i` counting other-division top-3
     teams k outranks).
4. **Result:** per team — `Clinched` / `Eliminated` / `In race`. If a search
   exceeds a time budget (pathological mid-season ties), fall back to
   `In race` with a warning rather than returning an unproven answer.

## Affected files

| File | Change |
|------|--------|
| `R/nhl-clinch.R` | New: exported `clinchStatus()` + internal search helpers |
| `R/nhl-league-standings.R` | Small change: expose per-team GF/GA (and h2h inputs) for reuse — extend `buildStats()` output or add an internal stats helper; keep output columns backward compatible |
| `tests/testthat/test-nhl-clinch.R` | New tests (see strategy) |
| `tests/testthat/fixtures/` | New: one mid-season snapshot (scores through date d + remaining schedule) for offline backtesting |
| `NAMESPACE`, `man/clinchStatus.Rd` | Generated by roxygen2 |
| `NEWS.md` | Bullet at top of dev heading |
| `docs/agent-instructions/model-nhl.md` | Update §7/§12 once `clinchStatus()` lands |

## Test strategy

1. **Synthetic small-league cases** — hand-constructed standings/schedules
   with known answers: obvious clinch, obvious elimination, and a
   tiebreaker-dependent edge case (a team surviving only via head-to-head or
   goal differential). Pins the search and the criteria order exactly.
2. **Historical backtest (offline fixture)** — bundled test CSVs
   (`tests/testthat/20192020.csv`, `20252026.csv`) are odds tables, not full
   scores, so during implementation generate one mid-season snapshot (scores
   through date d + remaining schedule) for e.g. 2019-20 via the API once,
   save it under `tests/testthat/fixtures/`, and assert that teams marked
   "Clinched" on day d actually made the playoffs and "Eliminated" teams did
   not, with that season's playoff teams as known constants.
3. **Consistency cross-check** — on current-season data, no team with a high
   simulated `Playoffs` probability (from `loopless_sim()`) may be reported
   "Eliminated".
4. **Determinism** — repeated calls return identical results (no RNG in the
   clinch path).

## Workflow (per AGENTS.md)

1. `pak::pak()` to update packages.
2. Baseline: `devtools::test(reporter = "check")` — stop and ask if anything fails.
3. Test-first: failing tests in `tests/testthat/test-nhl-clinch.R`, then
   implement `R/nhl-clinch.R` minimally; refactor with tests green.
4. `air format .` after generating R code.
5. Document new export (roxygen); add NEWS.md bullet under the dev heading.
6. Verify: `devtools::test(reporter = "check")`, then
   `devtools::check(error_on = "warning")`; resolve warnings/errors/NOTEs.
7. Self-review the diff as a fresh code review; note questionable bits in the summary.
8. Branch workflow: commit on `fix-92-clinch_calculations`, push, open a PR
   (`Closes #92`) — never commit the implementation on master.

## Follow-ups (file as separate issues)

- **n-day lookahead / scenario predictions (the "1-day lookforward")**: the
  machinery generalises to n-day lookahead — e.g. answering "if team X wins
  tonight and team Y wins by more than 3 goals, is team Z locked into the
  playoffs?" That is the n-day lookahead from Rosenberg et al. (their paper
  validates against NHL-published clinch scenarios for 2021-22 through
  2024-25). A GitHub comment on #92 should note this so it is tracked as the
  natural next step.
- **Playoff-odds graphic In/Out mode** (from the #92 comment of 2026-12-12):
  once `clinchStatus()` exists, the playoff odds graphic can show "In"/"Out"
  instead of 100%/0% for mathematically locked teams (e.g. the Vancouver
  0%-but-not-eliminated case).
- **PWHL support** — different qualification format; decide separately.

## Risks / notes

- The general problem is NP-complete; real NHL instances are tractable thanks
  to the presolve and dominance pruning (the paper validates against
  NHL-published scenarios). A per-team time budget with a conservative
  `In race` fallback guards pathological cases.
- Postponed games: treat all remaining scheduled rows as unplayed, consistent
  with `.add_postponed_to_schedule_end()`.
- `buildStats()` currently drops GF/GA from its output; clinch math needs them
  explicitly for criteria (6)-(7) and for the search ranking. Prefer exposing
  them additively (extra columns) over restructuring.
- Mid-season instances are the hard case (many tied teams, many remaining
  games); the fixture-based backtest should include a mid-season date, not
  only a near-end-of-season one.
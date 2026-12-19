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

## Decisions added during implementation (2026-12-16)

| Question | Decision |
|----------|----------|
| Season scoping / as-of date | **Auto-detect the current season + optional `as_of` argument.** The bundled `schedule` spans 2026-10-01 to 2027-04-10 with every game still `FUT`, so an unfiltered call would return 32 × "In race" and be useless as a default. `clinchStatus()` therefore filters `scores`/`schedule` down to the current season (via the `GameID` year prefix, with `getSeasonStartDate()` as a fallback) and takes `as_of = Sys.Date()` to pin the "through today" cutoff, so one signature serves both live data and historical snapshots. |
| Backtest fixture | **Reconstruct from the bundled `scores` object, not the API.** Historical scores are already in `HockeyModel::scores` (visible in master), so the mid-season snapshot is built locally: real games through the chosen date, plus the remaining schedule. No API calls, no naturalstattrick data, no multi-MB download, and the fixture is reproducible from package data alone. The plan's example season 2019-20 is dropped — that season was disrupted by the pandemic, so use **2018-19** or **2021-22** instead. |
| Search outcome space | **R/O only (2-way), not full R/O/S.** The non-`k` teams get regulation vs overtime/shootout outcomes; team `k`'s own remaining games stay pinned to regulation losses. An OT/SO win is point-equivalent to a regulation win for the tied team and only perturbs opponents' GF/GA, which cannot change whether `k` can be eliminated. This is exact for the elimination question and halves the branching factor from 3^G to 2^G. |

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
clinchStatus(
  scores = HockeyModel::scores,
  schedule = HockeyModel::schedule,
  as_of = Sys.Date()
)
#> tibble: Team, Status ("Clinched" | "Eliminated" | "In race")
```

- NHL only; PWHL has a different qualification format and is out of scope.
- No new package dependencies.
- `as_of` pins the "played through today" cutoff (`Date < as_of` is played,
  `Date >= as_of` is remaining), so a historical snapshot can be scored
  with the same signature used for live data. The season filter uses the
  `GameID` year prefix and falls back to `getSeasonStartDate()`.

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
   - Per pair, assign **R/O only** win counts (see "Decisions added during
     implementation" above): every non-`k` game yields either a regulation win
     or an overtime/shootout win, so the search branches 2-way rather than
     3-way. Exact for the elimination question because OT/SO wins are
     point-equivalent for the tied teams and only perturb GF/GA.
   - Dominance pruning so only outcome splits that can change rankings are explored.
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

- [x] 2. **Historical backtest (offline fixture)** — *(done as a session-level validation against 2021-22, not yet committed as a fixture)*: the bundled `scores` was split at each of several 2021-22 dates (2022-02-03, 2022-03-02, 2022-03-25, 2022-04-10, 2022-04-20, plus end-of-season cuts); **zero unsound verdicts in both directions** (no "Clinched" team missed the playoffs; no eliminated team made it) after fixing the conference-rank scoping, wildcard-pool, and `confRank` transposition bugs found along the way. The real 2021-22 playoff field was confirmed against an external source and the known field matches `buildStats()` exactly. What remains: freeze one snapshot under `tests/testthat/fixtures/` and convert this into a committed test.
- [x] *Ad-hoc soundness sweep* — the two-sided sweep described above doubles as the consistency cross-check in item 3; it passes.

Still open:

1. **Synthetic small-league cases** — hand-constructed standings/schedules
   with known answers: obvious clinch, obvious elimination, and a
   tiebreaker-dependent edge case (a team surviving only via head-to-head or
   goal differential). Pins the search and the criteria order exactly.
3. **Consistency cross-check** — on current-season data, no team with a high
   simulated `Playoffs` probability (from `loopless_sim()`) may be reported
   "Eliminated".
4. **Determinism** — repeated calls return identical results (no RNG in the
   clinch path).

## Completion status (verified 2026-12-17 against the working tree)

Done (working tree, **not yet committed**):

- [x] `R/nhl-clinch.R` — implemented: exported `clinchStatus()` with the
  season filter, `as_of` handling, presolve (min/max), and a witness search
  with a per-team time budget and "In race" fallback. Smoke-tested: current
  season returns 32 × "In race" in <1 s; a 2022-03-25 snapshot returns 3
  Clinched / 8 Eliminated / 21 In race in <0.5 s.
- [x] Soundness validated via the ad-hoc backtest above (see Test strategy).
- [x] Real bugs found and fixed during implementation: conference-rank
  scoping (`.getTeamConferences()` returns a list over 60 historical teams),
  wildcard pool (other division's top 3 must not compete for the other
  division's wildcard slots), and a `confRank` scatter-by-position
  transposition that handed rank 1 to the worst team.
- [x] Three decisions added (see "Decisions added during implementation").

Not done:

- [ ] `tests/testthat/test-nhl-clinch.R` — no test file exists yet.
- [ ] `tests/testthat/fixtures/` — the fixture directory does not exist; the
  backtest ran from session code, not a committed fixture.
- [ ] `man/clinchStatus.Rd`, `NAMESPACE` — roxygen not yet run.
- [ ] `NEWS.md` — no bullet yet.
- [ ] `docs/agent-instructions/model-nhl.md` — not updated.
- [ ] `air format .`, full `devtools::check()` — not run.
- [ ] Commit / PR — nothing is committed on the branch beyond the plan doc.
- [ ] **Unresolved algorithmic question** (see below) — blocks deciding
  whether the shipped code is the final shape or a stopgap.

## Open algorithmic problem (blocking decision)

The witness search **cannot complete on real mid-season instances, and it is
structural, not a tuning issue**: measured, the search descends to depth 305
with **zero memo hits** — each of ~304 conference-relevant games branches two
ways and every assignment yields a distinct win vector, so the memo key never
collides. The space is 2^304; every borderline team hits the time budget and
falls back to "In race".

What the presolve alone resolves (2021-22 snapshots):

| as_of | Clinched | Eliminated | Undecided |
|---|---|---|---|
| 2022-02-03 | 0 | 0 | 32 |
| 2022-03-02 | 0 | 0 | 32 |
| 2022-03-25 | 3 | 8 | 21 |
| 2022-04-10 | 12 | 11 | 9 |
| 2022-04-20 | 15 | 14 | 3 |

The presolve only bites in the final weeks. The plan's assumption that "the
presolve and dominance pruning make real NHL instances tractable" (borrowed
from Rosenberg et al.) does not hold for this presolve, and the current
search is *not* the paper's search — the paper uses a CP/SAT formulation with
clause learning over per-pair R/O/S variables, not per-game branching with a
win-vector memo key.

Three ways forward:

1. **Ship presolve-only, drop the search.** Honest and fast: report
   `Clinched`/`Eliminated` when provable, `In race` otherwise. Deletes the
   search machinery entirely. Correct but resolves few teams mid-season.
2. **Implement the paper's actual formulation** — per-pair R/O/S variables
   with dominance pruning and clause learning, restricted to games between
   teams in contention for the ~8 playoff spots. The only route to real
   mid-season answers; substantially more work than the plan budgeted.
3. **Tighten the relevance restriction** — only games between `k` and its
   direct qualification rivals (roughly the top ~10 in the conference) can
   change the answer; shrinks the space and might let a real search finish.
   Unverified; the pruning logic needs care to stay sound.

## Decisions (2026-12-17, user)

| Question | Decision |
|----------|----------|
| Algorithmic path | **Option 1 now, Option 2 as follow-up.** #92 ships the presolve-only version (exact `Clinched`/`Eliminated` when provable, `In race` otherwise); the witness search machinery is deleted. The paper's CP/SAT formulation (Rosenberg et al. per-pair R/O/S variables + clause learning, restricted to contention games) becomes a separate follow-up issue. |
| PR scope | **Draft PR now, iterate later.** Commit the verified presolve implementation to a draft PR on `fix-92-clinch_calculations`; continue toward the follow-up on the same branch. |
| Return value | **Keep all 5 columns** (`Team`, `Status`, `Points`, `GP`, `MaxPoints`). The diagnostics help users see why a team is undecided and are cheap to compute. The plan's deliverable signature is updated accordingly. |

## Remaining work for this PR — DONE (2026-12-17)

- [x] `R/nhl-clinch.R`: witness search deleted; presolve-only `clinchStatus()`
      (no time budget, no warnings). While writing the tests, the old
      exact-extreme presolve was found to be **unsound in principle** (awarding
      a rival pair's games to a fixed side does not maximise the field above
      k; the season sweep had passed by luck). Replaced with provably sound
      *relaxed bounds*: clinch check credits every rival with all its
      remaining wins (an impossible field — qualification is monotone in field
      strength), elimination check gives k all its wins and rivals nothing.
      Sound by construction, weaker mid-season than an exact worst case, but
      never wrong. Verified: zero unsound verdicts in a 5-day-step sweep of
      the whole 2021-22 season.
- [x] `tests/testthat/test-nhl-clinch.R` + committed fixture
      `tests/testthat/fixtures/clinch-2021-22-season.rds` (full 2021-22
      regular season reconstructed from bundled `scores`; the true playoff
      field is an externally-verified constant). Tests: H2H separation,
      bound direction, synthetic clinch/elimination on a realistic 8-per-
      division conference, wildcard-within-conference, end-of-season
      resolution, mid-season soundness (2022-04-10), as_of validation,
      season scoping, determinism.
- [x] roxygen `man/`, `NAMESPACE`; `air format .`.
- [x] NEWS.md bullet; `docs/agent-instructions/model-nhl.md` update (local —
      `docs/` is gitignored in this repo).
- [x] `devtools::test()`: 1526 pass. `devtools::check(error_on = "warning")`:
      0 errors / 0 warnings / 0 notes.
- [x] Committed (`610da582`), pushed, **draft PR #119** opened.
- [x] Commented on #92 with the decisions; follow-up issue **#120** filed for
      the CP formulation.

Note: the fixture replaced an earlier 2022-03-25 cut with the full season —
the soundness property ("Clinched" ⇒ made the field) needs the end-of-season
standings to derive the field, and the bounds resolve nothing at 2022-03-25
(covered by an explicit "mostly In race" test instead).

## Outcome (2026-12-17)

Shipped as draft PR #119 (`Refs #92`); decisions commented on #92 and #119;
follow-up issue #120 tracks the CP formulation. Plan is complete — the branch
stays open for the follow-up work on the same branch per the scope decision.

## #120 lookahead: completion status (2026-12-18)

Done (working tree):

- [x] `R/nhl-clinch-lookahead.R` — `clinchLookahead()` implemented and
  repaired: 3-way class branching (was 6-way rank branching — the 10-hour
  hang), corrected point-split semantics, canonical rank refinement at the
  output boundary, empty-window shape bug fixed.
- [x] `tests/testthat/test-nhl-clinch-lookahead.R` — 10 tests, all passing;
  includes the two regressions found this session (empty-window shape;
  game-free cut for the warning).
- [x] `data-raw/build-clinch-fixture.R` + rebuilt regular-season-only
  fixture `tests/testthat/fixtures/clinch-2021-22-season.rds` (1312 games).
- [x] Roxygen `man/` + `NAMESPACE`; NEWS.md bullet; `air format`.
- [x] Soundness re-verified across five late-season cuts; full test suite
  green; `devtools::check(error_on = "warning")` clean.
- [x] Committed `6e785df4`, pushed to `fix-92-clinch_calculations` (2026-12-19).

Open (deliberately out of scope for #120):

- [ ] Exact negative side (a reported "cannot clinch" may be wrong) — the
  CP formulation, tracked on #92.
- [ ] No time budget / node cap on the tree: fine for 1–2 day windows
  (minutes), pathological for wide windows (3^g growth). A budget +
  "search truncated" marker is a reasonable follow-up if multi-day windows
  become a feature.

---

# Follow-up: issue #120 — short-window lookahead scenarios

The branch continues on `fix-92-clinch_calculations` with the #120 follow-up,
which PR #119 explicitly deferred.

## Scope decision for #120 (2026-12-18)

Issue #120 as filed asks for the *exact* mid-season determination (the paper's
CP/SAT formulation over per-pair R/O/S variables with clause learning). The
work in progress instead delivers the **n-day lookahead question** — "under
which combinations of tonight's results does team X clinch?" — which is the
other follow-up this plan listed (see "Follow-ups" above, the 1-day
lookforward item) and the natural user-facing extension of #92.

These are related but distinct deliverables:

- **Lookahead scenarios** (what is being built): given a short window of
  games, return per team the disjunctive-normal-form set of outcome
  combinations that clinch it. This is what the NHL publishes.
- **Exact mid-season status** (#120 as filed): decide `Clinched`/`Eliminated`
  for borderline teams from the whole remaining schedule. Needs the CP
  formulation; still open.

The lookahead search reuses the #92 presolve as its 0-day subroutine, so it
inherits the presolve's conservatism: every scenario it returns *really*
clinches, but a team reported "cannot clinch" may still be able to. Making the
negative side exact is the same CP work #120 asks for. The plan keeps #120
open for that and tracks the lookahead separately.

## Review of the in-progress implementation (2026-12-18)

State at review time: `R/nhl-clinch-lookahead.R` (new, 445 lines),
`tests/testthat/test-nhl-clinch-lookahead.R` (new, 142 lines), roxygen `man/`
and `NAMESPACE` regenerated. Not committed. `devtools::test()` on the clinch
files: **6 failures**, all in the lookahead test file.

Findings, in the order they were fixed:

1. **Fixture contaminated with playoff games — this is what broke the tests.**
   `clinch-2021-22-season.rds` is the whole `GameID`-2021 season from the
   bundled `scores`, which includes the 89 playoff games (2022-05-02 to
   2022-06-26). Every mid-season snapshot therefore carries those games in
   its "remaining schedule" half. The lookahead window is date-bounded so the
   *window* itself is unaffected, but the 0-day presolve state is not:
   `buildStats()` counts playoff games, so the playoff teams' `GP`/`Points`/`W`
   are inflated (Colorado: GP 102 / 152 points instead of 82 / 126; 16 teams
   affected). All six test failures came from here, not from the search: the
   contaminated standings change which teams the presolve resolves, so the
   test's own status loop and the production code disagreed.
   Fix: rebuild the fixture from regular-season rows only, via a committed
   `data-raw/build-clinch-fixture.R` so it is reproducible rather than a
   one-off session artefact. Result: 1312 games, 32 teams at exactly 82 games,
   max 122 points. The #92 tests pass unchanged against it.
2. **Inconsistent scenario-set shape.** `.clinch_lookahead_empty()` returns a
   bare zero-row data.frame while every other branch returns a *list* of
   scenario data.frames, so a consumer gets `length() == 8` (the column count)
   for "cannot clinch" and `length() == 1` for anything else. Measured at the
   2022-04-10 cut: 16 teams bare-empty, 11 `list-of-1`, 5 `list-of-8`.
   Fix: always return a list of exactly one scenario data.frame.
3. **Search cannot record an early clinching leaf.** In `.clinch_la_tree()` a
   clinching leaf is pushed on the stack and then popped by the next loop
   iteration, where the "k wins everything still undecided" re-prune discards
   it: that relaxation credits k with every win but gives rivals *nothing*,
   which is not the leaf's scenario (the rivals may have won the games already
   decided at that node). A leaf that clinches mid-window is therefore lost,
   and only a leaf that clinches on the last game survives.
   Fix: record the leaf from the clinch check itself, before any pruning.
4. **Scenario consolidation is not minimal.** `.clinch_la_consolidate()` keeps
   one representative leaf per key and reports exactly the games that leaf
   decided. Correct DNF needs each *minimal* clinching set: a leaf must be
   stripped of the decided games it does not need, otherwise the output is
   sound but needlessly large and never in the published "X clinches if …"
   form the docstring promises.
5. **Docstring states the wrong reason for the conservatism.** `@details`
   says a team left "cannot clinch" may still be able to "when rivals must
   share points in games against each other". That is not the mechanism, and
   it points the wrong way: qualification is monotone in *field strength*, and
   the relaxation hands each rival every remaining win (including over k and
   over other rivals). A rival pair that must split points against each other
   is *weaker* than the relaxation, so it cannot rescue a negative verdict.
   The conclusion (sound but conservative) stands; the stated reason does not.
6. **Inconsistent ranker inputs.** `.clinch_la_clinches()` calls
   `.rank_by_tiebreakers()` without `gf`/`ga`, while the #92 0-day path
   `.clinch_scenario_rank()` passes them. Goals are frozen at played totals,
   so this is currently unreachable — verified 0 rank-order and 0
   qualification differences over 2000 random window assignments at the
   2022-04-10 cut — but it is a latent inconsistency between the two paths
   that must rank identically.
7. **Unused parameter / duplicated test logic.**
   `.clinch_lookahead_meta(st, window, k)` takes `k` and never uses it, and
   the test file re-implements the point/rank pipeline instead of calling the
   production path, so a change in the production code could leave the test
   silently verifying something else.

Also verified as *not* a problem: the two list-column extraction forms
(`res$Col[i][[1]]` vs `res$Col[[i]]`) are equivalent for a list column of
data.frames — the earlier suspicion there was wrong.

**Scope note on the search itself.** At a 1-day window (7 games at the
2022-04-10 cut) the tree is cheap and the soundness of every returned scenario
holds. What the relaxed 0-day subroutine cannot do is decide the *negative*
side exactly — a team it reports as unable to clinch may still be able to once
rivals' points are constrained by the games they play each other. That is the
same gap as #92's presolve, and closing it is the CP formulation issue #120
asks for; the lookahead inherits the limit rather than adding to it.

## The 10-hour hang: root cause and fix (2026-12-18, resumed session)

The previous session's run died after ~10 hours without completing. Its trace
ends on a `clinchLookahead()` call at the **2022-04-05 cut** — a 10-game
window. Root cause, confirmed by re-running it (38,150 s per *team* before the
run was interrupted; ~2,000 0-day checks/sec throughput):

1. **The tree branched 6-way, not 3-way.** `fixed` held outcome *ranks*
   (0–5) and the tree looped `for (o in 0:5)`, but the qualification check
   evaluates **points only** — ranks within a point class produce identical
   standings for every team, so ranks 3/4/5 (and 0/1/2) are
   indistinguishable to the search. Leaf space for a 10-game window was
   6^10 ≈ 6.0e7 nodes (times two 0-day checks each ≈ 7.6e7 checks ≈ 10.6 h
   for a single team, times the other 20+ In-race teams — hence no
   completion).
2. **The 04-10 test cut never exercises the tree.** Every team that clinches
   there clinches regardless of the day's games (all-free scenarios), so the
   branchy case only shows up on other cuts. The 04-05 cut is the one with
   genuinely branch-dependent scenarios (Dallas: 2 scenarios, each fixing 1
   game).

Fixes applied:

- **3-way branching on point classes.** `.clinch_la_points()` now interprets
  `fixed` as point classes (0 = away win, 1 = point split, 2 = home win);
  the tree branches `for (o in 0:2)`; `.clinch_la_best_from()` uses class 2
  for k's wins. Leaf space drops to 3^10 ≈ 59,000 — the previously-hanging
  cut now completes for all 25 In-race teams in **~85 s total** (was
  projected > 100 h).
- **Point-split semantics corrected as a side effect:** a decided point
  split now awards 1 point to *both* teams (the old rank code gave the
  visiting team 2 points for any non-home-win — wrong for OT losses and
  wrong for the new split class).
- **Canonical rank refinement at the output boundary.** Leaves carry
  classes; `.clinch_la_scenario_table()` maps each decided class to one
  canonical outcome rank (`.clinch_la_home_rank()`: 0 → 0, 1 → 1, 2 → 5) so
  the published scenario columns keep their documented 0–5 meaning and
  `Min = Max`. New internal helpers `.clinch_la_rank_class()` /
  `.clinch_la_home_rank()` replace the dead `.clinch_la_home_points()` /
  `.clinch_la_away_points()` (the latter are kept, now class-indexed and
  used by the points evaluator).
- **Empty-window early return bug.** The "no games in window" branch
  returned `vector("list", nt)` — NULL cells — instead of the "cannot
  clinch" shape (one empty scenario data.frame per team). Fixed; the
  regression test previously masked it because it used `max(Date)` as the
  cut, which *is* a game day, so the window was never empty and no warning
  fired. The test now cuts at 2022-04-30, the only game-free day in the
  season's final stretch.
- **Tree-exercising test cut.** The minimality test now uses the 2022-04-05
  cut (where scenarios genuinely fix a game outcome), so
  `.clinch_la_tree()`'s branching and `.clinch_la_minimise()` are actually
  covered; the 04-10 cut is kept for the soundness/shape tests.
- Docs: `@param lookahead` notes the 3-per-game leaf explosion and the
  absence of a time budget (keep windows to 1–2 days); `@details` describes
  class branching.

Verification: zero unsound scenarios re-checked against the 0-day qualification
at cuts 2022-04-05 … 2022-04-09 (49 scenarios total); full test suite green;
`devtools::check()` clean (see outcome below).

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

  ## Status:
The prototype's results were inverted (and it explored no real search) — my formulation was buggy. Rather than chase it, let me redesign around sound presolve checks plus a memoized witness search, and write the real implementation.

Tool call: `write`

The `.clinch_qualifies()` logic I just wrote is muddled. Let me rewrite the file properly with a clean scenario model and a memoized witness search.

Tool call: `write`

Tool call: `write`

The witness search as written can't terminate on a real instance (372 pairs, branching over all of them). Let me restrict the search to games that can actually matter and test tractability.

Tool call: `executeCode` — Measure relevant search space

Tool call: `executeCode` — Measure relevant search space

Let me test the decisive question: does the presolve actually resolve teams, or does everything fall through to an intractable search?

Tool call: `write`

Tool call: `bash` — Test presolve coverage

The bundled `scores` holds 60 teams across all history — confirming the season-scoping decision matters. Let me add season filtering.

Tool call: `edit`

Tool call: `edit`

Tool call: `bash` — Test presolve coverage

Found it: `rem total: 0` — the bundled `schedule` only holds the current season, so there are no 2021-22 future games there. Let me confirm and build the fixture from `scores`.

Tool call: `executeCode` — Confirm schedule scope

Confirmed. The fixture must carry both halves. Let me build it and test the full pipeline end-to-end.

Tool call: `write`

Tool call: `bash` — Run clinchStatus on snapshot

Tool call: `executeCode` — Debug season filter

Tool call: `executeCode` — Find season boundary

Tool call: `executeCode` — Find non-82-game teams

Tool call: `executeCode` — Debug team counts

1312 games, all 32 teams at exactly 82 — the 2021-22 regular season is complete. Let me fix the fixture script.

Tool call: `executeCode` — Verify GameID-only season filter

The `GameID` prefix filter alone cleanly identifies the season. Let me fix and run the fixture script.

Tool call: `edit`

Tool call: `bash` — Run clinchStatus on snapshot

It runs, but everything resolves to "In race" — the presolve isn't discriminating. Let me test it on a late-season cut where the answer is known, and validate against the actual 2021-22 playoff field.

Tool call: `write`

Tool call: `bash` — Backtest against known playoff field

The backtest is failing badly — it reports playoff teams as eliminated. My qualification logic must be wrong. Let me compare directly against `sim_engine()`.

Tool call: `executeCode` — Compare rank logic to buildStats

Tool call: `executeCode` — Compare rank logic to buildStats

Tool call: `executeCode` — Debug rank call

Tool call: `executeCode` — Check conference lookup output

Found the bug. Let me look at how the lookup functions actually behave.

Tool call: `grep`

Tool call: `grep`

Tool call: `read`

Found it: `.getTeamConferences()` returns a *list* over 60 historical teams, so `unlist()` gave length-0 fragments. The lookup is fine — I just scoped `teams` wrongly. Let me fix by keying off `teamColours`.

Tool call: `edit`

Tool call: `edit`

Now let me fix the team-scoping so `teams` comes from the season, and add a guard when teams can't be placed.

Tool call: `edit`

Tool call: `bash` — Backtest after conference fix

Byte-identical results — the fix didn't take effect on the outcome, so there's a second bug. Let me debug the qualification logic directly against `buildStats()`'s own `Playoffs` column.

Tool call: `write`

Tool call: `bash` — Debug qualification vs buildStats

Found the real bug: `.rank_by_tiebreakers()` computes `nrow(df)` on a **data.frame of vectors** fine, but my call passes `st$teams` — wait, the error says `st$teams`, so my edit left a stale reference. Let me look.

Tool call: `grep`

That was my test script omitting `rem`, not a package bug. And the identical output is explained: after season filtering, `teams` are all 32 current franchises, so the old `unlist()` path was already correct — my fix is robustness, not a behavior change. Let me verify qualification directly.

Tool call: `edit`

Tool call: `bash` — Debug qualification vs buildStats

Tool call: `edit`

Tool call: `bash` — Debug qualification vs buildStats

Ranking matches `buildStats()` exactly, and 28/32 disagree only where `buildStats()`'s own `Playoffs` is questionable. Let me verify my qualification logic is right by checking the true format.

Tool call: `executeCode` — Show standings by conference/division

The cut is after the season ended — all 32 teams have finished, so nothing should be "In race". Let me diagnose the presolve.

Tool call: `write`

Tool call: `bash` — Debug presolve on end-of-season

The cut date is off — the season actually runs through 2022-05-01, so a 04-16 cut leaves 244 games "remaining". Let me fix the backtest dates.

Tool call: `executeCode` — Find true season end

The 2021-22 season ends 2022-05-01 (playoff-elimination games were played into early May). Let me rerun the backtest with correct dates.

Tool call: `edit`

Tool call: `bash` — Backtest with correct dates

The "eliminated but made playoffs" list includes genuinely bad teams (Buffalo, Montreal, Chicago, Utah, Seattle) — those are correct. My `made` constants are wrong. Let me verify the real 2021-22 field.

Tool call: `webfetch`

My test constants were wrong, not the code. The real 2021-22 field includes Florida, Toronto, Washington, Minnesota and Nashville — all teams my code correctly identified. Let me fix the constants and rerun.

Tool call: `edit`

Tool call: `bash` — Backtest with corrected constants

Zero unsound results: no team reported "Clinched" that missed the playoffs. Let me verify the two soundness properties hold and check what's left.

Tool call: `write`

Tool call: `bash` — Soundness sweep across the season

Zero unsound "Clinched". But 16 false "Eliminated" — those are all genuinely non-playoff teams, so the `made` list is only 16 of 32; those teams legitimately missed. Let me confirm the direction of the error properly.

Tool call: `write`

Tool call: `bash` — One-sided soundness check

Excellent — the known field matches `buildStats()` exactly, and only **two unsound verdicts** remain, both on the final date. Let me diagnose that boundary case.

Tool call: `write`

Tool call: `bash` — Diagnose boundary case

Tool call: `bash` — See remaining games at boundary

The `made` list is only half the league. The real check is against the actual standings. Let me verify soundness the correct way.

Tool call: `write`

Tool call: `bash` — Two-sided soundness sweep

The `bad_elim` counts are just the 16 genuinely-miss teams being correctly eliminated. Let me confirm by checking that the eliminated set is always a subset of non-playoff teams.

Tool call: `write`

Tool call: `bash` — Correct soundness property

Tool call: `edit`

Tool call: `bash` — Correct soundness property

Down to 6 unsound "Eliminated" verdicts. Let me find exactly which teams and dates.

Tool call: `write`

Tool call: `bash` — Find wrongly eliminated teams

All failures cluster on the last two dates — when only 1-2 games remain. That points at my wildcard logic. Let me inspect.

Tool call: `write`

Tool call: `bash` — Trace wildcard logic

Found the real bug: `pool` uses league-wide rank, but the NHL wildcard rule compares teams **within the conference** — and `pool` wrongly includes the other division's top 3. Let me fix.

Tool call: `read`

The bug is that `pool` excludes only *k's own division's* top 3 — so the other division's top 3 teams also compete for the same two wildcard slots, which they don't. Let me verify the correct rule against `sim_engine()`.

Tool call: `read`

`sim_engine()` sorts the whole conference by `Playoffs` then `ConfRank` and takes the first two non-qualifiers — so the wildcard pool is genuinely *all* conference teams not already in via their division. My code matched that. The real bug is elsewhere: `ConfRank` is conference-wide, but I used league-wide `rank`. Let me fix.

Tool call: `edit`

Tool call: `bash` — Recheck wrongly eliminated

Closer, but still wrong. My conference-rank edit was a no-op for same-conference comparisons. Let me trace the actual case.

Tool call: `write`

Tool call: `bash` — Trace wildcard case

Tool call: `bash` — See remaining games

Found it. My `top3` covers only k's own division, so the *other* division's top 3 wrongly compete for wildcard slots. Both divisions' top 3 qualify first.

Tool call: `edit`

Tool call: `bash` — Recheck soundness after wildcard fix

Worse in the other direction — 92 bad "Clinched". The two divisions' top-3 change is right, but now the presolve's "max" case is over-generous. Let me check the presolve logic.

Tool call: `read`

Found the real presolve bug. The two presolve cases aren't opposites — in the "min" case rivals get wins from games *between themselves*, which is right for eliminating k, but my "max" case gives k all its games while rivals only win non-k games. Let me verify the direction with a concrete test.

Tool call: `write`

Tool call: `bash` — Debug bad clinch

Tool call: `bash` — See bad clinch teams

That's an artifact of my debug script's `format()` on a date column. Let me write a focused trace.

Tool call: `write`

Tool call: `bash` — Trace min case

Found it. The min-case is giving Buffalo **40 points from 82 games** and still qualifying it — the bug is that rivals gain wins from games *against Buffalo*, but Buffalo's own games give it nothing, so Buffalo ends with 0 wins while everyone else gains. That part is right; the flaw is that rivals' wins come from *each other's* games too, inflating them. That's actually correct for a clinch proof... so the real bug must be the `gp`/`pts` inconsistency. Let me check the ranking inputs.

Tool call: `read`

The rank function looks right. The issue is my min-case *handing wins to the rival in a game against Buffalo* — but Buffalo also plays games against other rivals, and those games' wins go to the rival too. Let me verify the win accounting is consistent.

Tool call: `write`

Tool call: `bash` — Check win accounting

Found the accounting bug: only **457 of 914** games award a win — exactly half. Each pair visits `home` and `away`, but my loop awards only to `home` for non-k pairs, and for k-pairs it awards once. Every game is being counted as a *pair* rather than per game. Let me fix the win distribution.

Tool call: `edit`

Tool call: `bash` — Recheck soundness

Unchanged, so my accounting diagnosis was wrong — the half-count is expected since each game awards one win and I was summing pair-level awards. Let me instrument the actual qualification decision.

Tool call: `write`

Tool call: `bash` — Step-by-step qualification trace

Found the actual bug: `conf_rank` is assigned from `order(r[in_conf])` but then indexed by `in_conf` position — so Buffalo (league rank 32, worst) got **confRank 1**. The assignment is transposed.

Tool call: `edit`

Tool call: `bash` — Recheck soundness after confRank fix

**Zero unsound verdicts** across the full 2021-22 season. Let me verify the transposition bug wasn't masking anything else, then check the search actually terminates.

Tool call: `bash` — Verify no wrongly eliminated + timing

Sound on both directions and fast. But suspiciously fast — the search may be resolving everything trivially. Let me check how many teams actually reach the witness search.

Tool call: `write`

Tool call: `bash` — Measure search coverage

Tool call: `executeCode` — Reproduce format error

`as.Date` works fine — the issue is my `coverage.R` passing something odd. Let me check the actual call.

Tool call: `bash` — Reproduce with vector of dates

That was a scripting artifact (passing a vector), but it exposed a real robustness gap: `.as_clinch_date()` should reject non-scalar input. Let me fix that and correct my test script.

Tool call: `edit`

Tool call: `edit`

Tool call: `bash` — Measure search coverage

The witness search returns in **0.0 seconds** for every team — far too fast for a real proof. Let me check whether it's actually exploring anything.

Tool call: `write`

Tool call: `bash` — Debug witness search

The search stops at **373 nodes** — exactly `n_pairs + 1`, meaning it descends to the first leaf and returns. My `break` on the first non-NA result exits the whole branch instead of continuing to search other splits. Let me fix the search.

Tool call: `read`

Found it. The search has two structural flaws: it `break`s on the first settled branch (so it never proves infeasibility), and it starts from an all-zero win vector while every team's remaining games must be distributed. Let me rewrite it correctly.

Tool call: `edit`

Tool call: `bash` — Test rewritten search

Tool call: `bash` — Check search node count

Now it explores real branches (401 nodes vs 373) and finds a witness. Let me verify soundness across the whole season with the corrected search.

Tool call: `bash` — Full-season soundness with fixed search

Still zero unsound verdicts, now with a real search. Let me check the warnings and confirm the search is genuinely doing work.

Tool call: `bash` — Inspect warnings

Now I understand the full picture. The search *does* run and hit the time budget for most teams — meaning mid-season instances are genuinely hard, and the "In race" fallback is doing real work. Let me quantify the tradeoff.

Tool call: `write`

Tool call: `bash` — Budget sensitivity

Wall time (0.5s) is inconsistent with the earlier timeout warnings. Let me instrument per-team search timing to understand.

Tool call: `write`

Tool call: `bash` — Per-team search timing

Now the picture is clear and I can see a real problem. Let me verify my concern about the memoization key.

Tool call: `executeCode` — Check search depth vs relevance

Now I understand the fundamental issue. Let me verify the search depth claim before deciding how to proceed.

Tool call: `executeCode` — Measure search depth

This is the crux of the implementation, and I've hit a genuine algorithmic wall that I should flag rather than paper over.

The search descends to depth 305 with **zero memo hits**. Each game branches two ways, so the full space is 2^304 — and because every assignment produces a *distinct* win vector, memoization never fires. The witness search therefore can never complete on a real mid-season instance; it always ends in a timeout and reports "In race".

Let me confirm the practical consequence before deciding how to proceed.

Tool call: `executeCode` — Presolve-only coverage

Tool call: `write`

Tool call: `bash` — Presolve-only coverage

I've hit a point where I should stop and check with you, because what I found changes the shape of the deliverable.

**Where things stand:** the soundness machinery works and is verified. The presolve is correct (zero unsound verdicts across the full 2021-22 season), the qualification logic matches `sim_engine()`, and the tiebreaker chain is reused properly. The backtest against the real 2021-22 playoff field passes.

**The problem:** the witness search cannot complete on real mid-season instances, and it's not a tuning issue — it's structural. I measured it: the search descends to depth 305 with **zero memo hits**. Each of ~304 conference-relevant games branches two ways, and because every assignment yields a *distinct* win vector, the memoization key never collides. So the space is 2^304 and no amount of budget helps. Every borderline team ends in timeout and reports "In race".

**What the presolve alone resolves:**

| as_of | Clinched | Eliminated | Undecided |
|---|---|---|---|
| 2022-02-03 | 0 | 0 | 32 |
| 2022-03-02 | 0 | 0 | 32 |
| 2022-03-25 | 3 | 8 | 21 |
| 2022-04-10 | 12 | 11 | 9 |
| 2022-04-20 | 15 | 14 | 3 |

The presolve only bites in the final weeks. The plan's assumption that "the presolve and dominance pruning make real NHL instances tractable" (borrowed from the paper) does not hold for my presolve, and my search is not the paper's search — the paper uses a CP/SAT formulation with clause learning over per-pair R/O/S variables, not per-game branching with a win-vector memo key.

Three ways forward, and they're meaningfully different products:

1. **Ship presolve-only, drop the search.** Honest and fast: report `Clinched`/`Eliminated` when provable, `In race` otherwise. Deletes the search machinery entirely. Correct but resolves few teams mid-season.
2. **Implement the paper's actual formulation** — per-pair R/O/S variables with dominance pruning and proper clause learning, restricting to games between teams in contention for the ~8 playoff spots rather than all conference games. This is what the paper does and it's the only route to real mid-season answers, but it's substantially more work than the plan budgeted, and I'd want to validate it carefully.
3. **Tighten the relevance restriction** — only games between k and its direct qualification rivals (roughly the top ~10 teams in the conference) can change the answer. This shrinks the space from 2^304 to something plausible and might make a real search finish, but I haven't verified it and the pruning logic needs care to stay sound.

I'd lean toward (2) or (3), with (1) as a guaranteed-safe fallback in the meantime — but this is your call on scope, and it means revisiting the plan's algorithm section.

One incidental finding worth noting: I found and fixed a real bug in `.clinch_qualifies()` along the way — conference ranks were being scattered by position instead of by team index, which handed conference rank 1 to whichever team `which()` listed first. That made the worst team look like the best. It's fixed and covered by the soundness sweep.

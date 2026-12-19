# Short-window lookahead clinching scenarios (issue #120)
#
# Follows the tree-search design of Rosenberg et al. (arXiv 2605.13142),
# Section 4: presolve bounds from the #92 machinery, downward pruning,
# DNF consolidation. Pure R, no solver dependencies.

#' Which short-window outcomes clinch a team into the playoffs
#'
#' @description
#' The lookahead version of [clinchStatus()]: for the games the league plays
#' in the next `lookahead` days, under which combinations of game results
#' does a team **mathematically clinch a playoff berth**? Returns one
#' scenario set per team in disjunctive normal form, matching the style the
#' NHL uses for its published scenarios ("Team X will clinch if ... or
#' ..."): each disjunct fixes the outcomes of some games and leaves the rest
#' free.
#'
#' A team *cannot clinch* when its scenario set is empty, which includes the
#' two cases decided by the presolve: a team already clinched needs nothing
#' (every outcome works — one all-free scenario), and a team already
#' eliminated can never clinch.
#'
#' @param scores (`data.frame`) Played games (`Date < as_of`).
#' @param schedule (`data.frame`) Remaining games (`Date >= as_of`); only the
#'   games inside the lookahead window are searched.
#' @param as_of (`Date` or `character(1)`) Cutoff date for "played so far".
#'   Defaults to today.
#' @param lookahead (`integer(1)`) Lookahead window in days: games with
#'   `as_of <= Date < as_of + lookahead`. Larger windows explode the leaf
#'   space (3 per game) and there is no time budget: keep them to one or
#'   two days.
#'
#' @return (`tibble`) One row per team in the season with columns `Team` and
#'   `ClinchScenarios`: a list-column of scenario data.frames. Each scenario
#'   has one row per window game with the game's identity (`HomeTeam`,
#'   `AwayTeam`, `Date`, `GameID`) and outcome columns `HomeMin`, `HomeMax`,
#'   `AwayMin`, `AwayMax`: outcome ranks 0-5 per team
#'   (0 = regulation loss, 1 = OT/SO loss, 2 = SO loss, 3 = SO win, 4 = OT
#'   win, 5 = regulation win), or `NA` for a free outcome. A fixed game
#'   carries the same rank in its Min and Max columns; a scenario's free
#'   outcomes span the full 0-5 range. An empty data frame means the team
#'   cannot clinch.
#'
#' @details
#' The search follows the paper's Algorithm 1 with simplifications that keep
#' it sound:
#'
#' * Games are branched on their three point classes (away win, point split,
#'   home win) — the qualification check evaluates points only, so the six
#'   outcome ranks collapse to three. At each node the 0-day clincher
#'   decides whether the fixed outcomes already clinch the team (record the
#'   leaf, prune downward) or whether even the best case from the node
#'   cannot clinch (prune downward).
#' * The 0-day subroutine uses the relaxed extreme scenarios from
#'   [clinchStatus()]: the best case fixes the team's own games at
#'   regulation wins and gives every rival nothing, and the worst case
#'   mirrors it. These scenarios are deliberately incoherent — the team
#'   cannot both win everything and leave its rivals pointless — which makes
#'   the result *sound but conservative*. Qualification is monotone in the
#'   strength of the field above the team, so a clinch proven against a field
#'   stronger than any real assignment holds for every assignment of that
#'   scenario's games: every returned scenario really clinches. The negative
#'   side is the weaker direction — a team reported as unable to clinch may
#'   still be able to, because the relaxation lets each rival take *every*
#'   remaining win, including the ones a real assignment forces the rivals to
#'   split in the games they play each other. Closing that gap requires the
#'   paper's full CP formulation (issue #120).
#' * Outcomes award points but no goals (the paper's goal-assignment model
#'   is out of scope), so the tiebreaker chain stops at head-to-head plus
#'   the played goal totals.
#'
#' NHL only.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' clinchLookahead()
#' # A historical snapshot, e.g. 2022-04-10 in the 2021-22 season:
#' # clinchLookahead(as_of = "2022-04-10")
#' }
clinchLookahead <- function(
  scores = HockeyModel::scores,
  schedule = HockeyModel::schedule,
  as_of = Sys.Date(),
  lookahead = 1L
) {
  as_of <- .as_clinch_date(as_of)
  lookahead <- .clinch_lookahead_len(lookahead)
  st <- .clinch_build_state(scores = scores, schedule = schedule, as_of = as_of)

  # The lookahead window needs the remaining games explicitly; rebuild them
  # the same way .clinch_build_state() does (season-filtered, postponed
  # games pushed to the end of the schedule).
  prefix <- .clinch_season_prefix(as_of)
  remaining <- .add_postponed_to_schedule_end(
    .clinch_filter_season(schedule[schedule$Date >= as_of, ], prefix)
  )
  window <- .clinch_lookahead_window(remaining, as_of, lookahead)
  if (nrow(window) == 0L) {
    cli::cli_warn(c(
      "No games in the {.val {lookahead}}-day lookahead window.",
      "i" = "Returning empty scenario sets for all teams."
    ))
    # Same shape as the search's "cannot clinch" answer: a list holding one
    # empty scenario data frame per team (a bare vector("list") would give
    # consumers NULL cells).
    empty_meta <- .clinch_lookahead_meta(window)
    scenarios <- lapply(
      seq_len(st$nt),
      function(i) .clinch_lookahead_empty(empty_meta)
    )
    return(.clinch_lookahead_rows(st, scenarios))
  }

  # The presolve statuses double as the paper's "out of the race" markers
  # for preprocessing (section 4.2).
  status <- vapply(
    seq_len(st$nt),
    function(i) .clinch_team_status(st, i),
    character(1)
  )

  scenarios <- vector("list", st$nt)
  for (k in seq_len(st$nt)) {
    scenarios[[k]] <- .clinch_lookahead_team(
      st = st,
      k = k,
      status = status,
      window = window
    )
  }

  .clinch_lookahead_rows(st, scenarios)
}

#' Validate the lookahead length
#'
#' @keywords internal
.clinch_lookahead_len <- function(lookahead) {
  if (
    length(lookahead) != 1L ||
      !is.numeric(lookahead) ||
      is.na(lookahead) ||
      lookahead < 1L
  ) {
    cli::cli_abort("{.arg lookahead} must be a positive number of days.")
  }
  as.integer(lookahead)
}

#' One row per team from a list of scenario sets
#'
#' @keywords internal
.clinch_lookahead_rows <- function(st, scenarios) {
  tibble::tibble(Team = st$teams, ClinchScenarios = scenarios)
}

#' The games inside the lookahead window
#'
#' @keywords internal
.clinch_lookahead_window <- function(remaining, as_of, lookahead) {
  if (nrow(remaining) == 0L) {
    return(remaining)
  }
  end <- as_of + lookahead
  remaining[remaining$Date >= as_of & remaining$Date < end, ]
}

# A game's outcome is a rank 0-5 from the home team's side, ordered from
# worst to best for the home team; ranks 3-5 are home wins, 0-2 losses.
# Only points are tracked by the search (goals are not modelled), and
# several ranks share a point value — the tiebreaker chain resolves those
# downstream.
#
# The point classes drive the *search*: because only points are evaluated,
# ranks within one class produce identical standings for every team, and the
# tree branches on classes (3-way), not ranks. The scenario table refines
# each decided class to a canonical rank via .clinch_la_home_rank() /
# .clinch_la_away_rank() so output consumers see a single concrete outcome.

#' Outcome rank class -> points earned by the home team
#'
#' @keywords internal
.clinch_la_home_points <- function(cls) {
  c(0L, 1L, 2L)[cls + 1L]
}

#' Outcome rank class -> points earned by the away team
#'
#' @keywords internal
.clinch_la_away_points <- function(cls) {
  c(2L, 1L, 0L)[cls + 1L]
}

#' Home-side rank class for an outcome rank
#'
#' @keywords internal
.clinch_la_rank_class <- function(rank) {
  ifelse(rank >= 3L, 2L, ifelse(rank >= 1L, 1L, 0L))
}

#' Canonical home-side outcome rank for a point class
#'
#' The search branches on point classes; this maps a decided class to the
#' single rank the scenario table reports (regulation loss, OT loss,
#' regulation win).
#'
#' @keywords internal
.clinch_la_home_rank <- function(cls) {
  c(0L, 1L, 5L)[cls + 1L]
}

# ---- point evaluation ----

# End-of-season point totals for a fixed outcome assignment, plus win counts
# and the goal-neutral inputs the 0-day ranker needs. `fixed` holds outcome
# *rank classes* (0 = away win, 1 = point split, 2 = home win — see
# .clinch_la_rank_class()), matching the search's branching. Every window win
# counts as a regulation win (2 points, +1 win, +1 ROW): the OT/SO split is not
# modelled by the search, exactly as goals are not, and the 0-day ranker
# consumes only points, W, ROW, ROSW, h2h and goals — the win-type columns
# are therefore internally consistent under this convention.
#
# An undecided (NA) game awards **nothing to either team**, so the two sides
# of the standings are evaluated as if that game had not been played. This is
# what makes the all-free scenario mean "clinches regardless of the window",
# and it is load-bearing: a free game must never hand points to a rival, or
# the search would be proving clinches against a field no real assignment
# produces. Keep this branch's `next` if this function is ever rewritten.
.clinch_la_points <- function(st, fixed) {
  pts <- st$pts
  wins <- st$wreg
  row <- st$row
  n <- nrow(fixed)
  ranks <- as.integer(fixed$fixed)
  for (g in seq_len(n)) {
    r <- ranks[g]
    if (is.na(r)) {
      next
    }
    hi <- match(fixed$HomeTeam[g], st$teams)
    ai <- match(fixed$AwayTeam[g], st$teams)
    if (r == 2L) {
      pts[hi] <- pts[hi] + 2L
      wins[hi] <- wins[hi] + 1L
      row[hi] <- row[hi] + 1L
    } else if (r == 0L) {
      pts[ai] <- pts[ai] + 2L
      wins[ai] <- wins[ai] + 1L
      row[ai] <- row[ai] + 1L
    } else {
      # Point split: neither team gains a win, both gain a point.
      pts[hi] <- pts[hi] + 1L
      pts[ai] <- pts[ai] + 1L
    }
  }
  list(pts = pts, wins = wins, row = row)
}

# Does team k qualify with the window's outcomes fixed at `fixed` (a data
# frame with HomeTeam/AwayTeam and a `fixed` point-class column — 0/1/2,
# NA = undecided)? Runs the same 0-day qualification check as clinchStatus().
.clinch_la_clinches <- function(st, k, fixed) {
  p <- .clinch_la_points(st, fixed)
  df <- data.frame(
    Team = st$teams,
    Points = p$pts,
    GP = st$gp,
    W = p$wins,
    OTW = p$row - p$wins,
    SOW = st$ros - p$row
  )
  # `gf`/`ga` are the played totals: the search models outcomes but not goals,
  # so the last two tiebreaker criteria see frozen values. They are passed for
  # the same reason the 0-day path (.clinch_scenario_rank()) passes them — both
  # must rank identically by construction rather than by the goals never
  # happening to decide a tie.
  .clinch_qualifies(
    st,
    k,
    .rank_by_tiebreakers(df, h2h = st$h2h, gf = st$gf, ga = st$ga)
  )
}

# ---- instance plumbing ----

#' The window's games in canonical order
#'
#' The window's games in their own order — the search branches on them
#' positionally, and keeping the canonical order keeps scenario tables
#' aligned with the window regardless of which team is being evaluated.
#'
#' @keywords internal
.clinch_lookahead_meta <- function(window) {
  data.frame(
    HomeTeam = window$HomeTeam,
    AwayTeam = window$AwayTeam,
    Date = window$Date,
    GameID = window$GameID,
    stringsAsFactors = FALSE
  )
}

#' A scenario set saying the team cannot clinch
#'
#' Always a list of exactly one zero-row scenario data frame, so every branch
#' of the search returns the same shape: a scenario *set*, never a bare
#' scenario. Returning the data frame itself would make `length()` report the
#' column count (8) for "cannot clinch" and 1 for every other answer.
#'
#' @keywords internal
.clinch_lookahead_empty <- function(meta) {
  out <- meta[0, , drop = FALSE]
  out$HomeMin <- integer(0)
  out$HomeMax <- integer(0)
  out$AwayMin <- integer(0)
  out$AwayMax <- integer(0)
  list(out)
}

#' A scenario leaving every window game's outcome free
#'
#' @keywords internal
.clinch_lookahead_free <- function(meta) {
  out <- meta[rep(1L, nrow(meta)), , drop = FALSE]
  out$HomeMin <- NA_integer_
  out$HomeMax <- NA_integer_
  out$AwayMin <- NA_integer_
  out$AwayMax <- NA_integer_
  out
}

# ---- tree search (paper section 4 / Algorithm 1) ----

#' Clinching scenarios for one team
#'
#' @keywords internal
.clinch_lookahead_team <- function(st, k, status, window) {
  meta <- .clinch_lookahead_meta(window)

  # Presolve outcomes double as trivial answers (section 4.1). These come
  # first: a team already clinched is clinched whatever the window holds, and
  # one already eliminated cannot clinch whatever the window holds, so both
  # answers are window-independent and outrank the search below.
  if (status[k] == "Clinched") {
    return(list(.clinch_lookahead_free(meta)))
  }
  if (status[k] == "Eliminated") {
    return(.clinch_lookahead_empty(meta))
  }

  # A team still "In race" that plays nothing in the window has no outcome to
  # fix: the search would return the all-free scenario, which reads as
  # "clinches", but nothing in the window is in its control and its rivals
  # collect points from theirs regardless. The window cannot answer the
  # question, so the answer is the empty set.
  plays <- window$HomeTeam == st$teams[k] | window$AwayTeam == st$teams[k]
  if (!any(plays)) {
    return(.clinch_lookahead_empty(meta))
  }

  # Best-case check (section 4.1): k wins every window game while every
  # rival loses every window game it plays and keeps only its played
  # points. Rivals play each other, so the scenario is impossible to
  # realize — the incoherence is what makes the check sound.
  best <- meta
  home_is_k <- best$HomeTeam == st$teams[k]
  # Every window game: k's own won in regulation, everyone else's lost —
  # the incoherent relaxation the presolve best case uses.
  best$fixed <- rep(0L, nrow(best))
  best$fixed[home_is_k] <- 2L
  if (!.clinch_la_clinches(st, k, best)) {
    return(.clinch_lookahead_empty(meta))
  }

  .clinch_la_tree(st, k, meta)
}

#' The tree search (Algorithm 1)
#'
#' Depth-first over the window games in `meta` order. At each node: if the
#' fixed outcomes already clinch k, record the leaf and prune downward; if
#' even k's best case from the node (winning everything still undecided)
#' cannot clinch, prune downward; otherwise branch on the next undecided
#' game over its three point classes. Only points feed the qualification
#' check, so the six outcome ranks collapse to three classes (away win /
#' point split / home win) — a three-fold reduction in the leaf space over
#' branching on ranks. Sideways pruning (dropping siblings whose outcomes
#' cannot change the verdict) is deliberately not implemented: it requires
#' the paper's per-team "out of the race" preprocessing, and the full 0-day
#' check at every node already keeps n=1 windows (a handful of games) fast.
#'
#' The tree carries point *classes* in `fixed`; the scenario table refines
#' each decided class to a canonical rank (see .clinch_la_scenario_table).
#'
#' @keywords internal
.clinch_la_tree <- function(st, k, meta) {
  ng <- nrow(meta)
  # `meta` is itself a data.frame; adding a `fixed` column to it makes the
  # node a list-of-columns object, so `$fixed` stays a plain vector.
  root <- meta
  root$fixed <- NA_integer_

  leaves <- list()
  add_leaf <- function(fixed) {
    leaves[[length(leaves) + 1L]] <<- fixed
  }
  stack <- list(list(node = root, g = 1L))

  while (length(stack) > 0L) {
    node <- stack[[length(stack)]]
    stack <- stack[-length(stack)]
    f <- node$node
    g <- node$g

    # Record a leaf that already clinches *before* any pruning: the whole
    # subtree below it clinches too (section 4.3), so pushing it back on the
    # stack would only let the best-case prune below discard it — and that
    # prune credits k with every win but gives the rivals nothing, which is
    # not this leaf's scenario (the rivals may have won the games already
    # decided here).
    if (.clinch_la_clinches(st, k, f)) {
      add_leaf(f$fixed)
      next
    }

    # Downward pruning: even k winning everything still undecided cannot
    # clinch — the whole subtree is dead (section 4.3).
    if (
      g <= ng &&
        !.clinch_la_clinches(st, k, .clinch_la_best_from(f, st$teams[k]))
    ) {
      next
    }

    while (g <= ng && !is.na(f$fixed[g])) {
      g <- g + 1L
    }
    if (g > ng) {
      # All outcomes fixed and k did not clinch: this path yields nothing.
      next
    }

    # Branch on game g over its three point classes.
    for (o in 0:2) {
      f2 <- f
      f2$fixed[g] <- o
      stack[[length(stack) + 1L]] <- list(node = f2, g = g + 1L)
    }
  }

  .clinch_la_consolidate(st, k, meta, leaves)
}

# k's best case with games 1:(g-1) fixed as in `f` and games g:ng won by k
# in regulation (games not involving k are left as-is — the prune only
# needs k's own controllable outcomes fixed in its favour).
.clinch_la_best_from <- function(f, teams_k) {
  best <- f
  mine <- best$HomeTeam == teams_k | best$AwayTeam == teams_k
  undecided <- is.na(best$fixed)
  fix_at <- which(mine & undecided)
  home_wins <- best$HomeTeam[fix_at] == teams_k
  best$fixed[fix_at] <- home_wins * 2L
  best
}

# ---- scenario consolidation ----

#' Merge tree leaves into a minimal disjunctive-normal-form scenario set
#'
#' Each leaf is an outcome assignment that clinches the team. Reporting a
#' leaf verbatim would fix every game the leaf happened to decide, including
#' the ones the clinch does not need — sound, but not the "X clinches if …"
#' form the published scenarios use, and not minimal. Each leaf is therefore
#' reduced to a *minimal* clinching set: drop a decided game whenever the
#' remaining outcomes still clinch. Leaves are deduplicated on the resulting
#' fixed games, and the all-free scenario (nothing needed) is kept as one.
#'
#' @keywords internal
.clinch_la_consolidate <- function(st, k, meta, leaves) {
  if (length(leaves) == 0L) {
    return(.clinch_lookahead_empty(meta))
  }
  ng <- nrow(meta)
  minimal <- lapply(
    leaves,
    .clinch_la_minimise,
    st = st,
    k = k,
    meta = meta,
    ng = ng
  )

  # Deduplicate on the fixed games: two leaves that need the same games in
  # the same outcomes are the same scenario.
  keys <- vapply(
    minimal,
    function(fixed) {
      decided <- which(!is.na(fixed))
      if (length(decided) == 0L) {
        return("free")
      }
      paste(decided, fixed[decided], sep = ":", collapse = ",")
    },
    character(1)
  )
  uniq <- unique(keys)
  out <- vector("list", length(uniq))
  for (u in seq_along(uniq)) {
    rep_fixed <- minimal[[which(keys == uniq[u])[1]]]
    out[[u]] <- .clinch_la_scenario_table(meta, rep_fixed)
  }
  out
}

# Shrink a clinching leaf to a set of games that must hold on their own.
# Games are tried for removal in descending order of the points they award
# the rival, so the outcomes the clinch actually depends on survive longest.
#
# A game is dropped when the leaf still clinches without fixing it; the
# resulting free games are left free, so the scenario covers every outcome of
# those games (a superset of the leaf, hence still a valid scenario).
.clinch_la_minimise <- function(fixed, st, k, meta, ng) {
  out <- fixed
  for (g in rev(seq_len(ng))) {
    if (is.na(out[g])) {
      next
    }
    trial <- out
    trial[g] <- NA_integer_
    if (.clinch_la_clinches(st, k, .clinch_la_node(meta, trial))) {
      out[g] <- NA_integer_
    }
  }
  out
}

# Attach a fixed-outcome vector to the window's game table, the shape
# .clinch_la_clinches() expects.
.clinch_la_node <- function(meta, fixed) {
  out <- meta
  out$fixed <- fixed
  out
}

# One scenario data frame from a leaf's fixed vector: decided games carry
# their outcome rank on both sides (Min = Max), undecided games are free.
# Leaves store point *classes* (0/1/2); each class is refined to a canonical
# rank so consumers see one concrete outcome per decided game.
.clinch_la_scenario_table <- function(meta, fixed) {
  out <- meta
  out$HomeMin <- rep(NA_integer_, nrow(meta))
  out$HomeMax <- rep(NA_integer_, nrow(meta))
  out$AwayMin <- rep(NA_integer_, nrow(meta))
  out$AwayMax <- rep(NA_integer_, nrow(meta))
  for (g in which(!is.na(fixed))) {
    cls <- as.integer(fixed[g])
    hr <- .clinch_la_home_rank(cls)
    out$HomeMin[g] <- hr
    out$HomeMax[g] <- hr
    out$AwayMin[g] <- 5L - hr
    out$AwayMax[g] <- 5L - hr
  }
  out
}

#' Away-side outcome rank for a home-side rank
#'
#' Points are mirrored; the exact OT/SO split within a point class is not
#' modelled, so the canonical representative of each class is used.
#'
#' @keywords internal
.clinch_la_away_rank <- function(home_rank) {
  # Home points by rank: 0,1,1,2,2,2 -> away points 2,1,1,0,0,0.
  c(5L, 4L, 3L, 2L, 1L, 0L)[home_rank + 1L]
}

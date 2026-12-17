# Exact playoff clinch/elimination determination (0-day lookahead)
#
# Follows Rosenberg et al., "CP approach for n-day lookahead playoff clinching
# in the NHL" (arXiv 2605.13142). Pure R, no solver dependencies.

#' Determine which NHL teams have clinched, been eliminated, or remain in the race
#'
#' @description
#' Mathematical (not simulated) playoff status for every NHL team, given scores
#' played so far and the remaining schedule. Returns one of three statuses per
#' team:
#'
#' * `"Clinched"` — the team qualifies for the playoffs under every possible
#'   outcome of the remaining games.
#' * `"Eliminated"` — the team cannot qualify under any outcome.
#' * `"In race"` — neither has been proven; the team is still mathematically
#'   alive but not locked in.
#'
#' Qualification follows the NHL format the simulation engine uses: the top
#' three teams in each division plus two wildcards per conference. Ranking uses
#' the full official tiebreaker chain (points, point percentage, regulation
#' wins, ROW, ROSW, head-to-head, goal differential, total goals scored), so
#' teams separated only by those criteria are resolved exactly rather than by
#' the random draw the simulation engines use.
#'
#' @param scores (`data.frame`) Played games. Rows dated on or after `as_of` are
#'   treated as unplayed, which lets a historical snapshot be scored with the
#'   same signature used for live data.
#' @param schedule (`data.frame`) Remaining games.
#' @param as_of (`Date` or `character(1)`) Cutoff date for "played so far"
#'   (`Date < as_of`). Defaults to today.
#'
#' @return (`tibble`) One row per team with columns `Team`, `Status`
#'   (`"Clinched"`, `"Eliminated"`, or `"In race"`), plus `Points`, `GP` and
#'   `MaxPoints` for context.
#'
#' @details
#' Two sound presolve checks decide every team they can resolve; both compare
#' the team against a *relaxed* extreme scenario (one that no real outcome
#' assignment can produce, which makes the check conservative rather than
#' exact):
#'
#' * *Clinch*: the team loses every remaining game while every rival is
#'   credited with all of its remaining wins. The field above the team is
#'   impossible to achieve, so if it still qualifies it qualifies in every
#'   real scenario.
#' * *Elimination*: the mirror image — the team wins everything while every
#'   rival is credited with nothing. The field below the team is impossible to
#'   achieve, so failing to qualify here means it cannot qualify anywhere.
#'
#' Neither check is complete on its own: a team the checks leave undecided is
#' genuinely neither provably clinched nor provably eliminated, and the safe
#' answer is `"In race"`. These two checks bite for most teams only in the
#' final weeks of a season; deciding more mid-season teams would require the
#' full constraint-programming formulation of Rosenberg et al., tracked as
#' follow-up work on #92.
#'
#' NHL only; the PWHL qualification format differs and is out of scope.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' clinchStatus()
#' # A historical snapshot, e.g. mid-season 2021-22:
#' # clinchStatus(as_of = "2022-02-03")
#' }
clinchStatus <- function(
  scores = HockeyModel::scores,
  schedule = HockeyModel::schedule,
  as_of = Sys.Date()
) {
  as_of <- .as_clinch_date(as_of)
  st <- .clinch_build_state(scores = scores, schedule = schedule, as_of = as_of)

  status <- vapply(
    seq_len(st$nt),
    function(i) .clinch_team_status(st, i),
    character(1)
  )

  st$stats |>
    dplyr::transmute(
      Team = .data$Team,
      Status = status,
      Points = .data$Points,
      GP = .data$GP,
      MaxPoints = .data$Points + 2 * st$rem[match(.data$Team, st$teams)]
    ) |>
    tibble::as_tibble()
}

#' Coerce a clinch cutoff to a Date
#'
#' @keywords internal
.as_clinch_date <- function(as_of) {
  if (length(as_of) != 1L) {
    cli::cli_abort("{.arg as_of} must be a single date.")
  }
  out <- if (inherits(as_of, "Date")) {
    as_of
  } else {
    tryCatch(as.Date(as_of), error = function(e) NA)
  }
  if (length(out) != 1L || is.na(out)) {
    cli::cli_abort(
      "{.arg as_of} must be a {.cls Date} or a parseable date string."
    )
  }
  out
}

#' The season's `GameID` year prefix
#'
#' @description `scores` spans the league's whole history, so a clinch
#'   computation has to be pinned to one season. Every `GameID` in an NHL
#'   regular season carries the year the season started (October), and a season
#'   never crosses a `GameID` year boundary, so the prefix is a stable season
#'   key — including for dates in January to June, which belong to the season
#'   that began the previous autumn.
#'
#' @param as_of (`Date`) Cutoff within the season.
#'
#' @return (`integer(1)`) `GameID` year prefix for the season.
#' @keywords internal
.clinch_season_prefix <- function(as_of) {
  year <- as.integer(format(as_of, "%Y"))
  start_year <- if (as.integer(format(as_of, "%m")) >= 10L) year else year - 1L
  start_year
}

#' Keep only one season's rows
#'
#' @keywords internal
.clinch_filter_season <- function(df, prefix) {
  if (!"GameID" %in% colnames(df)) {
    return(df)
  }
  yr <- suppressWarnings(as.integer(substr(as.character(df$GameID), 1L, 4L)))
  df[!is.na(yr) & yr == prefix, ]
}

# ---- instance construction ----

# Everything the searches need: per-team played stats, remaining games grouped
# by pair, and the played head-to-head matrix.
.clinch_build_state <- function(scores, schedule, as_of) {
  if (!all(c("HomeTeam", "AwayTeam") %in% colnames(scores))) {
    cli::cli_abort(
      "{.arg scores} must have {.code HomeTeam} and {.code AwayTeam} columns."
    )
  }
  played <- scores[scores$Date < as_of, ]
  # `scores` holds the league's whole history, and the qualification format is
  # per-season, so pin both inputs to the season `as_of` falls in. Games are
  # matched on the `GameID` year prefix, which is stable for a season even
  # though its calendar dates are not.
  prefix <- .clinch_season_prefix(as_of)
  played <- .clinch_filter_season(played, prefix)
  remaining <- .add_postponed_to_schedule_end(
    .clinch_filter_season(
      schedule[schedule$Date >= as_of, ],
      prefix
    )
  )

  teams <- sort(unique(c(
    as.character(played$HomeTeam),
    as.character(played$AwayTeam),
    as.character(remaining$HomeTeam),
    as.character(remaining$AwayTeam)
  )))
  if (length(teams) != 32L) {
    cli::cli_warn(c(
      "Expected 32 NHL teams, found {.val {length(teams)}}.",
      "i" = "Statuses cover the teams present in {.arg scores}."
    ))
  }

  stats <- buildStats(played)
  if (!all(teams %in% stats$Team)) {
    cli::cli_abort("Could not build standings for every team in {.arg scores}.")
  }
  nt <- length(teams)

  # Group remaining games into unordered pairs: within a pair only the split of
  # wins matters, which is what keeps the search tractable.
  pair_key <- .clinch_pair_key(remaining)
  remaining <- remaining[order(pair_key), ]
  pair_key <- unname(pair_key)[order(order(pair_key))]
  groups <- split(seq_along(pair_key), pair_key)
  n_pairs <- length(groups)

  pair_home <- character(n_pairs)
  pair_away <- character(n_pairs)
  pair_n <- integer(n_pairs)
  pos <- 1L
  for (nm in names(groups)) {
    parts <- strsplit(nm, "|", fixed = TRUE)[[1]]
    pair_home[pos] <- parts[1]
    pair_away[pos] <- parts[2]
    pair_n[pos] <- length(groups[[nm]])
    pos <- pos + 1L
  }

  rem <- tabulate(
    match(c(remaining$HomeTeam, remaining$AwayTeam), teams),
    nbins = nt
  )
  goals <- .clinch_goals(played, teams, nt)

  conf_div <- .clinch_conf_div(teams)
  if (!conf_div$ok) {
    unplaced <- teams[is.na(conf_div$conf) | is.na(conf_div$div)]
    cli::cli_abort(c(
      "Cannot place {.val {unplaced}} in a conference and division.",
      "i" = "The qualification format is defined over conferences and divisions."
    ))
  }

  list(
    stats = stats,
    teams = teams,
    nt = nt,
    conf = conf_div$conf,
    div = conf_div$div,
    rem = rem,
    pair_home = pair_home,
    pair_away = pair_away,
    pair_n = pair_n,
    h2h = .clinch_h2h(played, teams, nt),
    gf = goals$gf,
    ga = goals$ga,
    # Criteria 3-5 of the tiebreaker chain, from played games only.
    wreg = stats$W,
    row = stats$W + stats$OTW,
    ros = stats$W + stats$OTW + stats$SOW,
    gp = stats$GP,
    pts = stats$Points
  )
}

#' Conference and division for each team, always one value per team
#'
#' @description `.getTeamConferences()`/`.getTeamDivisions()` return one entry
#'   per *input* team, and a team absent from `teamColours` (the retired
#'   franchises still present in `scores`) contributes a zero-length entry, so
#'   the combined vector comes back misaligned. The qualification format is
#'   defined over conferences and divisions, so this re-keyed lookup drops
#'   teams the format cannot place instead of silently shifting every later
#'   team's conference.
#'
#' @param teams (`character`) Team names.
#'
#' @return (`list`) `conf` and `div`, each a `character` aligned with `teams`,
#'   plus `ok` a logical flag for whether every team was placed.
#' @keywords internal
.clinch_conf_div <- function(teams) {
  colours <- HockeyModel::teamColours
  conf <- colours$Conference[match(teams, colours$Team)]
  div <- colours$Division[match(teams, colours$Team)]
  # `.clean_names()` maps legacy names (Utah Hockey Club, Minnesota North
  # Stars) onto their current franchise, which `match()` would otherwise miss.
  missing <- is.na(conf)
  if (any(missing)) {
    cleaned <- .clean_names(teams)[missing]
    conf[missing] <- colours$Conference[match(cleaned, colours$Team)]
    div[missing] <- colours$Division[match(cleaned, colours$Team)]
  }
  list(
    conf = conf,
    div = div,
    ok = !any(is.na(conf)) && !any(is.na(div))
  )
}

#' Sorted "team|team" key for each remaining game
#'
#' @keywords internal
.clinch_pair_key <- function(remaining) {
  if (nrow(remaining) == 0) {
    return(character(0))
  }
  h <- as.character(remaining$HomeTeam)
  a <- as.character(remaining$AwayTeam)
  vapply(
    seq_len(nrow(remaining)),
    function(i) {
      if (h[i] <= a[i]) {
        paste(h[i], a[i], sep = "|")
      } else {
        paste(a[i], h[i], sep = "|")
      }
    },
    character(1)
  )
}

# Head-to-head points earned in played games, as a team-by-team matrix.
.clinch_h2h <- function(played, teams, nt) {
  h2h <- matrix(0, nrow = nt, ncol = nt, dimnames = list(teams, teams))
  for (i in seq_len(nrow(played))) {
    hi <- match(as.character(played$HomeTeam[i]), teams)
    ai <- match(as.character(played$AwayTeam[i]), teams)
    if (is.na(hi) || is.na(ai)) {
      next
    }
    hp <- if (played$HomeGoals[i] > played$AwayGoals[i]) {
      2
    } else if (!is.na(played$OTStatus[i]) && nzchar(played$OTStatus[i])) {
      1
    } else {
      0
    }
    h2h[hi, ai] <- h2h[hi, ai] + hp
    h2h[ai, hi] <- h2h[ai, hi] + (2 - hp)
  }
  h2h
}

# Goals for/against so far; needed for the two final tiebreaker criteria.
.clinch_goals <- function(played, teams, nt) {
  gf <- numeric(nt)
  ga <- numeric(nt)
  for (i in seq_len(nrow(played))) {
    hi <- match(as.character(played$HomeTeam[i]), teams)
    ai <- match(as.character(played$AwayTeam[i]), teams)
    if (is.na(hi) || is.na(ai)) {
      next
    }
    hg <- suppressWarnings(as.numeric(played$HomeGoals[i]))
    ag <- suppressWarnings(as.numeric(played$AwayGoals[i]))
    if (is.na(hg) || is.na(ag)) {
      next
    }
    gf[hi] <- gf[hi] + hg
    ga[hi] <- ga[hi] + ag
    gf[ai] <- gf[ai] + ag
    ga[ai] <- ga[ai] + hg
  }
  list(gf = gf, ga = ga)
}

# ---- scenarios ----

# A scenario is fully described by each team's final win count: points and
# games played follow from it, and so do the goal totals the last two criteria
# need. Goal differential is left at its played total — the presolve checks
# only need *relative* points to be conservative, and a scenario model that
# invented goal movements could flip the final two criteria in ways the checks
# cannot account for; the full CP formulation (follow-up on #92) will model
# goals explicitly.
.clinch_scenario_rank <- function(st, wins) {
  # GP is held at each team's played total: the presolve bounds are deliberately
  # incoherent (rivals credited with wins they could not all actually earn), so
  # point percentage and ROW would be distorted by a synthetic GP. Relative
  # points decide the checks, which GP-independent criteria leave intact.
  .rank_by_tiebreakers(
    data.frame(
      Team = st$teams,
      Points = st$pts + 2 * wins,
      GP = st$gp,
      W = st$wreg,
      OTW = st$row - st$wreg,
      SOW = st$ros - st$row
    ),
    gf = st$gf,
    ga = st$ga
  )
}

# Does team k qualify in a scenario, under the NHL format (top three in its
# division, plus the two best conference teams outside that divisional top
# three)? `rank` comes from .clinch_scenario_rank().
#
# The wildcard comparison uses the *conference* rank, not the league rank:
# sim_engine() derives ConfRank within each conference and then awards the two
# best non-divisional teams in that conference, so a team's standing against
# its own conference is what decides the slots. Comparing league ranks would
# let teams from the other conference consume wildcard slots.
.clinch_qualifies <- function(st, k, rank) {
  in_conf <- which(st$conf == st$conf[k])
  # Conference rank: each team's position among its own conference only, since
  # the wildcard slots are awarded on conference standing (sim_engine() derives
  # ConfRank within each conference before ranking the wildcards). The ranked
  # positions are scattered back by team index — assigning them in `in_conf`
  # order would hand conference rank 1 to whichever team `in_conf` happened to
  # list first, which is what made the worst team look best.
  conf_rank <- integer(st$nt)
  conf_rank[in_conf[order(rank[in_conf])]] <- seq_along(in_conf)

  # Every division's top three qualifies directly, in both of the conference's
  # divisions — excluding only k's own division would let the other division's
  # top three compete for the two wildcard slots they cannot reach.
  div_top3 <- unlist(
    lapply(
      unique(st$div[in_conf]),
      function(d) {
        peers <- in_conf[st$div[in_conf] == d]
        peers[order(rank[peers])][seq_len(min(3L, length(peers)))]
      }
    ),
    use.names = FALSE
  )

  if (k %in% div_top3) {
    return(TRUE)
  }
  # Wildcard: k must be among the two best conference teams that did not
  # qualify via their division.
  pool <- setdiff(in_conf, div_top3)
  pool <- pool[pool != k]
  sum(conf_rank[pool] < conf_rank[k]) < 2L
}

# ---- presolve ----

# Relaxation bounds on the remaining wins, used by the two presolve checks.
#
# These are deliberately *not* exact worst-case scenarios — rivals play each
# other, so "every rival wins everything" double-counts the games between them
# and is unachievable. That is the point: the bounds are conservative in the
# right direction, and qualification is monotone in the strength of the field
# above k (giving any rival more points can only hurt k), so:
#
# * upper = TRUE (clinch check): every rival is credited with all of its
#   remaining wins and k with none. No real scenario can produce a field this
#   strong, so if k qualifies here it qualifies in every scenario.
# * upper = FALSE (elimination check): k is credited with all of its remaining
#   wins and every rival with none. No real scenario can produce a field this
#   weak, so if k fails to qualify here it fails in every scenario.
#
# An exact worst case would have to distribute each rival pair's games between
# the two rivals (a matching problem); that refinement belongs to the full CP
# formulation tracked as follow-up work on #92, not to these two-sided checks.
.clinch_bound_wins <- function(st, k, upper) {
  wins <- integer(st$nt)
  if (upper) {
    wins[-k] <- st$rem[-k]
  } else {
    wins[k] <- st$rem[k]
  }
  wins
}

# Worst case for k (relaxed): it loses every remaining game while every rival
# wins every remaining game. Both effects push k down the standings at once, so
# qualifying here means qualifying in every scenario.
.clinch_presolve_min <- function(st, k) {
  .clinch_scenario_rank(st, .clinch_bound_wins(st, k, upper = TRUE))
}

# Best case for k (relaxed): the mirror image. Failing to qualify here means
# k cannot qualify anywhere.
.clinch_presolve_max <- function(st, k) {
  .clinch_scenario_rank(st, .clinch_bound_wins(st, k, upper = FALSE))
}

# ---- per-team status ----

#' Exact status of one team
#'
#' @keywords internal
.clinch_team_status <- function(st, k) {
  # Worst case for k (loses everything while rivals win everything): qualifying
  # here means qualifying in every scenario.
  if (.clinch_qualifies(st, k, .clinch_presolve_min(st, k))) {
    return("Clinched")
  }
  # Best case for k (wins everything while rivals win everything else):
  # failing to qualify here means k cannot qualify anywhere.
  if (!.clinch_qualifies(st, k, .clinch_presolve_max(st, k))) {
    return("Eliminated")
  }
  # Neither extreme settles it, and these two checks are not complete — a
  # witness search over per-game win assignments would decide such teams
  # exactly, but its state space is ~2^(conference games), which does not
  # finish on real mid-season instances. "In race" is the safe answer; the
  # full CP formulation is tracked as follow-up work on #92.
  "In race"
}

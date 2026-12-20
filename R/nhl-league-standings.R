# NHL league standings/points table construction

#' Rank teams by the NHL standings tiebreakers
#'
#' @description Orders `nrow(df)` teams using the official criteria — points,
#'   point percentage (points / games played), regulation wins (`ROW`),
#'   regulation/OT/SO wins (`ROSW`), and head-to-head points among tied clubs
#'   (#94) — with a random draw as the final tie-break so exact ties get a
#'   stable-per-run order. Shared by `buildStats()` and `sim_engine()` so both
#'   simulation engines rank teams identically (#71); the PWHL engine uses it
#'   too, since the PWHL procedure follows the same criterion order.
#'
#' @param df (`data.frame`) One row per team, with columns `Points`, `GP`,
#'   `W` (regulation wins), `OTW`, and `SOW`. A `Team` column is also required
#'   when head-to-head points must be computed from `games`.
#' @param games (`data.frame` or `NULL`) One row per game between teams in
#'   `df`, with columns `HomeTeam`, `AwayTeam`, `Date`, and the points each
#'   side earned in that game under the relevant league's scoring system
#'   (`home_points`, `away_points`). When supplied, head-to-head points are
#'   used to separate teams tied on every other criterion: for a two-way tie
#'   this is points earned against each other (excluding the first meeting at
#'   the venue that hosted the extra game when the number of meetings is odd),
#'   and for larger ties the percentage of available points among themselves.
#' @param h2h (`numeric` or `NULL`) Pre-computed head-to-head values, one per
#'   row of `df`. Used as-is in place of `games`; supplied by `sim_engine()`,
#'   which sums per-game result vectors directly to avoid materializing a
#'   games-by-sims table. Ignored when `NULL`.
#' @param gf (`numeric` or `NULL`) Total goals scored, one per row of `df`.
#'   With `ga`, inserts the two final official criteria — goal differential and
#'   total goals scored (#108) — between head-to-head and the random draw. Both
#'   must be supplied together; `NA` entries are treated as 0. When both are
#'   `NULL` the order is bit-identical to the five-criterion path.
#' @param ga (`numeric` or `NULL`) Total goals against, one per row of `df`. See
#'   `gf`.
#' @return (`integer`) A vector of ranks, one per row, where 1 is best.
#' @keywords internal
.rank_by_tiebreakers <- function(
  df,
  games = NULL,
  h2h = NULL,
  gf = NULL,
  ga = NULL
) {
  n <- nrow(df)
  points <- df$Points
  gp <- df$GP
  w <- df$W
  row_wins <- w + df$OTW
  rosow <- w + df$OTW + df$SOW

  # Goal criteria (#108): goal differential then total goals scored, inserted
  # between head-to-head and the random draw. NA goals count as 0 so a partial
  # table still ranks; both NULL keeps today's five-criterion order exactly.
  has_goals <- !is.null(gf) && !is.null(ga)
  goal_diff <- gfv <- NULL
  if (has_goals) {
    gf0 <- ifelse(is.na(gf), 0, gf)
    ga0 <- ifelse(is.na(ga), 0, ga)
    goal_diff <- gf0 - ga0
    gfv <- gf0
  }

  # One numeric column per criterion, so "tied on all five" reduces to a
  # single duplicate-row test. A matrix is used (not a packed integer) so the
  # comparison stays exact for fractional point percentages.
  crit <- cbind(points, points / gp, w, row_wins, rosow)

  # Each criterion is a separate order() argument; the random draw only breaks
  # ties that survive every criterion above it.
  ord <- list(-points, -crit[, 2], -w, -row_wins, -rosow)

  # The outer order() in every return path converts "which team goes where"
  # into each row's rank (1 = best); a bare single order would return positions.

  if (!is.null(games)) {
    h2h <- .compute_h2h_points(df, games)
  } else if (is.null(h2h)) {
    # No H2H data: exact ties fall through to the random draw below. The goal
    # criteria (#108) are appended before that draw when available.
    if (has_goals) {
      ord <- c(ord, list(-goal_diff, -gfv))
    }
    return(order(do.call(order, c(ord, list(stats::runif(n))))))
  }

  # Fast path: no two teams tie on all five criteria, so head-to-head is never
  # consulted and no random draw is needed (deterministic order). This skips
  # both the H2H computation and a per-row uniform for every simulation that
  # has no ties — the common case at league scale. Goal criteria are appended
  # when supplied, so teams separated by goals alone still get a fixed order.
  if (!anyDuplicated(crit)) {
    if (has_goals) {
      ord <- c(ord, list(-goal_diff, -gfv))
    }
    return(order(do.call(order, ord)))
  }

  # A duplicate on the first five criteria means head-to-head is consulted
  # before the goal criteria — the official order is H2H (criterion 5), then
  # goal differential and total goals (6–7). The random draw only breaks ties
  # that survive all of it, so tied teams don't always rank in input order.
  ord <- c(ord, list(-h2h))
  if (has_goals) {
    ord <- c(ord, list(-goal_diff, -gfv))
  }
  order(do.call(order, c(ord, list(stats::runif(n)))))
}

#' Compute head-to-head points from a games table
#'
#' @description One value per row of `df`: for a two-way tie this is points
#'   earned against each other; for larger ties the percentage of available
#'   points among themselves. Both exclude odd meetings (the first game at the
#'   venue that hosted the extra meeting), matching the NHL/PWHL procedure (#94).
#' @param df (`data.frame`) One row per team, with `Team`, `Points`, `GP`, `W`,
#'   `OTW`, and `SOW`.
#' @param games (`data.frame`) One row per game, with `HomeTeam`, `AwayTeam` and
#'   the points each side earned in that game (`home_points`, `away_points`).
#' @return (`numeric`) Head-to-head value per team, one per row of `df`, named
#'   by team.
#' @keywords internal
.compute_h2h_points <- function(df, games) {
  n <- nrow(df)
  # Named by team so consumers can look values up directly.
  h2h <- stats::setNames(rep(0, n), df$Team)
  gi <- match(games$HomeTeam, df$Team)
  gj <- match(games$AwayTeam, df$Team)

  # H2H only separates teams tied on every criterion above, so the group key
  # (the five criteria) partitions the teams into independent tie groups. Each
  # team gets one numeric index (packed with safe powers of ten: points <= ~480,
  # GP and win counts <= ~82), so no string allocation is needed; a factor over
  # all rows keeps each row's own index even when several teams share a key.
  grp <- factor(
    df$Points +
      1e3 * df$GP +
      1e6 * df$W +
      1e9 * (df$W + df$OTW) +
      1e12 * (df$W + df$OTW + df$SOW)
  )

  for (g in split(seq_len(n), grp)) {
    if (length(g) < 2L) {
      next
    }
    members <- df$Team[g]

    # Games played between pairs of clubs inside this tie group.
    idx <- seq_len(nrow(games))[
      vapply(
        seq_len(nrow(games)),
        function(k) {
          games$HomeTeam[k] %in% members && games$AwayTeam[k] %in% members
        },
        logical(1)
      )
    ]

    earned <- rep(0, length(g)) # H2H points per member from kept meetings
    # Points on offer in each kept meeting; the multi-way denominator. Both
    # are built only from kept (non-odd) meetings so the official "not
    # including any odd games" exclusion applies to numerator and denominator.
    available <- rep(0, length(g))
    # Outer stops at length-1: seq(n+1, n) returns c(n+1, n), not empty.
    for (ti in seq_len(length(members) - 1L)) {
      for (tj in seq(ti + 1L, length(members))) {
        pi <- g[ti]
        pj <- g[tj]
        pair_idx <- idx[(gi == pi & gj == pj) | (gi == pj & gj == pi)]
        if (length(pair_idx) == 0L) {
          next
        }

        # Odd number of meetings: drop the first game played in the city
        # that hosted the extra meeting (NHL/PWHL procedure). A single
        # meeting is dropped entirely, leaving both sides at 0 H2H points.
        if (length(pair_idx) %% 2L == 1L) {
          venue <- games$HomeTeam[pair_idx] # a game's "city" is its home team's
          extra_city <- names(which.max(table(venue)))
          first_at_extra <- pair_idx[venue == extra_city]
          if (length(first_at_extra) > 0L) {
            # Earliest by Date when dates are available; row order otherwise.
            chronology <- games$Date[pair_idx]
            if (is.null(chronology)) {
              chronology <- pair_idx
            }
            # which.min() yields a position within `first_at_extra`, so the
            # dropped game is looked up there — indexing `pair_idx` directly
            # would remove an unrelated meeting.
            drop_pos <- which.min(chronology[match(first_at_extra, pair_idx)])
            pair_idx <- setdiff(pair_idx, first_at_extra[drop_pos])
          }
        }

        for (k in pair_idx) {
          available[ti] <- available[ti] +
            games$home_points[k] +
            games$away_points[k]
          available[tj] <- available[tj] +
            games$home_points[k] +
            games$away_points[k]
          h <- games$HomeTeam[k]
          earned[ti] <- earned[ti] +
            ifelse(
              h == members[ti],
              games$home_points[k],
              games$away_points[k]
            )
          earned[tj] <- earned[tj] +
            ifelse(
              h == members[ti],
              games$away_points[k],
              games$home_points[k]
            )
        }
      }
    }

    # Percentage of available points among themselves for multi-way ties;
    # two-way groups compare raw points directly (equal denominators). The
    # denominator is the actual points on offer in each kept meeting, so this
    # is correct under any scoring system.
    if (length(g) > 2L) {
      earned[available > 0] <- earned[available > 0] /
        available[available > 0]
    }

    h2h[g] <- earned
  }

  h2h
}

#' Build Stats Table
#'
#' @param scores scores to use to build stats table
#'
#' @return a stats table (as tibble)
#' @keywords internal
buildStats <- function(scores) {
  scores <- droplevels(scores)
  teamlist <- sort(unique(c(
    as.character(scores$HomeTeam),
    as.character(scores$AwayTeam)
  )))

  # remainderSeasonDC(nsims=10, cores=1, scores=scor, schedule = sched, regress = TRUE) testing passes results instead of home & Away goals
  if ("HomeGoals" %in% colnames(scores)) {
    # Rows without scores (odd inputs; #108) would be dropped from the goal
    # comparisons below, so synthesize minimal scorelines consistent with their
    # Result code — real rows pass through unchanged, and the synthetic lines
    # also carry a defensible contribution to GF/GA.
    no_goals <- is.na(scores$HomeGoals) | is.na(scores$AwayGoals)
    if (any(no_goals)) {
      res <- scores$Result
      have_res <- no_goals & !is.na(res)
      scores$HomeGoals[have_res] <- dplyr::case_when(
        res == 1 ~ 1L,
        res %in% c(0.75, 0.6) ~ 2L,
        res %in% c(0.4, 0.25) ~ 1L,
        TRUE ~ 0L
      )[have_res]
      scores$AwayGoals[have_res] <- dplyr::case_when(
        res == 0 ~ 1L,
        res %in% c(0.4, 0.25) ~ 2L,
        res %in% c(0.75, 0.6) ~ 1L,
        TRUE ~ 0L
      )[have_res]
      # The W/OTW/SOW counts key off OTStatus as well; without it a synthetic
      # 2-1 line would match no branch and drop the game from every tally.
      scores$OTStatus[no_goals] <- dplyr::case_when(
        res %in% c(0.75, 0.25) ~ "OT",
        res %in% c(0.6, 0.4) ~ "SO",
        TRUE ~ ""
      )[no_goals]
    }

    tmp1 <- scores |>
      dplyr::group_by(.data$HomeTeam) |>
      dplyr::summarise(
        GP = dplyr::n(),
        W = sum(.data$HomeGoals > .data$AwayGoals & .data$OTStatus == ""),
        OTW = sum(.data$HomeGoals > .data$AwayGoals & .data$OTStatus == "OT"),
        SOW = sum(.data$HomeGoals > .data$AwayGoals & .data$OTStatus == "SO"),
        OTL = sum(.data$HomeGoals < .data$AwayGoals & .data$OTStatus == "OT"),
        SOL = sum(.data$HomeGoals < .data$AwayGoals & .data$OTStatus == "SO"),
        L = sum(.data$HomeGoals < .data$AwayGoals & .data$OTStatus == ""),
        P = as.numeric(
          .data$W * 2 + .data$OTW * 2 + .data$SOW * 2 + .data$OTL + .data$SOL
        ),
        # Goals feed the goal-differential / total-goals tiebreakers (#108);
        # dropped from the output table before it is returned. na.rm keeps one
        # scoreless played row from zeroing a whole team's tally.
        GF = sum(.data$HomeGoals, na.rm = TRUE),
        GA = sum(.data$AwayGoals, na.rm = TRUE)
      ) |>
      dplyr::ungroup()
    tmp2 <- scores |>
      dplyr::group_by(.data$AwayTeam) |>
      dplyr::summarise(
        GP = dplyr::n(),
        W = sum(.data$AwayGoals > .data$HomeGoals & .data$OTStatus == ""),
        OTW = sum(.data$AwayGoals > .data$HomeGoals & .data$OTStatus == "OT"),
        SOW = sum(.data$AwayGoals > .data$HomeGoals & .data$OTStatus == "SO"),
        OTL = sum(.data$AwayGoals < .data$HomeGoals & .data$OTStatus == "OT"),
        SOL = sum(.data$AwayGoals < .data$HomeGoals & .data$OTStatus == "SO"),
        L = sum(.data$AwayGoals < .data$HomeGoals & .data$OTStatus == ""),
        P = as.numeric(
          .data$W * 2 + .data$OTW * 2 + .data$SOW * 2 + .data$OTL + .data$SOL
        ),
        # na.rm as in the home block above (#108).
        GF = sum(.data$AwayGoals, na.rm = TRUE),
        GA = sum(.data$HomeGoals, na.rm = TRUE)
      ) |>
      dplyr::ungroup()
  } else if ("Result" %in% colnames(scores)) {
    tmp1 <- scores |>
      dplyr::group_by(.data$HomeTeam) |>
      dplyr::summarise(
        GP = dplyr::n(),
        W = sum(.data$Result == 1),
        OTW = sum(.data$Result == 0.75),
        SOW = sum(.data$Result == 0.60),
        SOL = sum(.data$Result == 0.40),
        OTL = sum(.data$Result == 0.25),
        L = sum(.data$Result == 0),
        P = as.numeric(
          .data$W * 2 + .data$OTW * 2 + .data$SOW * 2 + .data$OTL + .data$SOL
        )
      ) |>
      dplyr::ungroup()
    tmp2 <- scores |>
      dplyr::group_by(.data$AwayTeam) |>
      dplyr::summarise(
        GP = dplyr::n(),
        W = sum(.data$Result == 0),
        OTW = sum(.data$Result == 0.25),
        SOW = sum(.data$Result == 0.40),
        SOL = sum(.data$Result == 0.60),
        OTL = sum(.data$Result == 0.75),
        L = sum(.data$Result == 1),
        P = as.numeric(
          .data$W * 2 + .data$OTW * 2 + .data$SOW * 2 + .data$OTL + .data$SOL
        )
      ) |>
      dplyr::ungroup()
  } else {
    stop("Scores must contain home & away goal info or result info.")
  }

  team_stats <- data.frame(
    Team = teamlist,
    GP = tmp1$GP + tmp2$GP,
    Points = tmp1$P + tmp2$P,
    W = tmp1$W + tmp2$W,
    L = tmp1$L + tmp2$L,
    OTL = tmp1$OTL + tmp2$OTL,
    OTW = tmp1$OTW + tmp2$OTW,
    SOL = tmp1$SOL + tmp2$SOL,
    SOW = tmp1$SOW + tmp2$SOW,
    stringsAsFactors = FALSE
  )

  # Per-game points for the head-to-head tiebreaker (#94); NHL games always
  # award 2 points in total, so the away side's share is the complement.
  if ("HomeGoals" %in% colnames(scores)) {
    home_points <- ifelse(
      scores$HomeGoals > scores$AwayGoals,
      2L,
      ifelse(scores$OTStatus != "", 1L, 0L)
    )
  } else {
    home_points <- ifelse(
      scores$Result >= 0.6,
      2L,
      ifelse(scores$Result > 0, 1L, 0L)
    )
  }
  # Odd-meeting exclusion orders games chronologically; row order is the time
  # proxy when no dates are supplied (synthetic fixtures).
  game_date <- if (!is.null(scores$Date)) scores$Date else seq_len(nrow(scores))
  h2h_games <- data.frame(
    HomeTeam = as.character(scores$HomeTeam),
    AwayTeam = as.character(scores$AwayTeam),
    Date = game_date,
    home_points = home_points,
    away_points = 2L - home_points
  )

  # Goal criteria for the tiebreaker (#108): computed only when goal columns
  # exist (the Result-only branch has no goals, so both stay NULL and the
  # criteria are inert). They feed Rank but never appear in the output.
  gf_col <- ga_col <- NULL
  if ("GF" %in% names(tmp1)) {
    gf_col <- tmp1$GF + tmp2$GF
    ga_col <- tmp1$GA + tmp2$GA
  }

  # Ranked before the lazy pipeline: the tiebreaker reads whole columns and
  # returns a per-row vector, which dtplyr's scalar mutate can't recycle.
  team_stats$Rank <- .rank_by_tiebreakers(
    team_stats,
    games = h2h_games,
    gf = gf_col,
    ga = ga_col
  )

  team_stats <- team_stats |>
    dtplyr::lazy_dt() |>
    dplyr::mutate(
      Conf = .getTeamConferences(.data$Team), # convenience data, dropped later
      Div = .getTeamDivisions(.data$Team)
    ) |>
    dplyr::group_by(.data$Conf) |>
    dplyr::mutate(ConfRank = rank(.data$Rank, ties.method = "random")) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data$Div) |>
    dplyr::mutate(DivRank = rank(.data$Rank, ties.method = "random")) |>
    dplyr::ungroup() |>
    dplyr::mutate(Playoffs = ifelse(.data$DivRank <= 3, 1, 0)) |>
    dplyr::group_by(.data$Conf, .data$Playoffs) |>
    dplyr::mutate(
      Playoffs = ifelse(
        .data$Rank %in% utils::head(sort(.data$Rank), 2),
        1,
        .data$Playoffs
      )
    ) |> # Mark the two best-ranked non-divisional teams per conference as wildcards (#70)
    dplyr::ungroup() |>
    dplyr::select(-"Conf", -"Div") |>
    tibble::as_tibble()

  return(team_stats)
}

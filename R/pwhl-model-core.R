# PWHL model core: Dixon-Coles fitting, parameter parsing, season-state helpers, and season simulation

#' Add `Result` column to PWHL scores
#'
#' @description Converts the `HomeGoals`, `AwayGoals`, and `OTStatus` columns
#'   of a PWHL scores data frame into the numeric `Result` encoding used by the
#'   Dixon-Coles model (same scale as [HockeyModel::scores]):
#'   1 = home regulation win, 0.75 = home OT win, 0.6 = home SO win,
#'   0.4 = away SO win, 0.25 = away OT win, 0 = away regulation win.
#'
#' @param scores (`data.frame`) PWHL scores as returned by [getPWHLScores()].
#'
#' @returns The same data frame with an added `Result` column.
#' @keywords internal
.pwhl_add_result <- function(scores) {
  scores$Result <- dplyr::case_when(
    scores$HomeGoals > scores$AwayGoals & scores$OTStatus == "" ~ 1,
    scores$HomeGoals > scores$AwayGoals & scores$OTStatus == "OT" ~ 0.75,
    scores$HomeGoals > scores$AwayGoals & scores$OTStatus == "SO" ~ 0.6,
    scores$HomeGoals < scores$AwayGoals & scores$OTStatus == "SO" ~ 0.4,
    scores$HomeGoals < scores$AwayGoals & scores$OTStatus == "OT" ~ 0.25,
    scores$HomeGoals < scores$AwayGoals & scores$OTStatus == "" ~ 0,
    TRUE ~ 0.5 # Somehow a tie?
  )
  scores
}


#' Update PWHL Dixon-Coles parameters
#'
#' @description Fits the Dixon-Coles model to PWHL scores data and returns (and
#'   optionally saves) the five model parameters: `pwhl_m`, `pwhl_rho`,
#'   `pwhl_beta`, `pwhl_eta`, and `pwhl_k`.
#'
#' @param scores (`data.frame`) PWHL game scores. Defaults to
#'   [HockeyModel::pwhlScores].
#' @param currentDate (`Date`) Reference date for time-weighting. Defaults to
#'   today.
#' @param xi (`double(1)`) Logistic slope for within-season time-decay
#'   weighting.  Defaults to [DC_XI_PWHL].
#' @param upsilon (`double(1)`) Logistic midpoint (days) for within-season
#'   time-decay weighting.  Defaults to [DC_UPSILON_PWHL].
#' @param nu (`double(1)`) Cross-season discounting exponent.  Defaults to
#'   [DC_NU_PWHL] (1), which provides moderate discounting of older seasons to
#'   account for PWHL expansion-draft roster churn.  See [.DCweights()] for
#'   details.
#' @param save_data (`logical(1)`) If `TRUE` and `usethis` is installed, writes
#'   the parameters as package data objects.
#'
#' @returns A named list with elements `m`, `rho`, `beta`, `eta`, and `k`.
#' @keywords internal
.update_dc_pwhl <- function(
  scores = HockeyModel::pwhlScores,
  currentDate = Sys.Date(),
  xi = DC_XI_PWHL,
  upsilon = DC_UPSILON_PWHL,
  nu = DC_NU_PWHL,
  save_data = TRUE
) {
  if (!is.Date(currentDate)) {
    cli::cli_abort("{.arg currentDate} must be a Date or date-like value.")
  }
  if (nrow(scores) == 0) {
    cli::cli_abort(
      "No PWHL scores to fit. Run {.fn updatePWHLScoresAPI} first."
    )
  }

  scores <- scores[scores$GameStatus == "Final", ]
  if (nrow(scores) == 0) {
    cli::cli_abort("No finalised PWHL games found in {.arg scores}.")
  }

  scores <- .pwhl_add_result(scores)

  if (currentDate != Sys.Date()) {
    currentDate <- as.Date(currentDate)
    scores <- scores[scores$Date < currentDate, ]
    save_data <- FALSE
  }

  cli::cli_inform("Fitting PWHL Dixon-Coles model (m)...")
  pwhl_m <- getM(
    scores = scores,
    currentDate = currentDate,
    xi = xi,
    upsilon = upsilon,
    nu = nu
  )

  cli::cli_inform("Solving for PWHL low-scoring games (rho)...")
  pwhl_rho <- getRho(m = pwhl_m, scores = scores)

  cli::cli_inform("Fitting PWHL tie-game enhancement (beta, eta, k)...")
  pwhl_params <- getWeibullParams(m = pwhl_m, rho = pwhl_rho, scores = scores)
  pwhl_beta <- pwhl_params$beta
  pwhl_eta <- pwhl_params$eta
  pwhl_k <- pwhl_params$k

  if (save_data && requireNamespace("usethis", quietly = TRUE)) {
    suppressMessages(usethis::use_data(
      pwhl_m,
      pwhl_rho,
      pwhl_beta,
      pwhl_eta,
      pwhl_k,
      overwrite = TRUE
    ))
  }

  list(
    m = pwhl_m,
    rho = pwhl_rho,
    beta = pwhl_beta,
    eta = pwhl_eta,
    k = pwhl_k
  )
}


#' Parse PWHL Dixon-Coles parameter list
#'
#' @description Like [.parse_dc_params()] but falls back to the PWHL-specific
#'   package data objects (`pwhl_m`, `pwhl_rho`, `pwhl_beta`, `pwhl_eta`,
#'   `pwhl_k`) instead of the NHL ones.
#'
#' @param params (`list` or `NULL`) Candidate parameters, optionally nested
#'   under a `params` key.
#'
#' @returns A named list with elements `m`, `rho`, `beta`, `eta`, and `k`.
#' @keywords internal
.parse_pwhl_dc_params <- function(params = NULL) {
  .parse_dc_params(
    params,
    defaults = list(
      m = HockeyModel::pwhl_m,
      rho = HockeyModel::pwhl_rho,
      beta = HockeyModel::pwhl_beta,
      eta = HockeyModel::pwhl_eta,
      k = HockeyModel::pwhl_k
    )
  )
}


#' Update the PWHL model
#'
#' @description Fetches the latest PWHL schedule and scores then re-fits the
#'   Dixon-Coles model parameters. Returns a list with `scores`, `schedule`,
#'   and `params` — the same shape as [updateModel()].
#'
#' @param save_data (`logical(1)`) Whether to persist the updated data and
#'   model parameters as package data.
#'
#' @returns A named list with elements `scores`, `schedule`, and `params`.
#' @keywords internal
.update_model_pwhl <- function(save_data = TRUE) {
  cli::cli_inform("Updating PWHL Schedule")
  schedule <- updatePWHLScheduleAPI(save_data = save_data)

  cli::cli_inform("Updating PWHL Scores")
  scores <- updatePWHLScoresAPI(
    schedule = schedule,
    save_data = save_data
  )

  cli::cli_inform("Refitting PWHL Model Parameters")
  params <- .update_dc_pwhl(scores = scores, save_data = save_data)

  list(
    scores = scores,
    schedule = schedule,
    params = params
  )
}


# ── Season-state helpers ──────────────────────────────────────────────────────

#' Is there an active PWHL season?
#'
#' @description Returns `TRUE` if `date` falls within the first and last game
#'   dates recorded in `schedule`, i.e. the PWHL season has started but not
#'   yet finished.
#'
#' @param date (`Date`) Date to test. Defaults to today.
#' @param schedule (`data.frame`) PWHL schedule. Defaults to
#'   [HockeyModel::pwhlSchedule].
#'
#' @returns `logical(1)`.
#' @export
pwhl_in_season <- function(
  date = Sys.Date(),
  schedule = HockeyModel::pwhlSchedule
) {
  if (!inherits(date, "Date")) {
    cli::cli_abort("{.arg date} must be a Date object, not a {class(date)}.")
  }
  if (nrow(schedule) == 0) {
    return(FALSE)
  }
  date >= min(schedule$Date) && date <= max(schedule$Date)
}


#' PWHL season start date
#'
#' @param schedule (`data.frame`) PWHL schedule. Defaults to
#'   [HockeyModel::pwhlSchedule].
#'
#' @returns (`Date`) First game date in the schedule, or `NA` if empty.
#' @keywords internal
.pwhl_season_start_date <- function(schedule = HockeyModel::pwhlSchedule) {
  if (nrow(schedule) == 0) {
    return(as.Date(NA_character_))
  }
  regular_season <- schedule[schedule$GameType == "R", ]
  if (nrow(regular_season) == 0) {
    return(as.Date(NA_character_))
  }
  min(regular_season$Date, na.rm = TRUE)
}


# ── PWHL Season Simulation ────────────────────────────────────────────────────

#' Simulate the remainder of the PWHL season (loopless)
#'
#' @description Runs Monte Carlo simulations of the remaining PWHL regular
#'   season and returns per-team season summary statistics.
#'
#' @param nsims (`integer(1)`) Number of simulations to run.
#' @param scores (`data.frame`) PWHL scores. Defaults to
#'   [HockeyModel::pwhlScores].
#' @param schedule (`data.frame`) PWHL schedule. Defaults to
#'   [HockeyModel::pwhlSchedule].
#' @param params (`list` or `NULL`) PWHL DC parameter list.
#' @param odds_table (`data.frame` or `NULL`) Pre-computed odds table. If
#'   `NULL`, computed via [remainderSeasonDC()].
#'
#' @returns A named list with:
#'   * `summary_results` – per-team season statistics (means, SDs, playoff
#'     odds)
#'   * `raw_results` – one row per team per simulation, thinned to the four
#'     columns read downstream (`SimNo`, `Team`, `Points`, `Rank`); all other
#'     per-sim columns are consumed by the summarisation and dropped so the
#'     parent's largest transient is freed (#90)
#' @export
pwhl_loopless_sim <- function(
  nsims = 1e4,
  scores = HockeyModel::pwhlScores,
  schedule = HockeyModel::pwhlSchedule,
  params = NULL,
  odds_table = NULL
) {
  params <- .parse_pwhl_dc_params(params)

  scores_rs <- scores[scores$GameType == "R", ]
  season_start <- .pwhl_season_start_date(schedule)

  if (is.na(season_start)) {
    cli::cli_abort(
      "Cannot simulate PWHL season: no regular-season games found in {.arg schedule}."
    )
  }

  n_teams <- length(unique(c(scores_rs$HomeTeam, scores_rs$AwayTeam)))
  if (n_teams < 4) {
    cli::cli_abort(
      "Cannot simulate PWHL playoffs: fewer than 4 teams found in scores \\
      (need at least 4 for semi-finals). Got {n_teams}."
    )
  }

  if (is.null(odds_table)) {
    # PWHL schedule has no postponed games, so regression is not needed here.
    odds_table <- remainderSeasonDC(
      scores = scores_rs,
      schedule = schedule[schedule$GameType == "R", ],
      params = params,
      odds = TRUE,
      regress = FALSE
    )
  }

  season_sofar <- scores_rs[scores_rs$Date >= season_start, ]
  season_sofar <- .pwhl_add_result(season_sofar)
  # Drop any rows with missing Result (should not occur in clean data)
  season_sofar <- season_sofar[!is.na(season_sofar$Result), ]

  if (nrow(season_sofar) > 0) {
    # HomeGoals/AwayGoals are kept so the per-sim tally can track GF/GA for the
    # goal-differential / total-goals tiebreakers (#108); played rows carry
    # real scores, unplayed (odds) rows get NA in the bind below. Inputs
    # without the columns get NA rows that contribute nothing to the sums.
    season_sofar <- season_sofar[, c(
      "Date",
      "HomeTeam",
      "AwayTeam",
      "Result",
      "GameID",
      intersect(c("HomeGoals", "AwayGoals"), names(season_sofar))
    )]
    for (col in setdiff(c("HomeGoals", "AwayGoals"), names(season_sofar))) {
      season_sofar[[col]] <- NA_real_
    }
    odds_table <- odds_table[!(odds_table$GameID %in% season_sofar$GameID), ]
    all_season <- dplyr::bind_rows(season_sofar, odds_table)
  } else {
    all_season <- odds_table
    all_season$Result <- NA_real_
    all_season$HomeGoals <- NA_real_
    all_season$AwayGoals <- NA_real_
  }

  # Compute OT probabilities only for unscheduled games (Result is NA)
  future_mask <- is.na(all_season$Result)
  all_season$HomeOT <- NA_real_
  all_season$HomeSO <- NA_real_
  all_season$AwaySO <- NA_real_
  all_season$AwayOT <- NA_real_

  if (any(future_mask)) {
    ot_probs <- .extraTimeSolver(
      all_season$HomeWin[future_mask],
      all_season$AwayWin[future_mask],
      1 - (all_season$HomeWin[future_mask] + all_season$AwayWin[future_mask])
    )
    all_season$HomeOT[future_mask] <- ot_probs[, 2] * 0.6858606
    all_season$HomeSO[future_mask] <- ot_probs[, 2] * 0.3141394
    all_season$AwaySO[future_mask] <- ot_probs[, 3] * 0.3141394
    all_season$AwayOT[future_mask] <- ot_probs[, 3] * 0.6858606

    # Per-game expected goals for the unplayed games, consistent with the odds'
    # b2b treatment (#108). The PWHL engine passes regress = FALSE, so there is
    # no regression blend to match here.
    xg <- .dcExpectedGoals(
      home = all_season$HomeTeam[future_mask],
      away = all_season$AwayTeam[future_mask],
      params = params
    )
    # Full-context history (played + unplayed), matching the odds' own
    # computation in remainderSeasonDC(): a team on two consecutive future
    # days must get the b2b adjustment here too, so lambda/mu are exactly
    # what produced HomeWin/AwayWin. A game can't flag itself — .b2b_flags()
    # only looks at rows dated one day earlier.
    b2b <- .b2b_flags(
      games = all_season[future_mask, ],
      history = all_season
    )
    if (any(b2b$home_b2b)) {
      xg$lambda[b2b$home_b2b] <- xg$lambda[b2b$home_b2b] - B2B_HOME_NHL
      xg$mu[b2b$home_b2b] <- xg$mu[b2b$home_b2b] + B2B_HOME_NHL
    }
    if (any(b2b$away_b2b)) {
      xg$mu[b2b$away_b2b] <- xg$mu[b2b$away_b2b] - B2B_AWAY_NHL
      xg$lambda[b2b$away_b2b] <- xg$lambda[b2b$away_b2b] + B2B_AWAY_NHL
    }
    all_season$lambda[future_mask] <- xg$lambda
    all_season$mu[future_mask] <- xg$mu
  } else {
    all_season$lambda <- NA_real_
    all_season$mu <- NA_real_
  }

  teamlist <- sort(unique(c(schedule$HomeTeam, schedule$AwayTeam)))

  # Pre-compute best-of-5 series win probabilities for all team pairs
  series_odds <- outer(
    teamlist,
    teamlist,
    FUN = Vectorize(function(h, a) {
      if (h == a) {
        return(NA_real_)
      }
      playoffSeriesOdds(
        home_odds = DCPredict(
          home = h,
          away = a,
          draws = FALSE,
          params = params
        )[1],
        away_odds = 1 -
          DCPredict(home = a, away = h, draws = FALSE, params = params)[1],
        ngames = 5,
        game_home = c(TRUE, TRUE, FALSE, FALSE, TRUE)
      )
    })
  )
  dimnames(series_odds) <- list(teamlist, teamlist)

  # Run simulations
  all_results <- purrr::map_dfr(seq_len(nsims), function(sim) {
    sim_data <- all_season
    unknown <- is.na(sim_data$Result)

    # Goal columns for the goal-differential / total-goals tiebreakers (#108).
    # Played rows already carry real scores; unplayed rows draw a pair per sim.
    home_goals <- sim_data$HomeGoals
    away_goals <- sim_data$AwayGoals
    if (any(unknown)) {
      g <- .sampleScoresBatch(
        lambda = sim_data$lambda[unknown],
        mu = sim_data$mu[unknown],
        nsim = 1L
      )
      home_goals[unknown] <- g$HomeGoals[, 1]
      away_goals[unknown] <- g$AwayGoals[, 1]

      sim_data$Result[unknown] <- purrr::pmap_dbl(
        sim_data[
          unknown,
          c("HomeWin", "HomeOT", "HomeSO", "AwaySO", "AwayOT", "AwayWin")
        ],
        function(HomeWin, HomeOT, HomeSO, AwaySO, AwayOT, AwayWin, ...) {
          .sampleResult(
            HomeWin,
            HomeOT,
            HomeSO,
            AwaySO,
            AwayOT,
            AwayWin,
            size = 1
          )
        }
      )

      # Consistency with the drawn result code (#108): an extra-time outcome
      # means regulation ended level, so add one goal to that side's OT/SO
      # winner. The winner split reuses this game's own HomeOT/HomeSO/AwayOT/
      # AwaySO columns (the same probabilities .sampleResult() drew from).
      et <- sim_data$Result[unknown] %in% c(0.75, 0.6, 0.4, 0.25)
      if (any(et)) {
        uk <- which(unknown)[et]
        p_home_et <- (sim_data$HomeOT + sim_data$HomeSO)[uk] /
          (sim_data$HomeOT +
            sim_data$HomeSO +
            sim_data$AwayOT +
            sim_data$AwaySO)[uk]
        home_wins_et <- stats::runif(length(uk)) < p_home_et
        home_goals[uk] <- home_goals[uk] + as.integer(home_wins_et)
        away_goals[uk] <- away_goals[uk] + as.integer(!home_wins_et)
      }
    }

    # Tally results for each team using 3-2-1-0 PWHL points system
    team_results <- purrr::map_dfr(teamlist, function(team) {
      home_games_idx <- which(sim_data$HomeTeam == team)
      away_games_idx <- which(sim_data$AwayTeam == team)

      pts <- sum(
        (sim_data$Result[home_games_idx] == 1) * 3, # regulation win: 3 pts
        (sim_data$Result[home_games_idx] == 0.75) * 2, # OT win: 2 pts
        (sim_data$Result[home_games_idx] == 0.6) * 2, # SO win: 2 pts
        (sim_data$Result[home_games_idx] == 0.25), # OT loss: 1 pt
        (sim_data$Result[home_games_idx] == 0.4), # SO loss: 1 pt
        (sim_data$Result[away_games_idx] == 0) * 3, # regulation win: 3 pts
        (sim_data$Result[away_games_idx] == 0.25) * 2, # OT win: 2 pts
        (sim_data$Result[away_games_idx] == 0.4) * 2, # SO win: 2 pts
        (sim_data$Result[away_games_idx] == 0.75), # OT loss: 1 pt
        (sim_data$Result[away_games_idx] == 0.6), # SO loss: 1 pt
        na.rm = TRUE
      )
      # regulation-only / OT / SO win counts feed the shared tiebreakers (#94)
      wins <- sum(
        sim_data$Result[home_games_idx] == 1,
        sim_data$Result[away_games_idx] == 0,
        na.rm = TRUE
      )
      ot_wins <- sum(
        sim_data$Result[home_games_idx] == 0.75,
        sim_data$Result[away_games_idx] == 0.25,
        na.rm = TRUE
      )
      so_wins <- sum(
        sim_data$Result[home_games_idx] == 0.6,
        sim_data$Result[away_games_idx] == 0.4,
        na.rm = TRUE
      )
      # GF/GA feed the goal tiebreakers (#108): goals this team scored minus
      # conceded across all its games. NA rows (played games without scores in
      # odd fixtures) contribute nothing to the sums.
      gf <- sum(home_goals[home_games_idx], na.rm = TRUE) +
        sum(away_goals[away_games_idx], na.rm = TRUE)
      ga <- sum(away_goals[away_games_idx], na.rm = TRUE) +
        sum(home_goals[home_games_idx], na.rm = TRUE)

      data.frame(
        Team = team,
        SimNo = sim,
        Points = pts,
        W = wins,
        OTW = ot_wins,
        SOW = so_wins,
        GF = gf,
        GA = ga,
        GP = nrow(sim_data),
        stringsAsFactors = FALSE
      )
    })

    # Shared NHL/PWHL tiebreakers incl. head-to-head (#71, #94) and goal
    # differential / total goals scored (#108). PWHL points
    # are not linear in the Result code (reg win = 3, OT/SO win = 2, extra-
    # time loss = 1), so each side's share is looked up from a fixed map.
    res_code <- as.character(sim_data$Result)
    home_points <- c(
      `1` = 3L,
      `0.75` = 2L,
      `0.6` = 2L,
      `0.4` = 1L,
      `0.25` = 1L,
      `0` = 0L
    )[res_code]
    away_points <- c(
      `1` = 0L,
      `0.75` = 1L,
      `0.6` = 1L,
      `0.4` = 2L,
      `0.25` = 2L,
      `0` = 3L
    )[res_code]
    team_results$Rank <- .rank_by_tiebreakers(
      team_results,
      games = data.frame(
        HomeTeam = sim_data$HomeTeam,
        AwayTeam = sim_data$AwayTeam,
        Date = sim_data$Date,
        home_points = home_points,
        away_points = away_points
      ),
      gf = team_results$GF,
      ga = team_results$GA
    )
    team_results$MakePlayoffs <- as.integer(team_results$Rank <= 4)

    # Simulate PWHL playoffs (best-of-5, 2-2-1 format)
    # Seeds by rank; higher seed (lower rank number) has home ice
    seeds <- team_results$Team[order(team_results$Rank)]
    s1 <- seeds[1]
    s2 <- seeds[2]
    s3 <- seeds[3]
    s4 <- seeds[4]

    # SF1: seed 1 (home) vs seed 4
    sf1_win <- stats::runif(1) < series_odds[s1, s4]
    sf1_winner <- if (sf1_win) s1 else s4

    # SF2: seed 2 (home) vs seed 3
    sf2_win <- stats::runif(1) < series_odds[s2, s3]
    sf2_winner <- if (sf2_win) s2 else s3

    # Final: higher seed (lower position in seeds vector) has home ice
    sf1_pos <- match(sf1_winner, seeds)
    sf2_pos <- match(sf2_winner, seeds)
    final_home <- if (sf1_pos < sf2_pos) sf1_winner else sf2_winner
    final_away <- if (sf1_pos < sf2_pos) sf2_winner else sf1_winner
    final_win <- stats::runif(1) < series_odds[final_home, final_away]
    champion <- if (final_win) final_home else final_away

    finalists <- c(sf1_winner, sf2_winner)
    team_results$Finals <- as.integer(team_results$Team %in% finalists)
    team_results$Champion <- as.integer(team_results$Team == champion)

    team_results
  })

  summary_results <- all_results |>
    dplyr::group_by(.data$Team) |>
    dplyr::summarise(
      Make_Playoffs = mean(.data$MakePlayoffs),
      Make_Finals = mean(.data$Finals),
      Win_Cup = mean(.data$Champion),
      meanPoints = mean(.data$Points, na.rm = TRUE),
      maxPoints = max(.data$Points, na.rm = TRUE),
      minPoints = min(.data$Points, na.rm = TRUE),
      meanWins = mean(.data$W, na.rm = TRUE),
      sdPoints = stats::sd(.data$Points, na.rm = TRUE),
      sdWins = stats::sd(.data$W, na.rm = TRUE),
      meanRank = mean(.data$Rank, na.rm = TRUE),
      bestRank = min(.data$Rank, na.rm = TRUE)
    ) |>
    tibble::as_tibble()

  # Free the columns only the summarise above needed; .pwhl_prediction_summary()
  # reads just Rank (and Team). (#90)
  all_results <- dplyr::select(
    all_results,
    "SimNo",
    "Team",
    "Points",
    "Rank"
  )

  list(summary_results = summary_results, raw_results = all_results)
}

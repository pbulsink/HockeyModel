# NHL season simulation engine and odds calculation

#' Sample simulated results for odds-table games
#'
#' @description Draws the regulation/OT/SO outcome for every game in `odds_table`
#'   (`nrow(odds_table)` times, i.e. one outcome per simulation) using the
#'   two-draw `res1`/`res2` scheme. Only the sampled columns are built here; the
#'   invariant odds columns are not copied, so callers can reuse the same
#'   `odds_table` across simulations without re-copying it each iteration.
#'   The `odds_table` is produced by `remainderSeasonDC()`.
#'
#' @param odds_table (`data.frame`) Odds table with `HomeWin`, `HOT`, `AOT`
#'   (and any other columns). Used for its row count and the per-game odds.
#' @return `list(res1 = <double>, res2 = <double>, Result = <double>)` each of
#'   length `nrow(odds_table)`.
#' @keywords internal
.sim_odds_results <- function(odds_table = remainderSeasonDC(odds = TRUE)) {
  res1 <- stats::runif(n = nrow(odds_table))
  res2 <- stats::runif(n = nrow(odds_table))
  home_win <- odds_table$HomeWin
  # HOT and AOT aren't provided by odds_table anymore.
  hot <- odds_table$HOT
  aot <- odds_table$AOT
  # The extra-time windows must be mutually exclusive: with overlapping masks a
  # home ET win scores 0.75 + 0.25 = 1 (or 0.6 + 0.4 = 1), so no OT/SO results
  # are ever produced and the away team's extra-time point is lost (#68).
  in_home_et <- as.numeric(res1 >= home_win & res1 < (home_win + hot))
  in_away_et <- as.numeric(
    res1 >= (home_win + hot) &
      res1 < (home_win + hot + aot)
  )
  away_sos <- as.numeric(res2 > 0.6858606)
  away_ot <- as.numeric(res2 < 0.6858606)
  Result <-
    1 *
    (res1 < home_win) +
    0.75 * in_home_et * away_ot +
    0.6 * in_home_et * away_sos +
    0.4 * in_away_et * away_sos +
    0.25 * in_away_et * away_ot
  return(list(res1 = res1, res2 = res2, Result = Result))
}

#' Split a simulation count into worker chunks
#'
#' @description Distributes exactly `nsims` simulations across `n` chunks so the
#'   remainder is spread over the first `nsims %% n` chunks (no simulations are
#'   dropped or duplicated).
#'
#' @param nsims (`integer(1)`) Total number of simulations to distribute.
#' @param n (`integer(1)`) Number of chunks (worker tasks).
#' @return (`integer`) Vector of length `n` of chunk sizes whose sum equals
#'   `nsims`.
#' @keywords internal
.simulation_chunks <- function(nsims, n) {
  base <- nsims %/% n
  rem <- nsims %% n
  sizes <- rep(base, n)
  if (rem > 0) {
    sizes[seq_len(rem)] <- base + 1
  }
  return(sizes)
}

#' Build the per-team stats table for a batch of simulations
#'
#' @description Runs `length(sim_ids)` simulations (one per element of
#'   `sim_ids`) against `odds_table`, building the per-team standings for each
#'   and tagging them with their simulation number. Lives at package level (not
#'   a closure) so it is visible to `parallel`/`doSNOW` workers, which only see
#'   the package's attached environment.
#'
#' @param sim_ids (`integer`) Simulation numbers to assign to each built table.
#' @param odds_table (`data.frame`) Odds table with `HomeTeam`, `AwayTeam`,
#'   `Date`, `GameID`, `HomeWin`, `HOT`, `AOT`.
#' @param season_sofar (`data.frame` or `NULL`) Past (played) season scores with
#'   `Date`, `HomeTeam`, `AwayTeam`, `Result`; prepended to every simulation.
#' @return (`tibble`) Per-team stats with a `SimNo` column, one block per
#'   simulation in `sim_ids`.
#' @keywords internal
.sim_batch <- function(sim_ids, odds_table, season_sofar = NULL) {
  # season_sofar carries GameID for the played-game filter in
  # simulateSeasonParallel(); the simulated games below keep theirs, and
  # bind_rows() needs non-conflicting columns, so drop it here.
  if (!is.null(season_sofar)) {
    season_sofar$GameID <- NULL
  }
  out <- lapply(sim_ids, function(i) {
    res <- .sim_odds_results(odds_table)
    # Overwrite the (placeholder) Result column before binding so the combined
    # table has exactly one Result column.
    sim_games <- odds_table[, c("HomeTeam", "AwayTeam", "Date", "GameID")]
    sim_games$Result <- res$Result
    table <- buildStats(dplyr::bind_rows(season_sofar, sim_games))
    table$SimNo <- i
    table
  })
  dplyr::bind_rows(out)
}

#' Simulate the remainder of the season
#'
#' @param scores Past (historical) season scores. Defaults to HockeyModel::Scores
#' @param schedule Future unplayed games. Defaults to HockeyModel::schedule
#' @param nsims number of simulations to run
#' @param cores number of cores to use in parallel.
#' @param progress whether to show a progress bar.
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#'
#' @return a data frame of results
#' @keywords internal
simulateSeasonParallel <- function(
  scores = HockeyModel::scores,
  nsims = 10000,
  schedule = HockeyModel::schedule,
  cores = NULL,
  progress = FALSE,
  params = NULL
) {
  # Local schedule, so the lookup works offline (#87). `>=` matches
  # loopless_sim(): the workflow passes `scores$Date < day`, and the season
  # starts *on* getSeasonStartDate(), so a strict `>` drops opening-day games.
  if (!is.null(scores)) {
    season_sofar <- scores[
      scores$Date >= as.Date(getSeasonStartDate(schedule = schedule)),
    ]
    season_sofar <- season_sofar[,
      c("Date", "HomeTeam", "AwayTeam", "Result", "GameID")
    ]
  } else {
    season_sofar <- NULL
  }

  cores <- .parseCores(cores)

  odds_table <- remainderSeasonDC(
    scores = scores,
    schedule = schedule,
    params = params,
    odds = TRUE
  )

  # `remainderSeasonDC(odds = TRUE)` builds odds from the *passed* schedule,
  # which includes already-played games also present in `season_sofar`.
  # Without this filter the two disagree on length and the per-sim bind below
  # either errors on recycling or silently misaligns teams with results (#68).
  if (!is.null(season_sofar) && "GameID" %in% names(season_sofar)) {
    odds_table <- odds_table[
      !(odds_table$GameID %in% season_sofar$GameID),
    ]
  }

  odds_table$HOT <- .extraTimeSolver(
    odds_table$HomeWin,
    odds_table$AwayWin,
    odds_table$Draw
  )[, 2]
  odds_table$AOT <- .extraTimeSolver(
    odds_table$HomeWin,
    odds_table$AwayWin,
    odds_table$Draw
  )[, 3]

  if (cores > 1 && requireNamespace("parallel", quietly = TRUE)) {
    # Worker body. doSNOW workers only see the *attached* package namespace,
    # so we call the exported buildStats() directly (its own closure resolves
    # its internal helpers correctly). The result-sampling body is inlined
    # here rather than calling the internal .sim_odds_results(), because
    # non-exported functions are not reliably callable from a worker. It uses
    # only base R + stats::runif, so it runs identically in a worker.
    .run_sim_batch <- function(sim_ids, odds_table, season_sofar) {
      home_win <- odds_table$HomeWin
      hot <- odds_table$HOT
      aot <- odds_table$AOT
      base_cols <- odds_table[, c("HomeTeam", "AwayTeam", "Date", "GameID")]
      out <- lapply(sim_ids, function(i) {
        res1 <- stats::runif(n = nrow(odds_table))
        res2 <- stats::runif(n = nrow(odds_table))
        # Mutually exclusive extra-time windows (#68): overlapping masks made a
        # home ET win score 1 and dropped the away team's extra-time point.
        in_home_et <- as.numeric(res1 >= home_win & res1 < (home_win + hot))
        in_away_et <- as.numeric(
          res1 >= (home_win + hot) &
            res1 < (home_win + hot + aot)
        )
        away_sos <- as.numeric(res2 > 0.6858606)
        away_ot <- as.numeric(res2 < 0.6858606)
        Result <-
          1 *
          (res1 < home_win) +
          0.75 * in_home_et * away_ot +
          0.6 * in_home_et * away_sos +
          0.4 * in_away_et * away_sos +
          0.25 * in_away_et * away_ot
        # season_sofar keeps GameID for the played-game filter in
        # simulateSeasonParallel(); bind_rows() needs non-conflicting columns
        # and a single Result column (bind_cols() renames duplicates).
        season_sofar$GameID <- NULL
        sim_games <- cbind(base_cols, Result = Result)
        score_table <- dplyr::bind_rows(season_sofar, sim_games)
        table <- buildStats(score_table)
        table$SimNo <- i
        table
      })
      dplyr::bind_rows(out)
    }

    `%dopar%` <- foreach::`%dopar%` # This hack passes R CMD CHK
    i <- NA_real_ # This hack passes R CMD CHK
    cl <- parallel::makeCluster(cores)
    doSNOW::registerDoSNOW(cl)
    if (progress) {
      pb <- utils::txtProgressBar(max = nsims, style = 3)
      progress <- function(n) utils::setTxtProgressBar(pb, n)
      opts <- list(progress = progress)
    } else {
      opts <- list()
    }
    # Run `nsims` simulations across `cores` batched tasks rather than one task
    # per simulation, so the invariant odds_table is serialised to each worker
    # only `cores` times instead of `nsims` times (#49).
    chunk_sizes <- .simulation_chunks(nsims, cores)
    # Assign each simulation number (1..nsims) to a worker: worker i runs the
    # simulations whose index falls in its chunk.
    sim_to_worker <- rep(1:cores, times = chunk_sizes)
    all_results <- foreach::foreach(
      i = seq_len(cores),
      .combine = "rbind",
      .options.snow = opts,
      .packages = c("HockeyModel")
    ) %dopar%
      {
        ids <- which(sim_to_worker == i)
        .run_sim_batch(ids, odds_table, season_sofar)
      }
    if (progress) {
      close(pb)
    }
    parallel::stopCluster(cl)
    gc(verbose = FALSE)
  } else {
    if (cores > 1 && !requireNamespace("parallel", quietly = TRUE)) {
      message(
        "Parallel processing is only available if the parallels package is installed."
      )
    }
    all_results <- .sim_batch(1:nsims, odds_table, season_sofar)
  }

  summary_results <- all_results |>
    dtplyr::lazy_dt() |>
    dplyr::group_by(.data$Team) |>
    dplyr::summarise(
      Playoffs = mean(.data$Playoffs),
      meanPoints = mean(.data$Points, na.rm = TRUE),
      maxPoints = max(.data$Points, na.rm = TRUE),
      minPoints = min(.data$Points, na.rm = TRUE),
      meanWins = mean(.data$W, na.rm = TRUE),
      maxWins = max(.data$W, na.rm = TRUE),
      meanGP = mean(.data$GP, na.rm = TRUE),
      Presidents = sum(.data$Rank == 1) / dplyr::n(),
      meanRank = mean(.data$Rank, na.rm = TRUE),
      bestRank = min(.data$Rank, na.rm = TRUE),
      # meanConfRank = mean(.data$ConfRank, na.rm = TRUE),
      # bestConfRank = min(.data$ConfRank, na.rm = TRUE),
      meanDivRank = mean(.data$DivRank, na.rm = TRUE),
      bestDivRank = min(.data$DivRank, na.rm = TRUE),
      sdPoints = stats::sd(.data$Points, na.rm = TRUE),
      sdWins = stats::sd(.data$W, na.rm = TRUE),
      sdRank = stats::sd(.data$Rank, na.rm = TRUE),
      # sdConfRank = stats::sd(.data$ConfRank, na.rm = TRUE),
      sdDivRank = stats::sd(.data$DivRank, na.rm = TRUE)
    ) |>
    tibble::as_tibble()

  return(list(summary_results = summary_results, raw_results = all_results))
}

#' Compile predictions to one object
#'
#' @description compiles predictions from a group of .RDS files to one data.frame
#' @param dir Directory holding the prediction .RDS files.
#'
#' @return a data frame.
#' @keywords internal
compile_predictions <- function(
  dir = getOption("HockeyModel.prediction.path")
) {
  pdates <- .get_prediction_dates(dir)
  if (length(pdates) == 0L) {
    cli::cli_abort("No prediction files found in {.path {dir}}.")
  }
  all_predictions <- purrr::map(as.character(pdates), function(f) {
    readRDS(file.path(dir, paste0(f, "-predictions.RDS")))
  })
  names(all_predictions) <- as.character(pdates)
  all_predictions <- dplyr::bind_rows(all_predictions, .id = "predictionDate")
  return(all_predictions)
}


#' 'Loopless' simulation
#'
#' @param nsims number of simulations to run (approximate)
#' @param cores number of cores in parallel to process
#' @param schedule games to play
#' @param scores Season to this point
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#' @param season_sofar The results of the season to date
#' @param likelihood_graphic whether to create a likelihood graphic
#' @param odds_table a table of odds for all games in schedule. Null, unless provided. Should be similar to the output of `remainderSeasonDC(odds=TRUE)`,
#' which is a data.frame of HomeTeam, AwayTeam, HomeWin, AwayWin, Draw, GameID and Date
#' @param chunk_size Maximum number of simulations per parallel task. The run is
#'   split into fixed-size chunks so peak memory per worker stays bounded
#'   regardless of `nsims`.
#'
#' @return A named list with:
#'   * `summary_results` – per-team season statistics (means, SDs, playoff
#'     odds, seeding probabilities)
#'   * `raw_results` – one row per team per simulation, thinned to the four
#'     columns read downstream (`SimNo`, `Team`, `Points`, `Rank`); all other
#'     per-sim columns are consumed by the summarisation above and dropped so
#'     the parent's largest transient is freed before plotting (#90)
#' @keywords internal
loopless_sim <- function(
  nsims = 1e5,
  cores = NULL,
  schedule = HockeyModel::schedule,
  scores = HockeyModel::scores,
  params = NULL,
  season_sofar = NULL,
  likelihood_graphic = TRUE,
  odds_table = NULL,
  chunk_size = 1000L
) {
  cli::cli_inform("Preparing data for season simulations")
  params <- .parse_dc_params(params)

  cores <- .parseCores(cores)

  schedule <- schedule[!(schedule$GameID %in% scores$GameID), ]

  schedule <- .add_postponed_to_schedule_end(schedule)

  if (
    is.null(odds_table) ||
      !(all(
        c(
          "HomeTeam",
          "AwayTeam",
          "HomeWin",
          "AwayWin",
          "Draw",
          "GameID",
          "Date"
        ) %in%
          colnames(odds_table)
      ))
  ) {
    odds_table <- remainderSeasonDC(
      scores = scores,
      schedule = schedule,
      params = params,
      nsims = nsims,
      odds = TRUE
    )
  }

  # Pass the local schedule so the season lookup works offline (#87).
  season_sofar <- scores[
    scores$Date >=
      as.Date(
        getSeasonStartDate(
          getSeason(schedule[, "Date"][1], schedule = schedule),
          schedule = schedule
        )
      ),
  ]

  if (nrow(season_sofar) > 0) {
    season_sofar <- season_sofar[, c(
      "Date",
      "HomeTeam",
      "AwayTeam",
      "Result",
      "GameID"
    )]
    odds_table <- odds_table[!(odds_table$GameID %in% season_sofar$GameID), ]
    all_season <- dplyr::bind_rows(season_sofar, odds_table)
  } else {
    all_season <- odds_table
    all_season$Result <- NA
  }

  oddsseason <- .extraTimeSolver(
    all_season$HomeWin,
    all_season$AwayWin,
    1 - (all_season$HomeWin + all_season$AwayWin)
  )
  all_season$HomeOT <- oddsseason[, 2] * 0.6858606
  all_season$HomeSO <- oddsseason[, 2] * 0.3141394
  all_season$AwaySO <- oddsseason[, 3] * 0.3141394
  all_season$AwayOT <- oddsseason[, 3] * 0.6858606
  cli::cli_inform("Done preparing data for season simulations")
  rm(oddsseason, season_sofar, odds_table)

  if (cores == 1 || !requireNamespace("parallel", quietly = TRUE)) {
    if (cores > 1) {
      cli::cli_inform("Multi-core processing requires the parallel package.")
    }
    cli::cli_inform("Simulating {nsims} seasons in a single core.")
    # for testing only, really.
    all_results <- sim_engine(
      all_season = all_season,
      nsims = nsims,
      params = params
    )
  } else {
    # this fixes CRAN checks
    cli::cli_inform(
      "Simulating {nsims} seasons in parallel across {cores} cores."
    )
    `%dopar%` <- foreach::`%dopar%`
    i <- NA_real_
    # `%do%` <- foreach::`%do%`

    cl <- parallel::makeCluster(cores)
    doSNOW::registerDoSNOW(cl)

    # Split `nsims` into fixed-size chunks (at most `chunk_size` simulations
    # each) and dispatch one task per chunk, so peak memory per worker is
    # bounded regardless of `nsims`. Each chunk's SimNo is offset by the
    # number of earlier simulations so every simulation keeps a unique ID.
    n_chunks <- ceiling(nsims / chunk_size)
    chunk_sizes <- .simulation_chunks(nsims, n_chunks)
    sim_offsets <- c(0L, cumsum(chunk_sizes[-length(chunk_sizes)]))
    all_results <- foreach::foreach(
      i = seq_len(n_chunks),
      .combine = "rbind",
      .packages = "HockeyModel"
    ) %dopar%
      {
        sim_engine(
          all_season = all_season,
          nsims = chunk_sizes[i],
          params = params,
          sim_offset = sim_offsets[i]
        )
      }

    parallel::stopCluster(cl)
    gc(verbose = FALSE)
  }
  cli::cli_inform("Simulated {nsims} seasons in parallel across {cores} cores.")
  cli::cli_inform(
    "Compiling summary statistics for {nrow(all_results)} sim results."
  )
  summary_results <- all_results |>
    dplyr::mutate(
      Conference = .getTeamConferences(.data$Team)
    ) |>
    # dtplyr::lazy_dt() |>
    # Seed 3-6: division 2nd/3rd place teams ordered by conference rank
    dplyr::group_by(.data$SimNo, .data$Conference) |>
    dplyr::mutate(
      Seed36 = dplyr::if_else(
        .data$DivRank %in% 2:3,
        2L +
          as.integer(rank(
            dplyr::if_else(.data$DivRank %in% 2:3, .data$ConfRank, Inf),
            ties.method = "first"
          )),
        NA_integer_
      )
    ) |>
    dplyr::group_by(.data$Team) |>
    dplyr::summarise(
      Playoffs = mean(.data$Playoffs),
      meanPoints = mean(.data$Points, na.rm = TRUE),
      maxPoints = max(.data$Points, na.rm = TRUE),
      minPoints = min(.data$Points, na.rm = TRUE),
      meanWins = mean(.data$W, na.rm = TRUE),
      maxWins = max(.data$W, na.rm = TRUE),
      # Games played per team (kept by sim_engine) so the points-pace guard
      # needs no season lookup (#110).
      meanGP = mean(.data$GP, na.rm = TRUE),
      Presidents = sum(.data$Rank == 1) / dplyr::n(),
      meanRank = mean(.data$Rank, na.rm = TRUE),
      bestRank = min(.data$Rank, na.rm = TRUE),
      meanConfRank = mean(.data$ConfRank, na.rm = TRUE),
      bestConfRank = min(.data$ConfRank, na.rm = TRUE),
      meanDivRank = mean(.data$DivRank, na.rm = TRUE),
      bestDivRank = min(.data$DivRank, na.rm = TRUE),
      sdPoints = stats::sd(.data$Points, na.rm = TRUE),
      sdWins = stats::sd(.data$W, na.rm = TRUE),
      sdRank = stats::sd(.data$Rank, na.rm = TRUE),
      sdConfRank = stats::sd(.data$ConfRank, na.rm = TRUE),
      sdDivRank = stats::sd(.data$DivRank, na.rm = TRUE),
      p_rank1 = sum(.data$ConfRank == 1 & .data$DivRank == 1) / dplyr::n(),
      p_rank2 = sum(.data$ConfRank != 1 & .data$DivRank == 1) / dplyr::n(),
      # Seeds 3-6 don't affect bracket (no re-seeding), but are bragging rights:
      # the four non-winning top-3 division teams per conference are ordered by points.
      p_rank3 = sum(.data$Seed36 == 3, na.rm = TRUE) / dplyr::n(),
      p_rank4 = sum(.data$Seed36 == 4, na.rm = TRUE) / dplyr::n(),
      p_rank5 = sum(.data$Seed36 == 5, na.rm = TRUE) / dplyr::n(),
      p_rank6 = sum(.data$Seed36 == 6, na.rm = TRUE) / dplyr::n(),
      p_rank7 = sum(.data$Wildcard == 1) / dplyr::n(),
      p_rank8 = sum(.data$Wildcard == 2) / dplyr::n(),
      # These are done in nhl-league-playoffs.R (around line 303) when needed.
      # p_rank_34 = sum(.data$p_rank3, .data$p_rank4, na.rm = TRUE),
      # p_rank_56 = sum(.data$p_rank5, .data$p_rank6, na.rm = TRUE),
    ) |>
    tibble::as_tibble()

  # Free the columns only the summarise above needed; everything downstream
  # reads just SimNo/Team/Points/Rank (#90).
  all_results <- dplyr::select(
    all_results,
    "SimNo",
    "Team",
    "Points",
    "Rank"
  )

  if (likelihood_graphic) {
    plot_point_likelihood(preds = all_results)
  }

  return(list(summary_results = summary_results, raw_results = all_results))
}

#' Rank every simulation in one vectorized pass
#'
#' @description Applies the shared NHL tiebreakers (incl. head-to-head, #71/#94)
#'   to a batch of simulations at once. Each input matrix has one row per
#'   simulation and one column per team — the layout `sim_engine` builds (it
#'   fills its team-major result columns into n_teams x nsims matrices and
#'   transposes them in). This replaces the old per-sim dplyr mutate that
#'   called `.rank_by_tiebreakers()` once per simulation through group_by:
#'   here it is a single pass per sim,
#'   with a fast path that skips both the H2H term and the random draw for the
#'   common tie-free case. `h2h` (pre-computed by `sim_engine`) is only consulted
#'   for sims that have at least one exact five-criterion tie.
#' @param points, gp, w, otw, sow (`matrix`) One row per simulation, one column
#'   per team: points, games played, and regulation / OT / SO win counts.
#' @param h2h (`matrix` or `NULL`) Pre-computed head-to-head values in the same
#'   layout; ignored when no sim has an exact five-criterion tie.
#' @return (`integer` matrix) Ranks (1 = best), one per team per simulation, in
#'   the input layout.
#' @keywords internal
.rank_by_tiebreakers_batch <- function(points, gp, w, otw, sow, h2h = NULL) {
  n_sims <- nrow(points)
  n_teams <- ncol(points)

  # Negate once up front so each sim's order() reads pre-computed columns.
  neg_pts <- -points
  neg_pp <- -(points / gp)
  neg_w <- -w
  neg_rw <- -(w + otw)
  neg_rs <- -(w + otw + sow)

  out <- matrix(0L, n_sims, n_teams)
  for (s in seq_len(n_sims)) {
    # A duplicate row means two teams are tied on all five criteria. Testing it
    # on the actual values (not a packed integer) keeps fractional point
    # percentages exact.
    if (
      !anyDuplicated(cbind(
        neg_pts[s, ],
        neg_pp[s, ],
        neg_w[s, ],
        neg_rw[s, ],
        neg_rs[s, ]
      ))
    ) {
      out[s, ] <- order(order(
        neg_pts[s, ],
        neg_pp[s, ],
        neg_w[s, ],
        neg_rw[s, ],
        neg_rs[s, ]
      ))
    } else if (!is.null(h2h)) {
      out[s, ] <- order(order(
        neg_pts[s, ],
        neg_pp[s, ],
        neg_w[s, ],
        neg_rw[s, ],
        neg_rs[s, ],
        -h2h[s, ],
        stats::runif(n_teams)
      ))
    } else {
      out[s, ] <- order(order(
        neg_pts[s, ],
        neg_pp[s, ],
        neg_w[s, ],
        neg_rw[s, ],
        neg_rs[s, ],
        stats::runif(n_teams)
      ))
    }
  }

  out
}

#' Simulation engine to be parallelized or used in single core
#'
#' @description Simulates a season given scores and odds, returns results. This is
#'   exported because doSNOW needs to access it for parallel runs. It's not particularly
#'   meant for direct calling by users.
#' @param all_season One seasons' scores & odds schedule
#' @param nsims Number of simulations to run
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#' @param sim_offset Integer added to every `SimNo` so that chunks run by
#'   separate workers keep unique simulation IDs when their results are
#'   combined.
#'
#' @return results of `nsims` season simulations, as one long data frame score table.
#' @export
sim_engine <- function(all_season, nsims, params = NULL, sim_offset = 0L) {
  params <- .parse_dc_params(params)

  season_length <- nrow(all_season)

  # multi_season<-dplyr::bind_rows(replicate(nsims, all_season[,c('HomeTeam', 'AwayTeam', 'Result', 'GameID')], simplify = FALSE))
  # multi_season$sim<-rep(1:nsims, each = season_length)

  # Pre-extract the per-game columns once so the loop below indexes by row
  # (O(G)) rather than re-scanning `all_season` by GameID every iteration
  # (O(G^2)). RNG draw order and per-game logic are unchanged.
  is_unplayed <- is.na(all_season$Result)
  hw <- all_season$HomeWin
  hot <- all_season$HomeOT
  hso <- all_season$HomeSO
  aso <- all_season$AwaySO
  aot <- all_season$AwayOT
  aw <- all_season$AwayWin
  played_result <- all_season$Result

  # Per-game result vectors (length nsims each) are collected in `home_res`
  # and `away_res` lists, then aggregated into per-team totals. This avoids
  # the 2*G*S row `long_season` intermediate the previous implementation
  # built before `group_by(SimNo, Team)` summarisation.
  teamlist <- sort(unique(c(
    all_season$HomeTeam,
    all_season$AwayTeam
  )))
  home_idx <- match(all_season$HomeTeam, teamlist)
  away_idx <- match(all_season$AwayTeam, teamlist)

  home_res <- vector("list", season_length)
  away_res <- vector("list", season_length)

  for (i in seq_len(season_length)) {
    if (is_unplayed[i]) {
      r <- .sampleResult(
        hw[i],
        hot[i],
        hso[i],
        aso[i],
        aot[i],
        aw[i],
        size = nsims
      )
    } else {
      r <- rep(played_result[i], nsims)
    }
    home_res[[i]] <- r
    away_res[[i]] <- 1 - r
  }

  # Map each team to the indices of games where it is home / away
  home_games <- stats::setNames(
    lapply(seq_along(teamlist), function(t) which(home_idx == t)),
    teamlist
  )
  away_games <- stats::setNames(
    lapply(seq_along(teamlist), function(t) which(away_idx == t)),
    teamlist
  )

  # Sum a boolean mask over the games a team plays (home or away)
  .sum_mask <- function(games_idx, res_list, value) {
    if (length(games_idx) == 0L) {
      return(rep(0, nsims))
    }
    out <- rep(0, nsims)
    for (g in games_idx) {
      out <- out + (res_list[[g]] == value)
    }
    out
  }

  # Per-team games played, used by the shared tiebreaker for PointPercent.
  games_played <- unname(unlist(mapply(
    function(t) length(home_games[[t]]) + length(away_games[[t]]),
    seq_along(teamlist),
    SIMPLIFY = FALSE
  )))

  all_results <- data.frame(
    SimNo = rep(seq_len(nsims) + sim_offset, length(teamlist)),
    Team = rep(teamlist, each = nsims),
    # `games_played` has one entry per team (in `teamlist` order); the row
    # layout repeats that order once per sim, so index by position directly —
    # a name match returns 1..n_teams * n_teams for this layout and overflows
    # whenever teams have differing GP.
    GP = rep(games_played, times = nsims)
  )
  # Each team's W/OTW/SOW counts both home and away wins; L/OTL/SOL counts
  # both home and away losses. The away result is `1 - home_result`, so e.g.
  # an away win (away_res == 1) corresponds to home_res == 0.
  all_results$W <- unlist(mapply(
    function(t) {
      .sum_mask(home_games[[t]], home_res, 1) +
        .sum_mask(away_games[[t]], away_res, 1)
    },
    seq_along(teamlist),
    SIMPLIFY = FALSE
  ))
  all_results$OTW <- unlist(mapply(
    function(t) {
      .sum_mask(home_games[[t]], home_res, 0.75) +
        .sum_mask(away_games[[t]], away_res, 0.75)
    },
    seq_along(teamlist),
    SIMPLIFY = FALSE
  ))
  all_results$SOW <- unlist(mapply(
    function(t) {
      .sum_mask(home_games[[t]], home_res, 0.6) +
        .sum_mask(away_games[[t]], away_res, 0.6)
    },
    seq_along(teamlist),
    SIMPLIFY = FALSE
  ))
  all_results$L <- unlist(mapply(
    function(t) {
      .sum_mask(home_games[[t]], home_res, 0) +
        .sum_mask(away_games[[t]], away_res, 0)
    },
    seq_along(teamlist),
    SIMPLIFY = FALSE
  ))
  all_results$OTL <- unlist(mapply(
    function(t) {
      .sum_mask(home_games[[t]], home_res, 0.25) +
        .sum_mask(away_games[[t]], away_res, 0.25)
    },
    seq_along(teamlist),
    SIMPLIFY = FALSE
  ))
  all_results$SOL <- unlist(mapply(
    function(t) {
      .sum_mask(home_games[[t]], home_res, 0.4) +
        .sum_mask(away_games[[t]], away_res, 0.4)
    },
    seq_along(teamlist),
    SIMPLIFY = FALSE
  ))

  all_results$Points <- all_results$W *
    2 +
    all_results$OTW * 2 +
    all_results$SOW * 2 +
    all_results$OTL +
    all_results$SOL

  # Head-to-head points for the tiebreaker (#94), vectorized across sims.
  # Rows of `all_results` are team-major (Team = rep(teamlist, each = nsims)),
  # so a plain column-major fill gives one row per team, one column per sim —
  # matching the shape of the H2H matrices below.
  n_teams <- length(teamlist)
  # One packed integer per row encodes all five criteria (strides are safe:
  # counts stay < ~1e3, so values fit well within double exactness), making
  # "tied on every criterion" a single equality test per team pair.
  crit_key <- matrix(
    all_results$Points +
      1e3 * all_results$GP +
      1e6 * all_results$W +
      1e9 * all_results$OTW +
      1e12 * all_results$SOW,
    nrow = n_teams,
    byrow = TRUE
  )

  # Games in which team i is home against team j; index (i-1)*T + j with T =
  # n_teams, so the list has n_teams^2 slots (one per ordered pair).
  hi_vs <- vector("list", n_teams * n_teams)
  for (g in seq_len(season_length)) {
    k <- (home_idx[g] - 1L) * n_teams + away_idx[g]
    hi_vs[[k]] <- c(hi_vs[[k]], g)
  }

  # NHL games always award exactly 2 points in total.
  .res_pts <- function(r) ifelse(r >= 0.6, 2L, ifelse(r > 0, 1L, 0L))

  h2h_m <- matrix(0, n_teams, nsims) # H2H points per team per sim
  gs <- matrix(0L, n_teams, nsims) # count of other clubs tied with each row
  gt <- matrix(0L, n_teams, nsims) # games played vs those tied clubs
  # Schedule position is the chronology proxy here (no dates are carried
  # through to this stage), matching buildStats()'s convention for
  # date-less fixtures.
  gpos <- seq_len(season_length)
  # Outer loop stops at n_teams - 1: seq(i+1, n_teams) is non-empty exactly
  # then, and seq(n+1, n) would silently return c(n+1, n), not empty.
  for (i in seq_len(n_teams - 1L)) {
    for (j in seq(i + 1L, n_teams)) {
      gij <- c(hi_vs[[(i - 1L) * n_teams + j]], hi_vs[[(j - 1L) * n_teams + i]])
      if (!length(gij)) {
        next
      }
      eq <- as.integer(crit_key[i, ] == crit_key[j, ])
      if (!any(eq)) {
        next
      }

      # Odd number of meetings: drop the first meeting at the venue that
      # hosted the extra game (official procedure; a single meeting is
      # dropped entirely). Standard NHL round robins have even counts per
      # pair, so this only changes results in atypical schedules.
      gkept <- gij
      if (length(gij) %% 2L == 1L) {
        venue <- all_season$HomeTeam[gij]
        extra_city <- names(which.max(table(venue)))
        first_at_extra <- gpos[gij[venue == extra_city]]
        if (length(first_at_extra) > 0L) {
          # Drop the earliest-scheduled meeting at that venue.
          drop_idx <- match(min(first_at_extra), gpos[gij])
          gkept <- gij[-drop_idx]
        }
      }

      v <- rep(0L, nsims) # i's points against j in each sim (kept meetings)
      for (g in gkept[home_idx[gkept] == i]) {
        v <- v + .res_pts(home_res[[g]])
      }
      for (g in gkept[away_idx[gkept] == i]) {
        v <- v + .res_pts(away_res[[g]])
      }

      h2h_m[i, ] <- h2h_m[i, ] + v * eq
      h2h_m[j, ] <- h2h_m[j, ] + (2L * length(gkept) - v) * eq
      gs[i, ] <- gs[i, ] + eq
      gs[j, ] <- gs[j, ] + eq
      gt[i, ] <- gt[i, ] + length(gkept) * eq
      gt[j, ] <- gt[j, ] + length(gkept) * eq
    }
  }

  # Two-way ties compare raw H2H points (equal denominators); larger ties use
  # the percentage of available points among themselves.
  h2h_m[gs == 0L] <- 0
  multi <- gs >= 2L & gt > 0L
  h2h_m[multi] <- h2h_m[multi] / (2 * gt[multi])

  # Rank every simulation in one vectorized pass (shared NHL tiebreakers incl.
  # head-to-head, #71/#94). Replaces the per-sim dplyr mutate that called
  # .rank_by_tiebreakers() once per simulation — O(nsims) function calls routed
  # through group_by machinery for a problem that is one pass per sim. The
  # matrices above are team-major (n_teams x nsims); the batch ranker expects
  # sim-major, so transpose in.
  pts_m <- t(matrix(all_results$Points, nrow = n_teams, byrow = TRUE))
  gp_m <- t(matrix(all_results$GP, nrow = n_teams, byrow = TRUE))
  w_m <- t(matrix(all_results$W, nrow = n_teams, byrow = TRUE))
  otw_m <- t(matrix(all_results$OTW, nrow = n_teams, byrow = TRUE))
  sow_m <- t(matrix(all_results$SOW, nrow = n_teams, byrow = TRUE))

  rank_m <- .rank_by_tiebreakers_batch(pts_m, gp_m, w_m, otw_m, sow_m, t(h2h_m))
  # `rank_m` is sim-major (n_sims x n_teams); `all_results` rows are team-major
  # (rep(teamlist, each = nsims)), so a plain column-major read — no transpose —
  # lines up team t's sims in order. Transposing here scrambled ranks whenever
  # nsims > 1.
  all_results$Rank <- as.vector(rank_m)

  all_results$Conference <- unlist(.getTeamConferences(all_results$Team))
  all_results$Division <- .getTeamDivisions(all_results$Team)
  all_results$Wildcard <- 100

  all_results <- all_results |>
    dtplyr::lazy_dt() |>
    dplyr::group_by(.data$SimNo, .data$Conference) |>
    dplyr::mutate(ConfRank = rank(.data$Rank)) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data$SimNo, .data$Division) |>
    dplyr::mutate(DivRank = rank(.data$ConfRank)) |>
    dplyr::ungroup() |>
    dplyr::mutate(Playoffs = ifelse(.data$DivRank <= 3, 1, 0)) |>
    dplyr::group_by(.data$SimNo, .data$Conference) |>
    dplyr::arrange(.data$Playoffs, .data$ConfRank) |>
    dplyr::mutate(
      Wildcard = ifelse(.data$Playoffs == 0, dplyr::row_number(), 100)
    ) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$SimNo, .data$Team) |>
    dplyr::select(
      "SimNo",
      "Team",
      "GP",
      "W",
      "OTW",
      "SOW",
      "SOL",
      "OTL",
      "Points",
      "Wildcard",
      "Rank",
      "ConfRank",
      "DivRank",
      "Playoffs"
    ) |>
    tibble::as_tibble()

  all_results[
    !is.na(all_results$Wildcard) & all_results$Wildcard <= 2,
  ]$Playoffs <- 1
  all_results$Wildcard[is.na(all_results$Wildcard)] <- 0
  # all_results$Wildcard<-NULL

  return(all_results)
}


#' Today's Odds
#'
#' @description Determine today's games' odds (if today has games), or a specified date's odds
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#' @param today The date for which you want game odds
#' @param schedule The schedule, default to internal schedule
#' @param expected_mean the mean lambda & mu, used only for regression
#' @param season_percent the percent complete of the season, used for regression
#' @param include_xG Whether to include xG values in reported odds
#'
#' @return a data frame of HomeTeam, AwayTeam, HomeWin, AwayWin, Draw, or NULL if no games today
#' @export
#'
#' @examples todayOdds(today = as.Date("2019-11-01"))
todayOdds <- function(
  params = NULL,
  today = Sys.Date(),
  schedule = HockeyModel::schedule,
  expected_mean = NULL,
  season_percent = NULL,
  include_xG = FALSE
) {
  return(.todayDC(
    params = params,
    today = today,
    schedule = schedule,
    expected_mean = expected_mean,
    season_percent = season_percent,
    include_xG = include_xG
  ))
}


#' Precompute playoff win odds for all home-away team pairings
#'
#' @param teamlist (`character`) Team names to pair.
#' @param params (`list` or `NULL`) Dixon-Coles parameter list.
#' @returns (`data.frame`) Pairwise table with `HomeOdds`.
#' @keywords internal
.getAllHomeAwayOdds <- function(teamlist, params = NULL) {
  params <- .parse_dc_params(params)
  homeAwayOdds <- expand.grid(
    "HomeTeam" = teamlist,
    "AwayTeam" = teamlist,
    stringsAsFactors = FALSE
  )
  homeAwayOdds <- homeAwayOdds[homeAwayOdds$HomeTeam != homeAwayOdds$AwayTeam, ]
  homeAwayOdds$HomeOdds <- purrr::pmap_dbl(
    homeAwayOdds,
    function(HomeTeam, AwayTeam, ...) {
      playoffWin(HomeTeam, AwayTeam, params = params)
    }
  )
  return(homeAwayOdds)
}

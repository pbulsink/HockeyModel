context("test-nhl-dixon-coles-workflow")

test_that("Model params generate OK", {
  params <- suppressWarnings(.update_dc_nhl(save_data = FALSE))
  expect_true(is.list(params))
  expect_true(all(c("m", "rho", "beta", "eta", "k") %in% names(params)))

  # rho is in [-0.5, 0.5] per Dixon-Coles bounds (goalmodel convention)
  expect_gte(params$rho, -0.5)
  expect_lte(params$rho, 0.5)

  # Weibull params are positive and finite for any valid fit. Their
  # magnitudes shift with the goal-distribution shape of the fitted window,
  # so assert sanity (not a specific historical value).
  expect_true(all(is.finite(params$beta)) && params$beta > 0)
  expect_true(all(is.finite(params$eta)) && params$eta > 0)
  expect_true(all(is.finite(params$k)) && params$k > 0)
})

test_that(".update_dc_nhl with historical date works", {
  params <- suppressWarnings(.update_dc_nhl(
    currentDate = as.Date("2019-01-01"),
    save_data = FALSE
  ))
  expect_true(is.list(params))
  expect_true(all(c("m", "rho", "beta", "eta", "k") %in% names(params)))
})

test_that("remainderSeasonDC returns odds table directly", {
  sched <- HockeyModel::scores[
    HockeyModel::scores$Date >= as.Date("2025-10-07") &
      HockeyModel::scores$Date <= as.Date("2025-10-10"),
    c("Date", "HomeTeam", "AwayTeam", "GameID", "GameType", "GameStatus")
  ]
  sched$GameStatus <- "FUT"
  scor <- HockeyModel::scores[
    HockeyModel::scores$Date < as.Date("2025-10-07"),
  ]

  local_mocked_bindings(
    .todayDC = function(today, schedule, ...) {
      day_games <- schedule[schedule$Date == as.Date(today), ]
      data.frame(
        HomeTeam = day_games$HomeTeam,
        AwayTeam = day_games$AwayTeam,
        HomeWin = 0.5,
        AwayWin = 0.3,
        Draw = 0.2,
        GameID = day_games$GameID
      )
    },
    .package = "HockeyModel"
  )

  result <- remainderSeasonDC(
    nsims = 3,
    cores = 1,
    scores = scor,
    schedule = sched,
    odds = TRUE,
    regress = FALSE
  )
  expect_s3_class(result, "data.frame")
  expect_true(all(
    c(
      "HomeTeam",
      "AwayTeam",
      "HomeWin",
      "AwayWin",
      "Draw",
      "GameID",
      "Date"
    ) %in%
      names(result)
  ))
  expect_true(nrow(result) > 0)
})

# #82: .todayDC() must keep GameID even when include_xG = TRUE. A prior version
# dropped GameID on the xG path (`preds$GameID <- NULL`), which broke downstream
# joins that key games by ID. The drop was removed, so both columns survive.
test_that(".todayDC keeps GameID alongside xG columns (#82)", {
  # Use a real matchup from the bundled scores so DCPredict has known teams.
  first <- HockeyModel::scores[1, ]

  result <- .todayDC(
    today = as.Date("2025-11-06"),
    schedule = data.frame(
      Date = as.Date("2025-11-06"),
      HomeTeam = first$HomeTeam,
      AwayTeam = first$AwayTeam,
      GameID = "G1",
      stringsAsFactors = FALSE
    ),
    include_xG = TRUE
  )

  expect_true("GameID" %in% names(result))
  expect_equal(result$GameID, "G1")
  # xG columns are present on the same rows as GameID (not a separate table).
  expect_true(all(c("Home_xG", "Away_xG") %in% names(result)))
})

test_that("remainderSeasonDC accumulates every day's games in order", {
  # Build a 3-day schedule with 2 games each day so the per-day
  # accumulation is exercised across multiple list elements.
  days <- seq.Date(as.Date("2025-11-01"), by = "1 day", length.out = 3)
  teams <- c(
    "Team A",
    "Team B",
    "Team C",
    "Team D",
    "Team E",
    "Team F"
  )
  sched <- data.frame(
    Date = rep(days, each = 2),
    HomeTeam = c(
      teams[1],
      teams[2],
      teams[3],
      teams[4],
      teams[5],
      teams[6]
    ),
    AwayTeam = c(
      teams[2],
      teams[1],
      teams[4],
      teams[3],
      teams[6],
      teams[5]
    ),
    GameID = 1:6,
    GameType = rep("R", 6),
    GameStatus = rep("FUT", 6),
    stringsAsFactors = FALSE
  )
  scor <- data.frame(
    Date = as.Date("2025-10-20"),
    HomeTeam = "Team A",
    AwayTeam = "Team B",
    GameID = 0,
    GameType = "R",
    GameStatus = "FUT",
    stringsAsFactors = FALSE
  )

  local_mocked_bindings(
    .todayDC = function(today, schedule, ...) {
      day_games <- schedule[schedule$Date == as.Date(today), ]
      data.frame(
        HomeTeam = day_games$HomeTeam,
        AwayTeam = day_games$AwayTeam,
        HomeWin = 0.5,
        AwayWin = 0.3,
        Draw = 0.2,
        GameID = day_games$GameID
      )
    },
    .package = "HockeyModel"
  )

  result <- remainderSeasonDC(
    nsims = 3,
    cores = 1,
    scores = scor,
    schedule = sched,
    odds = TRUE,
    regress = FALSE
  )

  expect_s3_class(result, "data.frame")
  # all 6 games across all 3 days are present
  expect_equal(nrow(result), 6)
  expect_setequal(result$GameID, 1:6)
  # games remain in schedule (Date, GameID) order after accumulation
  expect_equal(result$GameID, 1:6)
  # per-day Date is carried through to every row
  expect_true(all(is.Date(result$Date)))
  expect_equal(unique(result$Date), days)
  # odds columns are numeric and present on every row
  expect_true(all(
    c("HomeWin", "AwayWin", "Draw") %in% names(result)
  ))
  expect_false(any(is.na(result$HomeWin)))
  # GameID is numeric (as coerced after accumulation)
  expect_type(result$GameID, "double")
})

test_that("dcPredictMultipleDays warns when falling back from loopless_sim (#68)", {
  # When the primary engine fails, dcPredictMultipleDays() silently fell back
  # to the legacy engine and saved its (potentially inconsistent) results. The
  # fallback is kept (it can recover partial days), but it must be visible.
  days <- seq.Date(as.Date("2025-11-01"), by = "day", length.out = 3)
  teams <- c(
    "Team A",
    "Team B",
    "Team C"
  )
  sched <- data.frame(
    Date = rep(days, each = 2),
    HomeTeam = c(
      teams[1],
      teams[2],
      teams[3]
    ),
    AwayTeam = c(
      teams[2],
      teams[3],
      teams[1]
    ),
    GameID = 1:6,
    GameType = rep("R", 6),
    GameStatus = rep("FUT", 6),
    stringsAsFactors = FALSE
  )
  scor <- data.frame(
    Date = as.Date("2025-10-20"),
    HomeTeam = "Team A",
    AwayTeam = "Team B",
    GameID = 0,
    GameType = "R",
    GameStatus = "FUT",
    stringsAsFactors = FALSE
  )

  local_mocked_bindings(
    .update_dc_nhl = function(...) {
      list(m = NULL, rho = 0, beta = 1, eta = 1, k = 1)
    },
    loopless_sim = function(...) stop("simulated cluster failure"),
    remainderSeasonDC = function(...) {
      list(
        summary_results = data.frame(
          Team = teams[1:2],
          Playoffs = 0.5,
          meanPoints = 180,
          maxPoints = 200,
          minPoints = 160,
          meanWins = 15,
          maxWins = 30,
          meanGP = 82,
          Presidents = 0,
          meanRank = 8,
          bestRank = 1,
          meanDivRank = 4,
          bestDivRank = 1,
          sdPoints = 5,
          sdWins = 3,
          sdRank = 2,
          sdDivRank = 1
        )
      )
    },
    .package = "HockeyModel"
  )

  dir <- tempfile("dcPredictMultipleDays-test")
  msgs <- character()
  warns <- character()
  out <- withCallingHandlers(
    dcPredictMultipleDays(
      start = days[1],
      end = days[3],
      scores = scor,
      schedule = sched,
      filedir = dir,
      nsims = 2,
      cores = 1,
      likelihood_graphic = FALSE
    ),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  # The fallback fired on every day and each firing is reported as a warning.
  expect_equal(length(warns), length(days))
  expect_true(all(grepl("falling back", warns, ignore.case = TRUE)))
  # And the legacy engine's results were still saved for those days.
  expect_equal(
    length(list.files(dir, pattern = "-predictions\\.RDS$")),
    length(days)
  )
})

test_that("loopless_sim returns summary and raw results", {
  sched <- HockeyModel::scores[
    HockeyModel::scores$Date >= as.Date("2025-10-07") &
      HockeyModel::scores$Date <= as.Date("2025-10-10"),
    c("Date", "HomeTeam", "AwayTeam", "GameID", "GameType", "GameStatus")
  ]
  sched$GameStatus <- "FUT"
  scor <- HockeyModel::scores[
    HockeyModel::scores$Date < as.Date("2025-10-07"),
  ]
  odds_table <- sched[, c("Date", "HomeTeam", "AwayTeam", "GameID")]
  odds_table$HomeWin <- 0.5
  odds_table$AwayWin <- 0.3
  odds_table$Draw <- 0.2
  odds_table <- odds_table[, c(
    "HomeTeam",
    "AwayTeam",
    "HomeWin",
    "AwayWin",
    "Draw",
    "GameID",
    "Date"
  )]

  local_mocked_bindings(
    getSeason = function(gamedate = Sys.Date()) "20192020",
    getSeasonStartDate = function(season = NULL, schedule = NULL) {
      as.Date("2025-10-07")
    },
    sim_engine = function(all_season, nsims, params = NULL) {
      teams <- sort(unique(c(all_season$HomeTeam, all_season$AwayTeam)))
      data.frame(
        SimNo = rep(1, length(teams)),
        Team = teams,
        GP = rep(1, length(teams)),
        W = rep(1, length(teams)),
        OTW = rep(0, length(teams)),
        SOW = rep(0, length(teams)),
        SOL = rep(0, length(teams)),
        OTL = rep(0, length(teams)),
        Points = rep(2, length(teams)),
        Wildcard = rep(0, length(teams)),
        Rank = seq_along(teams),
        ConfRank = seq_along(teams),
        DivRank = rep(1, length(teams)),
        Playoffs = rep(1, length(teams))
      )
    },
    .package = "HockeyModel"
  )

  result <- loopless_sim(
    nsims = 4,
    cores = 1,
    schedule = sched,
    scores = scor,
    odds_table = odds_table,
    likelihood_graphic = FALSE
  )

  expect_true(is.list(result))
  expect_true(all(c("summary_results", "raw_results") %in% names(result)))
  expect_s3_class(result$summary_results, "tbl_df")
  expect_s3_class(result$raw_results, "data.frame")
})

# ============ DC Playoffs tests ============
test_that("DC Playoffs functions", {
  po_odds <- playoffDC("Toronto Maple Leafs", "Carolina Hurricanes")
  expect_lt(po_odds, 1)
  expect_gt(po_odds, 0)
})

test_that("playoffDC returns numeric probability", {
  result <- playoffDC("Toronto Maple Leafs", "Carolina Hurricanes")
  expect_true(is.numeric(result))
  expect_equal(length(result), 1)
})

test_that("playoffDC same team near 0.5", {
  result <- playoffDC("Toronto Maple Leafs", "Toronto Maple Leafs")
  expect_true(abs(result - 0.5) < 0.1)
})

# ============ .todayDC tests ============
test_that("DC Today returns data or NULL", {
  tmpdir <- withr::local_tempdir()
  withr::local_options("HockeyModel.prediction.path" = tmpdir)

  today_odds <- .todayDC(today = as.Date("2019-11-01"))
  expect_true(is.null(today_odds) || is.data.frame(today_odds))

  if (!is.null(today_odds)) {
    expect_true("HomeTeam" %in% colnames(today_odds))
    expect_true("AwayTeam" %in% colnames(today_odds))
  }
})

test_that(".todayDC returns NULL for no games", {
  result <- .todayDC(today = as.Date("2020-07-15"))
  expect_null(result)
})

test_that(".todayDC odds sum to 1 when available", {
  sched <- HockeyModel::scores
  sched <- sched[sched$Date > as.Date("2019-10-01"), ]
  sched <- sched[sched$Date < as.Date("2019-12-31"), ]
  today_odds <- .todayDC(today = as.Date("2019-11-01"), schedule = sched)
  if (!is.null(today_odds) && nrow(today_odds) > 0) {
    for (i in seq_len(nrow(today_odds))) {
      expect_equal(
        today_odds$HomeWin[i] + today_odds$AwayWin[i] + today_odds$Draw[i],
        1,
        tolerance = 1e-10
      )
    }
  }
})

# ── .todayDC (PWHL) ────────────────────────────────────────────────────────────

test_that(".todayDC returns NULL when no PWHL games today", {
  scores <- make_pwhl_scores(30)
  params <- make_pwhl_params(scores)
  sched <- make_pwhl_schedule(scores)
  result <- .todayDC(
    params = params,
    today = as.Date("1900-01-01"),
    schedule = sched,
    draws = TRUE
  )
  expect_null(result)
})

test_that(".todayDC returns correct columns when PWHL games exist", {
  scores <- make_pwhl_scores(30)
  params <- make_pwhl_params(scores)
  sched <- make_pwhl_schedule(scores)
  today <- sched$Date[1]
  result <- .todayDC(
    params = params,
    today = today,
    schedule = sched,
    draws = TRUE
  )
  expect_true(is.data.frame(result))
  expect_true(all(
    c("HomeTeam", "AwayTeam", "HomeWin", "AwayWin", "Draw", "GameID") %in%
      names(result)
  ))
  expect_true(all(result$HomeWin >= 0 & result$HomeWin <= 1))
  expect_true(all(result$AwayWin >= 0 & result$AwayWin <= 1))
})

test_that(".todayDC rejects non-Date today", {
  expect_error(.todayDC(today = "not-a-date"), class = "rlang_error")
})

# #81: remainderSeasonDC(mu_lambda = TRUE) must compute expected goals from the
# supplied params$m, not the bundled HockeyModel::m, so backtests at historical
# dates don't leak current-season coefficients.
test_that("remainderSeasonDC(mu_lambda = TRUE) uses params$m, not package data (#81)", {
  # A model whose known teams are disjoint from the schedule's teams: every
  # game takes the both-unseen recovery path and must yield the historical
  # constants computed against this model, not HockeyModel::m.
  fake_m <- list(
    coefficients = c(
      `TeamZebra` = 0.1,
      `OpponentZebra` = -0.2,
      Home = 0.3
    ),
    data = data.frame(Team = "Zebra", Opponent = "Zebra")
  )

  days <- seq.Date(as.Date("2025-11-01"), by = "1 day", length.out = 2)
  sched <- data.frame(
    Date = rep(days, each = 1),
    HomeTeam = c("Alpha City", "Beta Town"),
    AwayTeam = c("Gamma Village", "Delta County"),
    GameID = 1:2,
    GameType = c("R", "R"),
    GameStatus = c("FUT", "FUT"),
    stringsAsFactors = FALSE
  )
  scor <- data.frame(
    Date = as.Date("2025-10-20"),
    HomeTeam = "Alpha City",
    AwayTeam = "Beta Town",
    GameID = 0,
    GameType = "R",
    GameStatus = "Final",
    stringsAsFactors = FALSE
  )

  local_mocked_bindings(
    .todayDC = function(today, schedule, ...) {
      day_games <- schedule[schedule$Date == as.Date(today), ]
      data.frame(
        HomeTeam = day_games$HomeTeam,
        AwayTeam = day_games$AwayTeam,
        HomeWin = 0.5,
        AwayWin = 0.3,
        Draw = 0.2,
        GameID = day_games$GameID
      )
    },
    .package = "HockeyModel"
  )

  result <- remainderSeasonDC(
    nsims = 1,
    cores = 1,
    scores = scor,
    schedule = sched,
    params = list(m = fake_m),
    odds = FALSE,
    regress = FALSE,
    mu_lambda = TRUE
  )

  expect_equal(nrow(result), 2)
  # Both-unseen recovery constants (see .DCPredictErrorRecover()).
  expect_equal(unname(result$lambda), rep(3.319624, 2))
  expect_equal(unname(result$mu), rep(2.827417, 2))
})

# ============ dcPredictMultipleDays likelihood plot (#106) ============

test_that("dcPredictMultipleDays plots the point likelihood exactly once for today (#106)", {
  # Previously the graphic was built twice on the current day: inside
  # loopless_sim() and again from this function. The inner call is disabled;
  # only the post-save plot in this function should run, and saving must be
  # unaffected by releasing the raw results early.
  plot_calls <- new.env()
  plot_calls$n <- 0L

  local_mocked_bindings(
    .update_dc_nhl = function(...) {
      list(m = NULL, rho = 0, beta = 1, eta = 1, k = 1)
    },
    loopless_sim = function(...) {
      teams <- c("Team A", "Team B")
      list(
        summary_results = data.frame(
          Team = teams,
          Playoffs = 0.5,
          meanPoints = 180,
          meanGP = 82
        ),
        raw_results = data.frame(SimNo = 1:2, Team = rep(teams, each = 2))
      )
    },
    plot_point_likelihood = function(...) {
      plot_calls$n <- plot_calls$n + 1L
      invisible(NULL)
    },
    .package = "HockeyModel"
  )

  days <- seq.Date(Sys.Date() - 2, by = "day", length.out = 3)
  teams <- c("Team A", "Team B")
  sched <- data.frame(
    Date = days,
    HomeTeam = teams[1],
    AwayTeam = teams[2],
    GameID = 1:3,
    GameType = rep("R", 3),
    GameStatus = rep("FUT", 3),
    stringsAsFactors = FALSE
  )
  scor <- data.frame(
    Date = days[1] - 1,
    HomeTeam = teams[1],
    AwayTeam = teams[2],
    GameID = 0,
    GameType = "R",
    GameStatus = "FUT",
    stringsAsFactors = FALSE
  )

  dir <- tempfile("dcPredictMultipleDays-plot-test")
  out <- dcPredictMultipleDays(
    start = days[1],
    end = Sys.Date(),
    scores = scor,
    schedule = sched,
    filedir = dir,
    nsims = 2,
    cores = 1,
    likelihood_graphic = TRUE
  )

  expect_true(out)
  # Exactly one plot for the whole multi-day run (today only).
  expect_equal(plot_calls$n, 1L)
  # Early release of raw results must not break saving.
  expect_equal(length(list.files(dir, pattern = "-predictions\\.RDS$")), 3L)
})

test_that("dcPredictMultipleDays(likelihood_graphic = FALSE) never plots (#106)", {
  plot_calls <- new.env()
  plot_calls$n <- 0L

  local_mocked_bindings(
    .update_dc_nhl = function(...) {
      list(m = NULL, rho = 0, beta = 1, eta = 1, k = 1)
    },
    loopless_sim = function(...) {
      teams <- c("Team A", "Team B")
      list(
        summary_results = data.frame(
          Team = teams,
          Playoffs = 0.5,
          meanPoints = 180,
          meanGP = 82
        ),
        raw_results = data.frame(SimNo = 1:2, Team = rep(teams, each = 2))
      )
    },
    plot_point_likelihood = function(...) {
      plot_calls$n <- plot_calls$n + 1L
      invisible(NULL)
    },
    .package = "HockeyModel"
  )

  days <- seq.Date(Sys.Date() - 1, by = "day", length.out = 2)
  teams <- c("Team A", "Team B")
  sched <- data.frame(
    Date = days,
    HomeTeam = teams[1],
    AwayTeam = teams[2],
    GameID = 1:2,
    GameType = rep("R", 2),
    GameStatus = rep("FUT", 2),
    stringsAsFactors = FALSE
  )
  scor <- data.frame(
    Date = days[1] - 1,
    HomeTeam = teams[1],
    AwayTeam = teams[2],
    GameID = 0,
    GameType = "R",
    GameStatus = "FUT",
    stringsAsFactors = FALSE
  )

  dir <- tempfile("dcPredictMultipleDays-noplot-test")
  dcPredictMultipleDays(
    start = days[1],
    end = Sys.Date(),
    scores = scor,
    schedule = sched,
    filedir = dir,
    nsims = 2,
    cores = 1,
    likelihood_graphic = FALSE
  )

  expect_equal(plot_calls$n, 0L)
})

# ============ league-wide points-pace guard (#68) ============

test_that(".valid_sim_points_pace rejects sub-2.15 league-average pace (#68)", {
  # A stable full-season NHL sim averages ~2.21 points per game (each game
  # awards 2 points, plus a bonus point for overtime). The #68 instability left
  # the whole league well under that, so the guard rejects low paces. The pace
  # is 2 * sum(meanPoints) / sum(meanGP) from the sim output itself: the sums
  # are per team-game (~1.11), and each game awards points to two teams.
  good <- data.frame(
    Team = c("A", "B"),
    meanPoints = c(90, 92),
    meanGP = c(41, 41)
  )
  bad <- data.frame(
    Team = c("A", "B"),
    meanPoints = c(42, 44),
    meanGP = c(41, 41)
  )

  expect_true(.valid_sim_points_pace(good))
  expect_false(.valid_sim_points_pace(bad))
  # 2 * 88 / 82 = 2.146 -> reject; 2 * 89 / 82 = 2.171 -> accept (threshold 2.15)
  expect_false(.valid_sim_points_pace(data.frame(
    Team = "A",
    meanPoints = 88,
    meanGP = 82
  )))
  expect_true(.valid_sim_points_pace(data.frame(
    Team = "A",
    meanPoints = 89,
    meanGP = 82
  )))
})

test_that(".valid_sim_points_pace rejects malformed inputs", {
  expect_false(.valid_sim_points_pace(NULL))
  expect_false(.valid_sim_points_pace(data.frame(x = 1)))
  # Missing meanGP.
  expect_false(.valid_sim_points_pace(data.frame(meanPoints = 100)))
  # Zero / non-finite total games.
  expect_false(.valid_sim_points_pace(data.frame(
    meanPoints = 100,
    meanGP = 0
  )))
  expect_false(.valid_sim_points_pace(data.frame(
    meanPoints = 100,
    meanGP = NA_real_
  )))
})

test_that("dcPredictMultipleDays skips saving an implausible simulation (#68)", {
  days <- seq.Date(as.Date("2025-11-01"), by = "day", length.out = 2)
  teams <- c("Team A", "Team B")
  sched <- data.frame(
    Date = rep(days, each = 2),
    HomeTeam = rep(teams, 2),
    AwayTeam = rep(rev(teams), 2),
    GameID = 1:4,
    GameType = rep("R", 4),
    GameStatus = rep("FUT", 4),
    stringsAsFactors = FALSE
  )
  scor <- data.frame(
    Date = as.Date("2025-10-20"),
    HomeTeam = teams[1],
    AwayTeam = teams[2],
    GameID = 0,
    GameType = "R",
    GameStatus = "FUT",
    stringsAsFactors = FALSE
  )

  # loopless_sim "succeeds" but returns an implausibly low league pace.
  local_mocked_bindings(
    .update_dc_nhl = function(...) {
      list(m = NULL, rho = 0, beta = 1, eta = 1, k = 1)
    },
    loopless_sim = function(...) {
      list(
        summary_results = data.frame(
          Team = teams,
          meanPoints = c(30, 31),
          meanGP = c(41, 41)
        ),
        raw_results = data.frame(SimNo = 1:2, Team = rep(teams, each = 2))
      )
    },
    # The legacy fallback also returns an implausible pace, so nothing is saved.
    remainderSeasonDC = function(...) {
      list(
        summary_results = data.frame(
          Team = teams,
          meanPoints = c(30, 32),
          meanGP = c(41, 41)
        )
      )
    },
    .package = "HockeyModel"
  )

  dir <- tempfile("dcPredictMultipleDays-guard-test")
  warns <- character()
  withCallingHandlers(
    dcPredictMultipleDays(
      start = days[1],
      end = days[2],
      scores = scor,
      schedule = sched,
      filedir = dir,
      nsims = 2,
      cores = 1,
      likelihood_graphic = FALSE
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  # Both engines were rejected as implausible each day.
  expect_true(any(grepl("implausible", warns, ignore.case = TRUE)))
  # Nothing was written for either day.
  expect_equal(length(list.files(dir, pattern = "-predictions\\.RDS$")), 0L)
})

test_that(".valid_todays_predictions reads the latest snapshot and gates (#68)", {
  dir <- tempfile("valid-todays-test")
  dir.create(dir)
  saveRDS(
    data.frame(Team = c("A", "B"), meanPoints = c(90, 92), meanGP = c(41, 41)),
    file.path(dir, paste0(Sys.Date(), "-predictions.RDS"))
  )

  expect_true(.valid_todays_predictions(data_dir = dir))

  # Overwrite with an implausible snapshot.
  saveRDS(
    data.frame(Team = c("A", "B"), meanPoints = c(30, 31), meanGP = c(41, 41)),
    file.path(dir, paste0(Sys.Date(), "-predictions.RDS"))
  )
  expect_false(.valid_todays_predictions(data_dir = dir))
})

test_that(".valid_todays_predictions returns FALSE when no snapshot exists", {
  dir <- tempfile("valid-todays-empty-test")
  dir.create(dir)
  expect_false(.valid_todays_predictions(data_dir = dir))
})

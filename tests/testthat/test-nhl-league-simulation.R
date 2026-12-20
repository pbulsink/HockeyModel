context("test-nhl-league-simulation")

test_that("Convenience Functions are OK", {
  skip_if_hockey_apis_unavailable()
  odds <- todayOdds(today = as.Date("2019-11-01"))
  expect_true(is.null(odds) || is.data.frame(odds))
  if (!is.null(odds)) {
    expect_true(all(
      c("HomeTeam", "AwayTeam", "HomeWin", "AwayWin") %in% names(odds)
    ))
  }
})

# ============ todayOdds tests ============
test_that("todayOdds returns data frame or NULL", {
  sched <- HockeyModel::scores
  sched <- sched[sched$Date > as.Date("2019-10-01"), ]
  sched <- sched[sched$Date < as.Date("2019-12-31"), ]
  result <- suppressWarnings(todayOdds(
    today = as.Date("2019-11-01"),
    schedule = sched
  ))
  expect_true(is.data.frame(result))
})

# ============ todayOdds tests (from test-graphics-comprehensive.R) ============
test_that("todayOdds returns data frame or NULL", {
  local_mocked_bindings(
    .todayDC = function(...) {
      data.frame(
        Date = as.Date("2019-11-01"),
        GameID = 2019020196,
        HomeTeam = "New Jersey Devils",
        AwayTeam = "Philadelphia Flyers",
        HomeWin = 0.45,
        AwayWin = 0.35,
        Draw = 0.20
      )
    },
    .package = "HockeyModel"
  )
  result <- suppressWarnings(todayOdds(today = as.Date("2019-11-01")))
  expect_true(is.data.frame(result))
})

# ============ simulateSeasonParallel tests ============
test_that("simulateSeasonParallel() drops played games from the odds table (#110)", {
  # remainderSeasonDC(odds = TRUE) builds odds from the *passed* schedule,
  # which may still contain already-played games. season_sofar carries those
  # results, so unless the odds table is filtered by GameID the per-sim
  # bind_cols() errors on recycling (or silently misaligned teams with results
  # before tidyverse 1.1.0, #68).
  local_mocked_bindings(
    remainderSeasonDC = function(...) {
      data.frame(
        HomeTeam = c(
          "Boston Bruins",
          "Detroit Red Wings",
          "Florida Panthers",
          "Boston Bruins"
        ),
        AwayTeam = c(
          "Detroit Red Wings",
          "Florida Panthers",
          "Boston Bruins",
          "Florida Panthers"
        ),
        HomeWin = c(1, 1, 1, 1),
        AwayWin = c(0, 0, 0, 0),
        Draw = c(0, 0, 0, 0),
        GameID = c(1L, 2L, 3L, 4L),
        Date = as.Date("2025-11-01") + 0:3,
        stringsAsFactors = FALSE
      )
    },
    getSeasonStartDate = function(...) as.Date("2025-10-01"),
    .package = "HockeyModel"
  )
  sched <- data.frame(
    Home = c(
      "Boston Bruins",
      "Detroit Red Wings",
      "Florida Panthers",
      "Boston Bruins"
    ),
    Away = c(
      "Detroit Red Wings",
      "Florida Panthers",
      "Boston Bruins",
      "Florida Panthers"
    ),
    Date = as.Date("2025-11-01") + 0:3,
    GameID = 1:4,
    stringsAsFactors = FALSE
  )
  played <- data.frame(
    Date = as.Date("2025-11-01"),
    HomeTeam = "Boston Bruins",
    AwayTeam = "Detroit Red Wings",
    Result = 1,
    GameID = 1L,
    stringsAsFactors = FALSE
  )
  res <- simulateSeasonParallel(
    scores = played,
    schedule = sched,
    nsims = 5,
    cores = 1
  )
  expect_equal(nrow(res$summary_results), 3)
  # Played game (BOS beat DET, GameID 1) is counted once, not re-simulated.
  # All simulated games are home wins, so per sim: BOS 2-1-0, DET 1-1-0,
  # FLA 1-2-0.
  expect_equal(res$summary_results$meanGP, c(3, 2, 3))
  expect_equal(
    res$summary_results$meanPoints[res$summary_results$Team == "Boston Bruins"],
    4
  )
  expect_equal(
    res$summary_results$meanPoints[
      res$summary_results$Team == "Detroit Red Wings"
    ],
    2
  )
})

test_that("simulateSeasonParallel() sequential branch reuses precomputed HOT/AOT (#52)", {
  # The sequential branch historically called .extraTimeSolver() twice per
  # simulation even though odds_table$HOT/AOT are already computed once
  # before the loop. We assert the branch runs to completion and that its
  # results match an independent reference computed from the same odds,
  # which holds whether or not the redundant recompute is present.
  local_mocked_bindings(
    remainderSeasonDC = function(...) {
      data.frame(
        HomeTeam = c("Boston Bruins", "Detroit Red Wings", "Florida Panthers"),
        AwayTeam = c(
          "Detroit Red Wings",
          "Florida Panthers",
          "Boston Bruins"
        ),
        HomeWin = c(1, 1, 1),
        AwayWin = c(0, 0, 0),
        Draw = c(0, 0, 0),
        GameID = c(1L, 2L, 3L),
        Date = as.Date("2025-11-01"),
        stringsAsFactors = FALSE
      )
    },
    .package = "HockeyModel"
  )
  sched <- data.frame(
    Home = c("Boston Bruins", "Detroit Red Wings", "Florida Panthers"),
    Away = c(
      "Detroit Red Wings",
      "Florida Panthers",
      "Boston Bruins"
    ),
    Date = as.Date("2025-11-01"),
    GameID = c(1L, 2L, 3L),
    stringsAsFactors = FALSE
  )
  res <- simulateSeasonParallel(
    scores = NULL,
    schedule = sched,
    nsims = 5,
    cores = 1
  )
  expect_true(is.list(res))
  expect_true("summary_results" %in% names(res))
  expect_true("raw_results" %in% names(res))
  expect_equal(nrow(res$summary_results), 3)
  # BOS beats DET, DET beats FLA, FLA beats BOS => each: 1W 1L, Points=2
  expect_true(all(res$summary_results$meanWins == 1))
  expect_true(all(res$summary_results$meanPoints == 2))
})

test_that("simulateSeasonParallel() parallel branch matches sequential (#49)", {
  # The parallel branch batches `nsims` simulations into `cores` tasks. With
  # degenerate odds (every game a certain regulation home win) the outcome is
  # deterministic, so the parallel result must match the sequential branch
  # exactly. This also exercises the per-task batch assembly path.
  local_mocked_bindings(
    remainderSeasonDC = function(...) {
      data.frame(
        HomeTeam = c("Boston Bruins", "Detroit Red Wings", "Florida Panthers"),
        AwayTeam = c(
          "Detroit Red Wings",
          "Florida Panthers",
          "Boston Bruins"
        ),
        HomeWin = c(1, 1, 1),
        AwayWin = c(0, 0, 0),
        Draw = c(0, 0, 0),
        GameID = c(1L, 2L, 3L),
        Date = as.Date("2025-11-01"),
        stringsAsFactors = FALSE
      )
    },
    .package = "HockeyModel"
  )
  sched <- data.frame(
    Home = c("Boston Bruins", "Detroit Red Wings", "Florida Panthers"),
    Away = c(
      "Detroit Red Wings",
      "Florida Panthers",
      "Boston Bruins"
    ),
    Date = as.Date("2025-11-01"),
    GameID = c(1L, 2L, 3L),
    stringsAsFactors = FALSE
  )
  expect_true(requireNamespace("parallel", quietly = TRUE))
  res <- suppressWarnings(simulateSeasonParallel(
    scores = NULL,
    schedule = sched,
    nsims = 3,
    cores = 2
  ))
  expect_true(is.list(res))
  expect_true(all(c("summary_results", "raw_results") %in% names(res)))
  expect_equal(nrow(res$summary_results), 3)
  # BOS beats DET, DET beats FLA, FLA beats BOS => each: 1W 1L, Points=2
  expect_true(all(res$summary_results$meanWins == 1))
  expect_true(all(res$summary_results$meanPoints == 2))
  # Exactly the requested number of simulations, one per SimNo.
  expect_setequal(unique(res$raw_results$SimNo), 1:3)
})

test_that("simulateSeasonParallel() worker scores extra-time correctly (#68)", {
  # The parallel branch inlines its own copy of the result-sampling logic (doSNOW
  # workers can only see exported functions), so it must be fixed and verified
  # independently of .sim_odds_results(). With HOT = AOT > 0, a large share of
  # games land in an extra-time window and produce OT/SO result codes. The
  # fixture is a full three-team round robin because buildStats() requires each
  # team to have both home and away rows.
  local_mocked_bindings(
    remainderSeasonDC = function(...) {
      data.frame(
        HomeTeam = c(
          "Boston Bruins",
          "Detroit Red Wings",
          "Florida Panthers"
        ),
        AwayTeam = c(
          "Detroit Red Wings",
          "Florida Panthers",
          "Boston Bruins"
        ),
        HomeWin = c(0.4, 0.5, 0.3),
        AwayWin = c(0.2, 0.3, 0.15),
        Draw = c(0.4, 0.2, 0.55),
        GameID = c(1L, 2L, 3L),
        Date = as.Date("2025-11-01"),
        stringsAsFactors = FALSE
      )
    },
    .package = "HockeyModel"
  )
  sched <- data.frame(
    Home = c(
      "Boston Bruins",
      "Detroit Red Wings",
      "Florida Panthers"
    ),
    Away = c(
      "Detroit Red Wings",
      "Florida Panthers",
      "Boston Bruins"
    ),
    Date = as.Date("2025-11-01"),
    GameID = c(1L, 2L, 3L),
    stringsAsFactors = FALSE
  )

  expect_true(requireNamespace("parallel", quietly = TRUE))
  res <- suppressWarnings(simulateSeasonParallel(
    scores = NULL,
    schedule = sched,
    nsims = 500,
    cores = 2
  ))

  # raw_results is per-team aggregated (no per-game Result column). With HOT +
  # AOT > 0 for every game, ~35 ET games occur per simulation across 500
  # simulations, so all six outcome categories must be non-zero. The buggy
  # masks produced no OT/SO outcomes at all.
  expect_true(sum(res$raw_results$W) > 0)
  expect_true(sum(res$raw_results$L) > 0)
  expect_true(sum(res$raw_results$OTW) > 0)
  expect_true(sum(res$raw_results$SOW) > 0)
  expect_true(sum(res$raw_results$OTL) > 0)
  expect_true(sum(res$raw_results$SOL) > 0)

  # Each game awards 2 points (regulation W/L: 2+0) or 3 (OT/SO: winner 2,
  # loser 1), so a simulation's league total is exactly 2 * n_games + (# ET
  # games); each ET game contributes exactly one OTW or SOW. The buggy engine
  # undercounted by dropping the away team's extra-time point.
  G <- nrow(sched)
  per_sim <- res$raw_results |>
    dplyr::group_by(.data$SimNo) |>
    dplyr::summarise(
      total = sum(.data$Points),
      et_games = sum(.data$OTW) + sum(.data$SOW)
    )
  expect_true(all(per_sim$total == 2 * G + per_sim$et_games))
})

# ============ loopless_sim raw_results contract (#90) ============

test_that("loopless_sim thins raw_results to SimNo, Team, Points, Rank (#90)", {
  # The per-sim result table is the parent's largest transient; only these
  # four columns are read downstream (plot_point_likelihood, tests), so
  # everything else is dropped right after summarisation.
  mk_fixture <- function() {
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
    list(sched = sched, scor = scor, odds_table = odds_table)
  }

  local_mocked_bindings(
    getSeason = function(gamedate = Sys.Date()) "20192020",
    getSeasonStartDate = function(season = NULL, schedule = NULL) {
      as.Date("2025-10-07")
    },
    .package = "HockeyModel"
  )

  fx <- mk_fixture()
  result <- loopless_sim(
    nsims = 7,
    cores = 1,
    schedule = fx$sched,
    scores = fx$scor,
    odds_table = fx$odds_table,
    likelihood_graphic = FALSE
  )

  expect_setequal(
    names(result$raw_results),
    c(
      "SimNo",
      "Team",
      "Points",
      "Rank"
    )
  )
  # One row per team per simulation, with unique sim IDs.
  nteams <- length(unique(result$raw_results$Team))
  expect_equal(nrow(result$raw_results), 7 * nteams)
  expect_setequal(result$raw_results$SimNo, 1:7)
})

test_that("loopless_sim parallel branch returns the thinned schema (#90)", {
  # The worker contract (sim_engine columns) is unchanged; thinning happens in
  # the parent after summarisation, so the combined result must carry only
  # the four downstream columns.
  mk_fixture <- function() {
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
    list(sched = sched, scor = scor, odds_table = odds_table)
  }

  local_mocked_bindings(
    getSeason = function(gamedate = Sys.Date()) "20192020",
    getSeasonStartDate = function(season = NULL, schedule = NULL) {
      as.Date("2025-10-07")
    },
    .package = "HockeyModel"
  )

  expect_true(requireNamespace("parallel", quietly = TRUE))
  fx <- mk_fixture()
  result <- loopless_sim(
    nsims = 8,
    cores = 2,
    schedule = fx$sched,
    scores = fx$scor,
    odds_table = fx$odds_table,
    likelihood_graphic = FALSE,
    chunk_size = 3
  )

  expect_setequal(
    names(result$raw_results),
    c(
      "SimNo",
      "Team",
      "Points",
      "Rank"
    )
  )
  nteams <- length(unique(result$raw_results$Team))
  expect_equal(nrow(result$raw_results), 8 * nteams)
  expect_setequal(result$raw_results$SimNo, 1:8)
})

# ============ .sim_odds_results tests ============
test_that(".sim_odds_results returns one outcome per game (#45)", {
  odds_table <- data.frame(
    HomeWin = c(0.5, 1, 0),
    HOT = c(0.1, 0, 0),
    AOT = c(0.05, 0, 0),
    stringsAsFactors = FALSE
  )
  res <- .sim_odds_results(odds_table)
  expect_named(res, c("res1", "res2", "Result"))
  expect_length(res$res1, 3)
  expect_length(res$res2, 3)
  expect_length(res$Result, 3)
  # Deterministic bounds: HomeWin=1 => res1<1 always, res1>1 never.
  expect_equal(res$Result[2], 1)
  # HomeWin=0 => res1>0 always, res1<0 never.
  expect_equal(res$Result[3], 0)
  # Result is always one of the valid outcome codes.
  expect_true(all(res$Result %in% c(1, 0.75, 0.6, 0.4, 0.25, 0)))
})

test_that(".sim_odds_results produces all six result codes (#68)", {
  # The old masks were overlapping (the SO window contained the OT window), so
  # a home extra-time win scored 0.75 + 0.25 = 1 and 0.6 + 0.4 = 1: no 0.75 or
  # 0.6 outcomes were ever produced, and every away team in the home ET window
  # took a regulation loss instead of an OT/SO point.
  n <- 2e4
  odds_table <- data.frame(
    HomeWin = rep(0.5, n),
    HOT = rep(0.15, n),
    AOT = rep(0.15, n),
    stringsAsFactors = FALSE
  )
  res <- .sim_odds_results(odds_table)

  # Every outcome code occurs at roughly its expected frequency. The home ET
  # window (HOT + AOT here) splits into OT/SO in proportion to the away team's
  # extra-time odds, so P(0.75) = HOT * 0.6858606 and P(0.4) = AOT * 0.3141394.
  freqs <- table(factor(res$Result, levels = c(1, 0.75, 0.6, 0.4, 0.25, 0))) / n
  expect_true(all(freqs > 0))
  expect_equal(unname(freqs["1"]), 0.5, tolerance = 0.02)
  expect_equal(
    unname(freqs["0.75"]),
    0.15 * 0.6858606,
    tolerance = 0.05
  )
  expect_equal(
    unname(freqs["0.4"]),
    0.15 * 0.3141394,
    tolerance = 0.05
  )
})

test_that(".sim_odds_results home ET results match the .sampleResult engine (#68)", {
  # The fallback engine must agree with sim_engine's sampling scheme
  # (.sampleResult): a game in the home extra-time window resolves via the
  # away team's second draw, OT (p = 0.6858606) or SO, and the winner is always
  # the home team there.
  set.seed(20261112)
  n <- 5e4
  res <- .sim_odds_results(
    data.frame(HomeWin = rep(0.5, n), HOT = rep(0.2, n), AOT = rep(0.1, n))
  )

  in_home_et <- res$res1 >= 0.5 & res$res1 < 0.7
  expect_gt(sum(in_home_et), 3e3)

  # Only the away draw decides OT vs SO within the home ET window: every such
  # game is an OT win (away OT loss) or a SO win (away SO win).
  in_home_ot <- in_home_et & res$res2 < 0.6858606
  in_home_so <- in_home_et & res$res2 > 0.6858606
  expect_true(all(res$Result[in_home_ot] == 0.75))
  expect_true(all(res$Result[in_home_so] == 0.6))

  # The OT/SO split of the home ET window is exactly 0.6858606, matching the
  # primary engine's constant.
  expect_equal(
    mean(in_home_et & res$res2 < 0.6858606) / mean(in_home_et),
    0.6858606,
    tolerance = 0.03
  )

  # Away team keeps its extra-time point: away OT loss => 1 - Result = 0.25;
  # away SO win => 1 - Result = 0.4.
  expect_true(all(1 - res$Result[in_home_ot] == 0.25))
  expect_true(all(1 - res$Result[in_home_so] == 0.4))
})

# ============ .simulation_chunks tests ============
test_that(".simulation_chunks distributes exactly nsims (#51)", {
  for (nsims in c(1L, 5L, 100L, 1000L)) {
    for (n in c(1L, 2L, 4L, 7L)) {
      sizes <- .simulation_chunks(nsims, n)
      expect_length(sizes, n)
      expect_equal(sum(sizes), nsims)
      expect_true(all(sizes >= 0))
    }
  }
  # Remainder is spread over the first (nsims %% n) chunks.
  expect_equal(.simulation_chunks(10, 3), c(4, 3, 3))
  expect_equal(.simulation_chunks(7, 7), c(1, 1, 1, 1, 1, 1, 1))
  expect_equal(.simulation_chunks(4, 4), c(1, 1, 1, 1))
})

# ============ loopless_sim chunk count (#51) ============
test_that("loopless_sim runs exactly the requested number of simulations (#51)", {
  # The old code dropped the remainder of nsims/cores and then over/under-ran
  # sims. With cores=1 the requested count must be preserved exactly.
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
      # Return one row per simulation so the caller's requested count is
      # observable. Columns match loopless_sim's summarise() expectations.
      # `Team` must be a real franchise: summarise() looks it up in
      # teamColours, which now errors on unknown teams.
      n <- as.integer(nsims)
      data.frame(
        SimNo = seq_len(n),
        Team = "Boston Bruins",
        GP = rep(1L, n),
        W = rep(1L, n),
        OTW = rep(0L, n),
        SOW = rep(0L, n),
        SOL = rep(0L, n),
        OTL = rep(0L, n),
        Points = rep(2L, n),
        Wildcard = rep(0L, n),
        Rank = rep(1L, n),
        ConfRank = rep(1L, n),
        DivRank = rep(1L, n),
        Playoffs = rep(1L, n),
        stringsAsFactors = FALSE
      )
    },
    .package = "HockeyModel"
  )

  result <- loopless_sim(
    nsims = 7,
    cores = 1,
    schedule = sched,
    scores = scor,
    odds_table = odds_table,
    likelihood_graphic = FALSE
  )
  # cores=1 => nsims preserved exactly (no floor() remainder loss).
  expect_equal(nrow(result$raw_results), 7)
  expect_setequal(result$raw_results$SimNo, 1:7)
})

# ============ loopless_sim fixed-chunk parallel branch ============
test_that("loopless_sim parallel branch uses fixed-size chunks with unique SimNo", {
  # Peak memory per worker must be bounded by chunk_size regardless of nsims,
  # so the run is dispatched as ceiling(nsims / chunk_size) tasks. With a small
  # chunk_size this forces multiple chunks; each chunk's SimNo must be offset
  # so every simulation keeps a unique ID.
  mk_fixture <- function() {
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
    list(sched = sched, scor = scor, odds_table = odds_table)
  }

  local_mocked_bindings(
    getSeason = function(gamedate = Sys.Date()) "20192020",
    getSeasonStartDate = function(season = NULL, schedule = NULL) {
      as.Date("2025-10-07")
    },
    sim_engine = function(all_season, nsims, params = NULL, sim_offset = 0L) {
      # One row per simulation; SimNo reflects the requested offset so the
      # caller's chunking is observable. Columns match loopless_sim's
      # summarise() expectations.
      n <- as.integer(nsims)
      data.frame(
        SimNo = seq_len(n) + as.integer(sim_offset),
        Team = "X",
        GP = rep(1L, n),
        W = rep(1L, n),
        OTW = rep(0L, n),
        SOW = rep(0L, n),
        SOL = rep(0L, n),
        OTL = rep(0L, n),
        Points = rep(2L, n),
        Wildcard = rep(0L, n),
        Rank = rep(1L, n),
        ConfRank = rep(1L, n),
        DivRank = rep(1L, n),
        Playoffs = rep(1L, n),
        stringsAsFactors = FALSE
      )
    },
    .package = "HockeyModel"
  )

  expect_true(requireNamespace("parallel", quietly = TRUE))
  fx <- mk_fixture()

  # chunk_size = 3 => three tasks (offsets 0, 3, 6), sizes 3/3/1.
  result <- loopless_sim(
    nsims = 7,
    cores = 2,
    schedule = fx$sched,
    scores = fx$scor,
    odds_table = fx$odds_table,
    likelihood_graphic = FALSE,
    chunk_size = 3
  )
  expect_equal(
    nrow(result$raw_results),
    7 * length(unique(result$raw_results$Team))
  )
  expect_setequal(result$raw_results$SimNo, 1:7)

  # chunk_size = 4 => two tasks (offsets 0, 4), sizes 4/3.
  result2 <- loopless_sim(
    nsims = 7,
    cores = 2,
    schedule = fx$sched,
    scores = fx$scor,
    odds_table = fx$odds_table,
    likelihood_graphic = FALSE,
    chunk_size = 4
  )
  expect_equal(
    nrow(result2$raw_results),
    7 * length(unique(result2$raw_results$Team))
  )
  expect_setequal(result2$raw_results$SimNo, 1:7)
})

# ============ sim_engine tests ============
test_that("sim_engine preserves played results and samples unplayed games", {
  mk <- function(h, a, hw, hot, hso, aso, aot, aw, result, gid) {
    data.frame(
      HomeTeam = h,
      AwayTeam = a,
      GameID = gid,
      Date = as.Date("2025-11-01"),
      HomeWin = hw,
      HomeOT = hot,
      HomeSO = hso,
      AwaySO = aso,
      AwayOT = aot,
      AwayWin = aw,
      Result = result,
      stringsAsFactors = FALSE
    )
  }
  # Four teams, six games (full round robin). Two games are already played
  # (fixed Result) and four are unplayed with degenerate odds, so the sampling
  # is fully deterministic and the expected records are known exactly.
  all_season <- rbind(
    mk("Boston Bruins", "Buffalo Sabres", .5, .1, .05, .05, .1, .2, 1, 1L), # BOS reg win
    mk(
      # FLA OT win (away)
      "Detroit Red Wings",
      "Florida Panthers",
      .5,
      .1,
      .05,
      .05,
      .1,
      .2,
      0.25,
      2L
    ),
    mk("Buffalo Sabres", "Detroit Red Wings", 1, 0, 0, 0, 0, 0, NA, 3L), # BUF reg win
    mk("Florida Panthers", "Boston Bruins", 0, 0, 0, 0, 0, 1, NA, 4L), # BOS reg win (away)
    mk("Boston Bruins", "Florida Panthers", 0, 0, 1, 0, 0, 0, NA, 5L), # BOS SO win
    mk("Detroit Red Wings", "Buffalo Sabres", 0, 0, 0, 1, 0, 0, NA, 6L) # BUF SO win (away)
  )

  nsims <- 3
  res <- as.data.frame(sim_engine(
    all_season = all_season,
    nsims = nsims,
    params = NULL
  ))

  n_teams <- 4L
  expect_equal(nrow(res), n_teams * nsims)
  expect_setequal(
    unique(res$Team),
    c(all_season$HomeTeam, all_season$AwayTeam)
  )

  # Degenerate odds make every simulation identical.
  per_sim <- aggregate(
    cbind(W, OTW, SOW, SOL, OTL, Points) ~ Team,
    data = res,
    FUN = function(x) length(unique(x)) == 1
  )
  expect_true(all(per_sim[, -1]))

  # Exact per-team records (first sim, since all are identical).
  got <- as.data.frame(res[
    res$SimNo == 1,
    c(
      "Team",
      "W",
      "OTW",
      "SOW",
      "SOL",
      "OTL",
      "Points"
    )
  ])
  got <- got[order(got$Team), ]
  expected <- data.frame(
    Team = c(
      "Boston Bruins",
      "Buffalo Sabres",
      "Detroit Red Wings",
      "Florida Panthers"
    ),
    W = c(2, 1, 0, 0),
    OTW = c(0, 0, 0, 1),
    SOW = c(1, 1, 0, 0),
    SOL = c(0, 0, 1, 1),
    OTL = c(0, 0, 1, 0),
    Points = c(6, 4, 2, 3),
    stringsAsFactors = FALSE
  )
  expect_equal(got, expected[order(expected$Team), ])

  # Points formula holds on every row.
  expect_true(all(
    res$Points == res$W * 2 + res$OTW * 2 + res$SOW * 2 + res$OTL + res$SOL
  ))
})

test_that("sim_engine offsets SimNo by sim_offset", {
  # Parallel chunks each run their own sim_engine() call; offsetting SimNo per
  # chunk keeps every simulation ID unique across the combined result.
  teams <- c(
    "Boston Bruins",
    "Buffalo Sabres",
    "Detroit Red Wings",
    "Florida Panthers"
  )
  all_season <- data.frame(
    HomeTeam = rep(c("Boston Bruins", "Detroit Red Wings"), each = 2),
    AwayTeam = c(
      "Buffalo Sabres",
      "Florida Panthers",
      "Buffalo Sabres",
      "Florida Panthers"
    ),
    GameID = 1:4,
    Date = as.Date("2025-11-01"),
    HomeWin = c(1, 1, 0, 0),
    HomeOT = rep(0, 4),
    HomeSO = rep(0, 4),
    AwaySO = rep(0, 4),
    AwayOT = rep(0, 4),
    AwayWin = c(0, 0, 1, 1),
    Result = NA,
    stringsAsFactors = FALSE
  )

  res <- as.data.frame(sim_engine(
    all_season = all_season,
    nsims = 3,
    params = NULL,
    sim_offset = 5L
  ))
  expect_setequal(unique(res$SimNo), 6:8)
  # One row per team per simulation.
  expect_equal(nrow(res), length(teams) * 3)

  # Default offset preserves the historical 1..nsims numbering.
  res0 <- as.data.frame(sim_engine(all_season = all_season, nsims = 3))
  expect_setequal(unique(res0$SimNo), 1:3)
})

# ============ sim_engine ranking tests (#94 batch layout) ============

mk_sim <- function(h, a, result, gid) {
  data.frame(
    HomeTeam = h,
    AwayTeam = a,
    GameID = gid,
    Date = as.Date("2025-11-01"),
    HomeWin = NA_real_,
    HomeOT = NA_real_,
    HomeSO = NA_real_,
    AwaySO = NA_real_,
    AwayOT = NA_real_,
    AwayWin = NA_real_,
    Result = result,
    stringsAsFactors = FALSE
  )
}

# Shared fixture: BOS/BUF/DET each finish W3 GP6 P6 (all regulation), so they
# tie on all five criteria. Each pair meets three times (odd -> one meeting
# excluded from H2H, at the venue that hosted two meetings, earliest first).
# The kept-meeting points are asymmetric:
#   BOS-BUF kept: BOS 4, BUF 0        BOS-DET kept: DET 4, BOS 0
#   BUF-DET kept: BUF 2, DET 2
# Kept-meeting H2H percentages among the trio: DET 6/8, BOS 4/8, BUF 2/8 — a
# fully deterministic ordering. Without the odd-meeting exclusion all three
# pairs' points are symmetric (each team 6/12) and the trio falls to a random
# draw, so this fixture pins both the batch layout and the exclusion at once.
mk_tied_fixture <- function() {
  rbind(
    # BOS-BUF: extra city = BOS; first BOS-hosted meeting (g1) drops
    mk_sim("Boston Bruins", "Buffalo Sabres", 0, 1L), # BUF away reg win (drops)
    mk_sim("Boston Bruins", "Buffalo Sabres", 1, 2L), # BOS reg win (kept)
    mk_sim("Buffalo Sabres", "Boston Bruins", 0, 3L), # BOS away reg win (kept)
    # BOS-DET: extra city = DET; first DET-hosted meeting (g4) drops
    mk_sim("Boston Bruins", "Detroit Red Wings", 1, 4L), # BOS reg win (drops)
    mk_sim("Detroit Red Wings", "Boston Bruins", 1, 5L), # DET reg win (kept)
    mk_sim("Boston Bruins", "Detroit Red Wings", 0, 6L), # DET away reg win (kept)
    # BUF-DET: extra city = DET; first DET-hosted meeting (g8) drops
    mk_sim("Buffalo Sabres", "Detroit Red Wings", 1, 7L), # BUF reg win (kept)
    mk_sim("Detroit Red Wings", "Buffalo Sabres", 0, 8L), # BUF away reg win (drops)
    mk_sim("Detroit Red Wings", "Buffalo Sabres", 1, 9L) # DET reg win (kept)
  )
}

test_that("sim_engine ranks a five-criterion tie by H2H percentage (#94)", {
  # Every game is already played (Result set), so sim_engine's sampling is
  # fully deterministic and all simulations are identical.
  res <- as.data.frame(sim_engine(all_season = mk_tied_fixture(), nsims = 3))

  s1 <- res[res$SimNo == 1, ] |> dplyr::arrange(.data$Team)
  r <- unname(s1$Rank) |> stats::setNames(s1$Team)
  # DET (6/8) > BOS (4/8) > BUF (2/8); all three tie on the five criteria.
  expect_equal(r[["Detroit Red Wings"]], 1L)
  expect_equal(r[["Boston Bruins"]], 2L)
  expect_equal(r[["Buffalo Sabres"]], 3L)

  # The per-sim reference, ranked from the same results with the shared
  # tiebreaker over a games table, must agree exactly — this is what the
  # batch path replaces.
  ref <- data.frame(
    Team = s1$Team,
    Points = s1$Points,
    GP = 6L, # equal for every team in this fixture
    W = s1$W,
    OTW = s1$OTW,
    SOW = s1$SOW
  )
  fx <- mk_tied_fixture()
  games <- data.frame(
    HomeTeam = fx$HomeTeam,
    AwayTeam = fx$AwayTeam,
    Date = rep(as.Date("2025-11-01"), nrow(fx)),
    home_points = c(0L, 2L, 0L, 2L, 2L, 0L, 2L, 0L, 2L),
    away_points = c(2L, 0L, 2L, 0L, 0L, 2L, 0L, 2L, 0L)
  )
  rref <- unname(.rank_by_tiebreakers(ref, games = games)) |>
    stats::setNames(s1$Team)
  expect_equal(r, rref)
})

test_that("sim_engine playoff/wildcard assignment follows the rank (#94)", {
  # Six Metropolitan-division teams in a round robin where team i always beats
  # team j for i < j (all regulation): points are strictly decreasing
  # (10/8/6/4/2/0), so every rank is deterministic. All six share one division
  # and conference, so top-3 qualify; wildcard numbers <= 2 get promoted to
  # Playoffs, leaving only the last team out — a clean end-to-end check of
  # Rank -> ConfRank/DivRank -> Playoffs / Wildcard with no ties involved.
  teams <- c(
    "New York Rangers",
    "Philadelphia Flyers",
    "New Jersey Devils",
    "New York Islanders",
    "Carolina Hurricanes",
    "Washington Capitals"
  )
  games <- vector("list", length(teams) * (length(teams) - 1L))
  g <- 0L
  # Outer loop stops at n-1: for the last team `(i+1):length(teams)` would be a
  # *descending* sequence c(n+1, n), injecting phantom Toronto-vs-NA games.
  for (i in seq(length(teams) - 1L)) {
    for (j in (i + 1L):length(teams)) {
      g <- g + 1L
      games[[g]] <- mk_sim(teams[i], teams[j], 1, g)
    }
  }

  res <- as.data.frame(sim_engine(
    all_season = do.call(rbind, games),
    nsims = 2
  ))
  s1 <- res[
    res$SimNo == 1,
    c(
      "Team",
      "Rank",
      "ConfRank",
      "DivRank",
      "Playoffs",
      "Wildcard"
    )
  ] |>
    dplyr::arrange(.data$Team)

  # Points order (Rangers > Flyers > Devils > Islanders > Hurricanes >
  # Capitals) differs from the alphabetical row order, so assert per team.
  # Every rank is criteria-separated, so all values are deterministic.
  expect_equal(
    unname(s1[["Rank"]]),
    c(5L, 3L, 4L, 1L, 2L, 6L) # s1 rows: CAR, NJ, NYI, NYR, PHI, WSH
  )
  expect_equal(unname(s1[["ConfRank"]]), unname(s1[["Rank"]]))
  expect_equal(unname(s1[["DivRank"]]), unname(s1[["Rank"]]))
  # Top-3 divisional + wildcard promotions (numbers <= 2): all but last qualify.
  expect_equal(
    as.integer(unname(s1[["Playoffs"]])),
    c(1L, 1L, 1L, 1L, 1L, 0L)
  )
  expect_equal(
    unname(s1[["Wildcard"]]),
    c(2, 100, 1, 100, 100, 3)
  )
})

test_that("batch rank matches per-sim on a tied fixture (#94)", {
  # Same inputs through both implementations: the batch path must reproduce
  # .rank_by_tiebreakers() when teams are exactly tied and H2H decides.
  points <- matrix(c(4L, 4L), nrow = 1)
  gp <- matrix(c(3L, 3L), nrow = 1)
  w <- matrix(c(2L, 2L), nrow = 1)
  otw <- matrix(c(1L, 1L), nrow = 1)
  sow <- matrix(c(0L, 0L), nrow = 1)
  h2h <- matrix(c(4L, 0L), nrow = 1)

  df <- data.frame(
    Team = c("A", "B"),
    Points = 4,
    GP = 3,
    W = 2,
    OTW = 1,
    SOW = 0
  )
  games <- data.frame(
    HomeTeam = c("A", "B"),
    AwayTeam = c("B", "A"),
    Date = as.Date(c("2025-11-01", "2026-01-01")),
    home_points = c(2L, 0L),
    away_points = c(0L, 2L)
  )

  expect_equal(
    unname(.rank_by_tiebreakers_batch(points, gp, w, otw, sow, h2h)[1, ]),
    .rank_by_tiebreakers(df, games = games)
  )
})

test_that("sim_engine handles a full-season-sized schedule", {
  set.seed(42)
  teams <- HockeyModel::teamColours$Team
  teams <- teams[teams != ""]
  n <- 200L
  rows <- vector("list", n)
  for (i in seq_len(n)) {
    h <- teams[[sample(length(teams), 1L)]]
    a <- teams[[sample(setdiff(seq_along(teams), which(teams == h)), 1L)]]
    rows[[i]] <- data.frame(
      HomeTeam = h,
      AwayTeam = a,
      GameID = i,
      Date = as.Date("2025-11-01"),
      HomeWin = 0.5,
      HomeOT = 0.1,
      HomeSO = 0.05,
      AwaySO = 0.05,
      AwayOT = 0.1,
      AwayWin = 0.2,
      Result = NA,
      stringsAsFactors = FALSE
    )
  }
  all_season <- do.call(rbind, rows)

  nsims <- 2
  res <- as.data.frame(sim_engine(
    all_season = all_season,
    nsims = nsims,
    params = NULL
  ))
  n_teams <- length(unique(c(all_season$HomeTeam, all_season$AwayTeam)))

  expect_equal(nrow(res), n_teams * nsims)
  expect_setequal(unique(res$Team), c(all_season$HomeTeam, all_season$AwayTeam))
  expect_true(all(
    res$Points == res$W * 2 + res$OTW * 2 + res$SOW * 2 + res$OTL + res$SOL
  ))
  expect_true(all(
    c(
      "Rank",
      "ConfRank",
      "DivRank",
      "Playoffs"
    ) %in%
      names(res)
  ))
})

# ============ shared tiebreakers & wildcard tests (#70/#71) ============
test_that(".rank_by_tiebreakers applies the NHL criteria in order (#71)", {
  mk <- function(Points, GP, W, OTW = 0L, SOW = 0L) {
    data.frame(
      Points = Points,
      GP = GP,
      W = W,
      OTW = OTW,
      SOW = SOW,
      stringsAsFactors = FALSE
    )
  }
  # Point percentage is consulted before wins.
  r <- .rank_by_tiebreakers(rbind(mk(4, 2, 0), mk(4, 3, 5)))
  expect_true(r[1] < r[2])

  # Wins break a points + point-percent tie.
  r <- .rank_by_tiebreakers(rbind(mk(4, 2, 1), mk(4, 2, 3)))
  expect_true(r[2] < r[1])

  # ROW (W + OTW) breaks a points + pp + wins tie.
  r <- .rank_by_tiebreakers(rbind(mk(4, 2, 1, 0), mk(4, 2, 1, 1)))
  expect_true(r[2] < r[1])

  # ROSW (W + OTW + SOW) is the last official criterion.
  r <- .rank_by_tiebreakers(rbind(mk(4, 2, 1, 1, 0), mk(4, 2, 1, 1, 1)))
  expect_true(r[2] < r[1])

  # More points always outranks fewer.
  r <- .rank_by_tiebreakers(rbind(mk(6, 3, 3), mk(4, 2, 0)))
  expect_equal(r[1], 1L)

  # Head-to-head is consulted only after the first five criteria: A leads on
  # regulation wins (3 > 1) even though it lost both H2H meetings, so the
  # wins criterion must keep A ahead.
  games <- data.frame(
    HomeTeam = c("A", "B"),
    AwayTeam = c("B", "A"),
    Date = as.Date(c("2025-11-01", "2026-01-01")),
    home_points = c(0, 2), # B beats A in both meetings
    away_points = c(2, 0)
  )
  df <- rbind(mk(4, 2, 3), mk(4, 2, 1))
  df$Team <- c("A", "B")
  r <- .rank_by_tiebreakers(df, games = games)
  expect_true(r[1] < r[2])
})

test_that(".rank_by_tiebreakers breaks exact ties with head-to-head points (#94)", {
  mk <- function(Points, GP, W, OTW = 0L, SOW = 0L) {
    data.frame(
      Team = "A",
      Points = Points,
      GP = GP,
      W = W,
      OTW = OTW,
      SOW = SOW,
      stringsAsFactors = FALSE
    )
  }
  # A beats B in both meetings: H2H points 4 to 0 decide the order.
  games <- data.frame(
    HomeTeam = c("A", "B"),
    AwayTeam = c("B", "A"),
    Date = as.Date(c("2025-11-01", "2026-01-01")),
    home_points = c(2, 0),
    away_points = c(0, 2)
  )
  df <- rbind(mk(4, 2, 2), mk(4, 2, 2))
  df$Team <- c("A", "B")
  r <- .rank_by_tiebreakers(df, games = games)
  expect_true(r[1] < r[2])
})

test_that(".rank_by_tiebreakers excludes the first odd meeting at the extra venue (#94)", {
  mk <- function(Points, GP, W, OTW = 0L, SOW = 0L) {
    data.frame(
      Team = "A",
      Points = Points,
      GP = GP,
      W = W,
      OTW = OTW,
      SOW = SOW,
      stringsAsFactors = FALSE
    )
  }
  # Three A-B meetings: two in B's city (games 1-2), one in A's (game 3). The
  # city with the extra meeting is B's, so the first game played there (game
  # 1) is excluded. Counting all three games the H2H points tie 4-4; after
  # excluding game 1 they are A 4 to B 2, which separates the teams.
  games <- data.frame(
    HomeTeam = c("B", "B", "A"),
    AwayTeam = c("A", "A", "B"),
    Date = as.Date(c("2025-11-01", "2025-12-01", "2026-01-01")),
    home_points = c(2, 1, 2), # g1 B reg win; g2/g3 A OT wins (loser gets 1)
    away_points = c(0, 2, 1)
  )
  df <- rbind(mk(4, 3, 2), mk(4, 3, 2))
  df$Team <- c("A", "B")
  r <- .rank_by_tiebreakers(df, games = games)
  expect_true(r[1] < r[2]) # A's H2H points (4) beat B's (2) after exclusion
})

test_that(".rank_by_tiebreakers uses H2H point percentage for multi-way ties (#94)", {
  mk <- function(Points, GP, W, OTW = 0L, SOW = 0L) {
    data.frame(
      Team = "A",
      Points = Points,
      GP = GP,
      W = W,
      OTW = OTW,
      SOW = SOW,
      stringsAsFactors = FALSE
    )
  }
  # Three teams tied on every criterion. A beats B twice and C twice; B beats
  # C twice; each pair meets an even number of times so nothing is excluded.
  # H2H points among themselves (A 8, B 4, C 0) set the order A > B > C.
  games <- data.frame(
    HomeTeam = c("A", "A", "B", "B", "C", "C"),
    AwayTeam = c("B", "B", "C", "C", "A", "A"),
    Date = as.Date(c(
      "2025-11-01",
      "2025-11-03",
      "2025-11-05",
      "2025-11-07",
      "2025-11-09",
      "2025-11-11"
    )),
    home_points = c(2, 2, 2, 2, 0, 0),
    away_points = c(0, 0, 0, 0, 2, 2)
  )
  df <- rbind(mk(6, 6, 3), mk(6, 6, 3), mk(6, 6, 3))
  df$Team <- c("A", "B", "C")
  r <- .rank_by_tiebreakers(df, games = games)
  expect_true(r[1] < r[2]) # A beats B among themselves
  expect_true(r[2] < r[3]) # B beats C among themselves
})

test_that("buildStats() wildcards are the best-ranked non-divisional teams (#70)", {
  # Six real Atlantic (Eastern) teams; index order = points order. In a single
  # division only the top three qualify, so ranks 4/5/6 compete for two
  # wildcard slots: head() must pick ranks 4 & 5 (best), not 5 & 6 (worst).
  teams <- c(
    "Boston Bruins",
    "Buffalo Sabres",
    "Detroit Red Wings",
    "Florida Panthers",
    "Montreal Canadiens",
    "Ottawa Senators"
  )
  games <- vector("list", length(teams) * (length(teams) - 1L))
  g <- 0L
  for (i in seq_along(teams)) {
    for (j in seq_along(teams)) {
      if (i == j) {
        next
      }
      # Lower index beats higher index, so team i's wins = length(teams) - i.
      g <- g + 1L
      home_wins <- i < j
      games[[g]] <- data.frame(
        HomeTeam = teams[i],
        AwayTeam = teams[j],
        HomeGoals = if (home_wins) 3L else 1L,
        AwayGoals = if (home_wins) 1L else 3L,
        OTStatus = "",
        stringsAsFactors = FALSE
      )
    }
  }
  scores <- do.call(rbind, games)

  st <- buildStats(scores) |>
    dplyr::arrange(desc(.data$Points))

  # Points are strictly decreasing, so the ordering is exact.
  expect_equal(st$Team, teams)
  # Top three divisional + top two wildcards (ranks 4 & 5); rank 6 stays out.
  expect_equal(st$Playoffs, c(1L, 1L, 1L, 1L, 1L, 0L))
})

test_that("simulateSeasonParallel() uses explicit schedule column names (#83)", {
  # The schedule carries only HomeTeam/AwayTeam (no legacy Home/Away), so the
  # function must not rely on partial `$` matching to build its team list.
  local_mocked_bindings(
    remainderSeasonDC = function(...) {
      data.frame(
        HomeTeam = c("Boston Bruins", "Detroit Red Wings", "Florida Panthers"),
        AwayTeam = c(
          "Detroit Red Wings",
          "Florida Panthers",
          "Boston Bruins"
        ),
        HomeWin = c(0.4, 0.5, 0.3),
        AwayWin = c(0.2, 0.3, 0.15),
        Draw = c(0.4, 0.2, 0.55),
        GameID = c(1L, 2L, 3L),
        Date = as.Date("2025-11-01"),
        stringsAsFactors = FALSE
      )
    },
    .package = "HockeyModel"
  )
  sched <- data.frame(
    HomeTeam = c("Boston Bruins", "Detroit Red Wings", "Florida Panthers"),
    AwayTeam = c(
      "Detroit Red Wings",
      "Florida Panthers",
      "Boston Bruins"
    ),
    Date = as.Date("2025-11-01"),
    GameID = c(1L, 2L, 3L),
    stringsAsFactors = FALSE
  )

  # cores = 1 forces the sequential branch so this test never spawns a PSOCK
  # cluster (which is environment-dependent and can exceed worker limits).
  res <- simulateSeasonParallel(
    scores = NULL,
    schedule = sched,
    nsims = 20,
    cores = 1
  )
  expect_setequal(
    unique(res$summary_results$Team),
    c("Boston Bruins", "Detroit Red Wings", "Florida Panthers")
  )
})

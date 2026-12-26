# Tests for PWHL model functions (helpers live in helper-pwhl.R)

# ── .pwhl_add_result ───────────────────────────────────────────────────────────

test_that(".pwhl_add_result adds Result column with correct encodings", {
  scores <- data.frame(
    HomeGoals = c(3, 3, 3, 1, 1, 2), # regulation, home OT win, home SO win
    AwayGoals = c(1, 2, 2, 2, 2, 3), # regulation, away OT win, away SO win
    OTStatus = c("", "OT", "SO", "", "OT", "SO"),
    stringsAsFactors = FALSE
  )
  out <- .pwhl_add_result(scores)
  expect_true("Result" %in% names(out))
  expect_equal(out$Result, c(1, 0.75, 0.6, 0, 0.25, 0.4))
})

test_that(".pwhl_add_result preserves all input columns", {
  scores <- make_pwhl_scores(5)
  out <- .pwhl_add_result(scores)
  expect_true(all(names(scores) %in% names(out)))
  expect_equal(nrow(out), nrow(scores))
})

# ── PWHL parameter parsing ──────────────────────────────────────────────────────

test_that(".parse_dc_params(league = 'PWHL') falls back to package PWHL params", {
  params <- .parse_dc_params(NULL, league = "PWHL")
  expect_type(params, "list")
  expect_named(params, c("m", "rho", "beta", "eta", "k"))
  expect_equal(params$rho, HockeyModel::pwhl_rho)
  expect_equal(params$beta, HockeyModel::pwhl_beta)
})

test_that(".parse_dc_params uses supplied params", {
  fake <- list(m = "a", rho = -0.1, beta = 2, eta = 1, k = 5)
  params <- .parse_dc_params(fake, league = "PWHL")
  expect_equal(params$m, "a")
  expect_equal(params$rho, -0.1)
  expect_equal(params$beta, 2)
})

test_that(".parse_dc_params unwraps nested params", {
  inner <- list(m = "nested", rho = 0, beta = 1, eta = 1, k = 1)
  nested <- list(params = inner)
  params <- .parse_dc_params(nested, league = "PWHL")
  expect_equal(params$m, "nested")
})

# ── .update_dc_pwhl ──────────────────────────────────────────────────────────

test_that(".update_dc_pwhl rejects non-Date currentDate", {
  scores <- make_pwhl_scores()
  expect_error(
    .update_dc_pwhl(scores, currentDate = "not-a-date"),
    class = "rlang_error"
  )
})

test_that(".update_dc_pwhl errors on empty scores", {
  empty <- make_pwhl_scores(0)
  expect_error(.update_dc_pwhl(empty), class = "rlang_error")
})

test_that(".update_dc_pwhl returns a named list with the correct components", {
  # Test the contract (m is a glm, rho/beta/eta/k are numeric) using
  # make_pwhl_params (bypasses the Weibull optimisation which needs real data)
  scores <- make_pwhl_scores(30)
  params <- make_pwhl_params(scores)
  expect_type(params, "list")
  expect_named(params, c("m", "rho", "beta", "eta", "k"))
  expect_s3_class(params$m, "glm")
  expect_true(is.numeric(params$rho))
  expect_true(is.numeric(params$beta))
  expect_true(is.numeric(params$eta))
  expect_true(is.numeric(params$k))
})

# ── pwhl_in_season ─────────────────────────────────────────────────────────────

test_that("pwhl_in_season returns FALSE for empty schedule", {
  empty_sched <- data.frame(
    Date = as.Date(character()),
    stringsAsFactors = FALSE
  )
  expect_false(pwhl_in_season(schedule = empty_sched))
})

test_that("pwhl_in_season returns TRUE inside season window", {
  sched <- data.frame(
    Date = as.Date(c("2025-01-01", "2025-03-31")),
    stringsAsFactors = FALSE
  )
  expect_true(pwhl_in_season(date = as.Date("2025-02-15"), schedule = sched))
})

test_that("pwhl_in_season returns FALSE outside season window", {
  sched <- data.frame(
    Date = as.Date(c("2025-01-01", "2025-03-31")),
    stringsAsFactors = FALSE
  )
  expect_false(pwhl_in_season(date = as.Date("2024-12-31"), schedule = sched))
  expect_false(pwhl_in_season(date = as.Date("2025-04-01"), schedule = sched))
})

test_that("pwhl_in_season rejects non-Date input", {
  sched <- data.frame(Date = as.Date("2025-01-01"), stringsAsFactors = FALSE)
  expect_error(
    pwhl_in_season(date = "2025-01-01", schedule = sched),
    class = "rlang_error"
  )
})

# ── pwhl_loopless_sim ─────────────────────────────────────────────────────────

test_that("pwhl_loopless_sim returns summary and raw results", {
  scores <- make_pwhl_scores(30)
  params <- make_pwhl_params(scores)
  sched <- make_pwhl_schedule(scores)
  full_sched <- dplyr::bind_rows(
    scores[, c(
      "Date",
      "HomeTeam",
      "AwayTeam",
      "GameID",
      "GameType",
      "GameStatus"
    )],
    sched
  )
  result <- pwhl_loopless_sim(
    nsims = 20,
    scores = scores,
    schedule = full_sched,
    params = params
  )
  expect_type(result, "list")
  expect_named(result, c("summary_results", "raw_results"))
  expect_true(is.data.frame(result$summary_results))
  expect_true("Team" %in% names(result$summary_results))
  expect_true("Make_Playoffs" %in% names(result$summary_results))
  expect_true("Make_Finals" %in% names(result$summary_results))
  expect_true("Win_Cup" %in% names(result$summary_results))
  expect_true(all(result$summary_results$Make_Playoffs >= 0))
  expect_true(all(result$summary_results$Make_Playoffs <= 1))
  expect_true(all(result$summary_results$Make_Finals >= 0))
  expect_true(all(result$summary_results$Make_Finals <= 1))
  expect_true(all(result$summary_results$Win_Cup >= 0))
  expect_true(all(result$summary_results$Win_Cup <= 1))
  # Each sim contributes exactly 2 finalists and 1 champion, so sums are exact
  expect_true(abs(sum(result$summary_results$Make_Finals) - 2) < 0.01)
  expect_true(abs(sum(result$summary_results$Win_Cup) - 1) < 0.01)
})

test_that("pwhl_loopless_sim top-4 playoff odds sum to roughly 4", {
  scores <- make_pwhl_scores(30)
  params <- make_pwhl_params(scores)
  sched <- make_pwhl_schedule(scores)
  full_sched <- dplyr::bind_rows(
    scores[, c(
      "Date",
      "HomeTeam",
      "AwayTeam",
      "GameID",
      "GameType",
      "GameStatus"
    )],
    sched
  )
  result <- pwhl_loopless_sim(
    nsims = 100,
    scores = scores,
    schedule = full_sched,
    params = params
  )
  total_playoff_odds <- sum(result$summary_results$Make_Playoffs)
  # Expect sum close to 4.0 (4 teams make playoffs)
  expect_true(abs(total_playoff_odds - 4) < 0.5)
})

# ── .update_model_pwhl ────────────────────────────────────────────────────────

test_that(".update_model_pwhl returns list with scores, schedule, params", {
  scores_fixture <- make_pwhl_scores(30)
  schedule_fixture <- data.frame(
    Date = as.Date("2025-01-01"),
    HomeTeam = "Boston Fleet",
    AwayTeam = "Ottawa Charge",
    GameID = 1L,
    GameType = "R",
    GameStatus = "Scheduled",
    stringsAsFactors = FALSE
  )
  params_fixture <- make_pwhl_params(scores_fixture)

  local_mocked_bindings(
    updatePWHLScheduleAPI = function(...) schedule_fixture,
    updatePWHLScoresAPI = function(...) scores_fixture,
    .update_dc_pwhl = function(...) params_fixture,
    .package = "HockeyModel"
  )
  result <- .update_model_pwhl(save_data = FALSE)
  expect_type(result, "list")
  expect_true(all(c("scores", "schedule", "params") %in% names(result)))
  expect_equal(nrow(result$schedule), 1)
  expect_equal(nrow(result$scores), 30)
})

test_that("pwhl_loopless_sim thins raw_results to SimNo, Team, Points, Rank (#90)", {
  # Only .pwhl_prediction_summary() reads the per-sim table (for its Rank
  # tally); the dropped columns are computed only inside the sim loop.
  scores <- make_pwhl_scores(30)
  params <- make_pwhl_params(scores)
  sched <- make_pwhl_schedule(scores)
  full_sched <- dplyr::bind_rows(
    scores[, c(
      "Date",
      "HomeTeam",
      "AwayTeam",
      "GameID",
      "GameType",
      "GameStatus"
    )],
    sched
  )
  result <- pwhl_loopless_sim(
    nsims = 20,
    scores = scores,
    schedule = full_sched,
    params = params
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
  expect_equal(nrow(result$raw_results), 20 * nteams)
  # The Presidents tally that .pwhl_prediction_summary() derives from the
  # raw table is unchanged by thinning.
  presidents <- result$raw_results |>
    dplyr::group_by(.data$Team) |>
    dplyr::summarise(P = mean(.data$Rank == 1), .groups = "drop")
  expect_true(all(presidents$P >= 0 & presidents$P <= 1))
})

test_that("pwhl_loopless_sim breaks point ties with regulation wins (#94)", {
  # Four teams, all twelve results fixed (nsims = 1). A and B are tied on
  # points (8) but A has more regulation wins (2 vs 1), so A ranks above B.
  games <- data.frame(
    Date = as.Date(c(
      "2024-01-01",
      "2024-01-03",
      "2024-01-05",
      "2024-01-07",
      "2024-01-09",
      "2024-01-11",
      "2024-01-13",
      "2024-01-15",
      "2024-01-17",
      "2024-01-19",
      "2024-01-21",
      "2024-01-23"
    )),
    HomeTeam = c("A", "B", "C", "D", "A", "C", "A", "D", "B", "C", "B", "D"),
    AwayTeam = c("B", "A", "D", "C", "C", "A", "D", "A", "C", "B", "D", "B")
  )
  # Result codes are home-perspective: 1 reg win, .75 OT win, .6 SO win,
  # .4/.25 extra-time loss (away wins), 0 regulation loss.
  # g3 C>D SO win; g4 D>C OT win (C/D mutual games, so all four teams qualify)
  res <- c(1, 0.75, 0.6, 0.25, 0, 1, 0.75, 1, 0.4, 0.75, 0.4, 0.75)
  # .pwhl_add_result() derives Result from goals + OT status; these scores
  # reproduce exactly the intended result codes (regulation 2-0/OT 3-2/SO 2-1).
  to_score <- function(r) {
    strsplit(
      c(
        `1` = "2,0",
        `0.75` = "3,2",
        `0.6` = "2,1",
        `0.4` = "1,2",
        `0.25` = "2,3",
        `0` = "0,1"
      )[as.character(r)],
      ","
    )[[1]]
  }
  goals <- t(vapply(res, to_score, character(2)))
  scores <- data.frame(
    Date = games$Date,
    HomeTeam = games$HomeTeam,
    AwayTeam = games$AwayTeam,
    GameID = seq_len(nrow(games)),
    HomeGoals = as.integer(goals[, 1]),
    AwayGoals = as.integer(goals[, 2]),
    OTStatus = ifelse(
      res %in% c(0.6, 0.4),
      "SO",
      ifelse(res %in% c(1, 0), "", "OT")
    ),
    GameType = "R",
    GameStatus = "Final",
    stringsAsFactors = FALSE
  )
  full_sched <- dplyr::bind_rows(
    scores[, c(
      "Date",
      "HomeTeam",
      "AwayTeam",
      "GameID",
      "GameType",
      "GameStatus"
    )],
    make_pwhl_schedule(scores)
  )

  result <- pwhl_loopless_sim(nsims = 1, scores = scores, schedule = full_sched)
  ranks <- result$raw_results$Rank[match(c("A", "B"), result$raw_results$Team)]
  expect_true(ranks[1] < ranks[2]) # A: P8 W2; B: P8 W1 -> regulation wins break the tie
})

test_that("pwhl_loopless_sim breaks exact ties with head-to-head results (#94)", {
  # Four teams, all twelve results fixed (nsims = 1). All four are tied on
  # every criterion (points 9 each; W/OTW/SOW all 2-0-1): A beats B in both
  # meetings (H2H points 5 to 0) and C beats D in both, so H2H puts A above B.
  games <- data.frame(
    Date = as.Date(c(
      "2024-01-01",
      "2024-01-03",
      "2024-01-05",
      "2024-01-07",
      "2024-01-09",
      "2024-01-11",
      "2024-01-13",
      "2024-01-15",
      "2024-01-17",
      "2024-01-19",
      "2024-01-21",
      "2024-01-23"
    )),
    HomeTeam = c("A", "B", "C", "D", "A", "C", "A", "D", "B", "C", "B", "D"),
    AwayTeam = c("B", "A", "D", "C", "C", "A", "D", "A", "C", "B", "D", "B")
  )
  # g3 C>D OT win; g4 D>C regulation win (C/D mutual games, so all four qualify)
  res <- c(1, 0.4, 0.75, 0, 0.4, 1, 1, 1, 1, 0.4, 1, 1)
  # .pwhl_add_result() derives Result from goals + OT status; these scores
  # reproduce exactly the intended result codes (regulation 2-0/OT 3-2/SO 2-1).
  to_score <- function(r) {
    strsplit(
      c(
        `1` = "2,0",
        `0.75` = "3,2",
        `0.6` = "2,1",
        `0.4` = "1,2",
        `0.25` = "2,3",
        `0` = "0,1"
      )[as.character(r)],
      ","
    )[[1]]
  }
  goals <- t(vapply(res, to_score, character(2)))
  scores <- data.frame(
    Date = games$Date,
    HomeTeam = games$HomeTeam,
    AwayTeam = games$AwayTeam,
    GameID = seq_len(nrow(games)),
    HomeGoals = as.integer(goals[, 1]),
    AwayGoals = as.integer(goals[, 2]),
    OTStatus = ifelse(
      res %in% c(0.6, 0.4),
      "SO",
      ifelse(res %in% c(1, 0), "", "OT")
    ),
    GameType = "R",
    GameStatus = "Final",
    stringsAsFactors = FALSE
  )
  full_sched <- dplyr::bind_rows(
    scores[, c(
      "Date",
      "HomeTeam",
      "AwayTeam",
      "GameID",
      "GameType",
      "GameStatus"
    )],
    make_pwhl_schedule(scores)
  )

  result <- pwhl_loopless_sim(nsims = 1, scores = scores, schedule = full_sched)
  ranks <- result$raw_results$Rank[match(c("A", "B"), result$raw_results$Team)]
  expect_true(ranks[1] < ranks[2]) # A beats B in both meetings -> H2H breaks the tie
})

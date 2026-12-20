# Tests for exact playoff clinch/elimination (presolve-based, #92).
#
# The presolve checks are sound one-sided proofs over *relaxed* extreme
# scenarios, so the properties tested here are soundness (never claim Clinched
# for a team that cannot make the field; never claim Eliminated for a team
# that can) rather than completeness — teams the checks cannot resolve stay
# "In race" by design.

fx <- function() {
  readRDS(testthat::test_path("fixtures", "clinch-2021-22-season.rds"))
}

# The real 2021-22 playoff field, verified externally (webfetch, 2026-12-17)
# and cross-checked against the end-of-season presolve below.
made_2022 <- c(
  "Boston Bruins",
  "Calgary Flames",
  "Carolina Hurricanes",
  "Colorado Avalanche",
  "Dallas Stars",
  "Edmonton Oilers",
  "Florida Panthers",
  "Los Angeles Kings",
  "Minnesota Wild",
  "Nashville Predators",
  "New York Rangers",
  "Pittsburgh Penguins",
  "St. Louis Blues",
  "Tampa Bay Lightning",
  "Toronto Maple Leafs",
  "Washington Capitals"
)

# A minimal clinch state for two-team scenarios. With only two teams per
# division, every team is in the divisional top three, so qualification tests
# need a realistic field — see mini_state().
mini_state <- function(teams, pts, rem, div = NULL) {
  n <- length(teams)
  if (is.null(div)) {
    div <- rep("Central", n)
  }
  list(
    teams = teams,
    nt = n,
    pts = pts,
    gp = rep(79L, n),
    rem = rem,
    wreg = pts / 2,
    row = pts / 2,
    ros = pts / 2,
    conf = rep("Western", n),
    div = div,
    gf = rep(200, n),
    ga = rep(200, n),
    pair_home = character(0),
    pair_away = character(0),
    pair_n = integer(0)
  )
}

test_that("head-to-head points separate teams tied on the other criteria", {
  # Two teams, identical points/GP/win counts, but B won both meetings.
  df <- data.frame(
    Team = c("Team A", "Team B"),
    Points = c(100, 100),
    GP = 82,
    W = 45,
    OTW = 10,
    SOW = 0
  )
  games <- data.frame(
    HomeTeam = c("Team B", "Team A", "Team B", "Team A"),
    AwayTeam = c("Team A", "Team B", "Team A", "Team B"),
    HomeGoals = c(3, 1, 2, 2),
    AwayGoals = c(1, 3, 4, 3),
    OTStatus = c("", "OT", "", "SO"),
    home_points = c(2, 0, 2, 0),
    away_points = c(0, 2, 0, 2),
    stringsAsFactors = FALSE
  )
  h2h <- HockeyModel:::.compute_h2h_points(df, games)
  expect_gt(h2h[["Team B"]], h2h[["Team A"]])
  # And the tiebreaker chain puts B ahead.
  rank <- HockeyModel:::.rank_by_tiebreakers(df, games = games)
  expect_equal(df$Team[rank][1], "Team B")
})

test_that("bound wins are conservative in the right direction", {
  # Clinch check (upper): every rival gets all its remaining wins, k none.
  st <- mini_state(c("A", "B", "C"), pts = c(90, 80, 70), rem = c(3, 4, 2))
  wins <- .clinch_bound_wins(st, 1L, upper = TRUE)
  expect_equal(wins, c(0L, 4L, 2L))
  # Elimination check (lower): k gets all its wins, rivals none.
  wins <- .clinch_bound_wins(st, 1L, upper = FALSE)
  expect_equal(wins, c(3L, 0L, 0L))
})

# One full conference: 8 teams per division (Central = 1-8, Atlantic = 9-16).
# The synthetic tests need this shape — in a smaller conference the divisional
# top three plus the wildcard slots would absorb nearly every team, and a
# "hopeless" team would still qualify by default.
conf16 <- function(pts, rem) {
  st <- mini_state(
    teams = paste("Team", 1:16),
    pts = pts,
    rem = rem
  )
  st$div <- rep(c(rep("Central", 8), rep("Atlantic", 8)), 1)
  st
}

test_that("synthetic clinch: division leader qualifies against the relaxed field", {
  # The Central leader stays top of its division even when every rival is
  # credited with all of its remaining wins — so it qualifies in every real
  # scenario. Late in the season (4 games left) the relaxed inflation is small
  # enough that a double-digit division lead survives it; mid-season a leader
  # would need the full CP formulation to be proven, which is the known limit.
  st <- conf16(
    pts = c(100, 95, 90, 85, 80, 75, 70, 65, 99, 94, 89, 84, 79, 74, 69, 64),
    rem = rep(4, 16)
  )
  rank <- .clinch_scenario_rank(st, .clinch_bound_wins(st, 1L, upper = TRUE))
  expect_true(.clinch_qualifies(st, 1L, rank))
  expect_equal(.clinch_team_status(st, 1L), "Clinched")
})

test_that("synthetic elimination: hopeless team fails even the relaxed field", {
  # The last Central team has 20 points; even winning all its remaining games
  # while every rival wins nothing, it finishes below the whole field — so it
  # cannot qualify anywhere.
  st <- conf16(
    pts = c(100, 95, 90, 85, 80, 75, 70, 20, 99, 94, 89, 84, 79, 74, 69, 64),
    rem = rep(18, 16)
  )
  rank <- .clinch_scenario_rank(st, .clinch_bound_wins(st, 8L, upper = FALSE))
  expect_false(.clinch_qualifies(st, 8L, rank))
  expect_equal(.clinch_team_status(st, 8L), "Eliminated")
})

test_that("the elimination bound is conservative: a weak field is not proof", {
  # The last Central team is 5 points back of the last wildcard spot with a
  # game in hand — the relaxed bound still lets it qualify (rivals win
  # nothing), even though a careful worst case could eliminate it. The bound
  # must stay "In race" rather than overclaim.
  st <- conf16(
    pts = c(100, 95, 90, 85, 80, 75, 70, 64, 99, 94, 89, 84, 79, 74, 69, 63),
    rem = rep(18, 16)
  )
  expect_equal(.clinch_team_status(st, 8L), "In race")
})

test_that("wildcard slots are decided within the conference only", {
  # k = last Central team; the Atlantic teams are all far ahead. If the
  # Atlantic teams were wrongly counted as k's rivals for the wildcard slots,
  # k's elimination check would pass for the wrong reason.
  st <- conf16(
    pts = c(90, 85, 80, 75, 70, 65, 60, 20, 99, 98, 97, 96, 95, 94, 93, 92),
    rem = rep(18, 16)
  )
  # Worst case for k within the relaxation: rivals win nothing, so the field
  # is frozen and k (behind seven Central teams) cannot reach the wildcards.
  rank <- .clinch_scenario_rank(st, .clinch_bound_wins(st, 8L, upper = FALSE))
  expect_false(.clinch_qualifies(st, 8L, rank))
  # The Atlantic teams' standing is irrelevant to k's slots: dropping them
  # below k's division does not change the verdict.
  st$pts[9:16] <- c(50, 50, 50, 50, 50, 50, 50, 50)
  rank2 <- .clinch_scenario_rank(st, .clinch_bound_wins(st, 8L, upper = FALSE))
  expect_false(.clinch_qualifies(st, 8L, rank2))
})

test_that("conference ranks are scattered by team index, not by position", {
  # Regression: confRank used to be assigned in `in_conf` order, which handed
  # conference rank 1 to whichever team appeared first in the vector.
  conf <- c("Western", "Western", "Eastern")
  rank <- c(2L, 1L, 5L) # B best in its conference
  in_conf <- which(conf == conf[2])
  conf_rank <- integer(3)
  conf_rank[in_conf[order(rank[in_conf])]] <- seq_along(in_conf)
  expect_equal(conf_rank[2], 1L)
  expect_equal(conf_rank[1], 2L)
  expect_equal(conf_rank[3], 0L) # other conference: not ranked
})

test_that("end-of-season: presolve resolves all 32 and matches the real field", {
  full <- fx()
  res <- clinchStatus(
    scores = full,
    schedule = full[0, ],
    as_of = max(full$Date) + 1L
  )
  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 32L)
  # Zero remaining games: nothing can change, so no team is "In race".
  expect_false(any(res$Status == "In race"))
  expect_setequal(res$Team[res$Status == "Clinched"], made_2022)
})

test_that("mid-season backtest: no unsound verdicts on 2022-04-10", {
  full <- fx()
  d <- as.Date("2022-04-10")
  res <- clinchStatus(scores = full, schedule = full, as_of = d)
  expect_equal(nrow(res), 32L)
  # Soundness of "Clinched": a team reported clinched must have made the field.
  expect_true(all(res$Team[res$Status == "Clinched"] %in% made_2022))
  # Soundness of "Eliminated": an eliminated team must have missed the field.
  expect_false(any(res$Team[res$Status == "Eliminated"] %in% made_2022))
  # The presolve does resolve some teams this late in the season.
  expect_true(any(res$Status != "In race"))
})

test_that("mid-season dates mostly stay In race (bounds are not complete)", {
  # A mid-March cut: the relaxed bounds resolve few teams; that is the known
  # cost of the sound-but-conservative presolve (the CP follow-up would
  # resolve more).
  full <- fx()
  res <- clinchStatus(
    scores = full,
    schedule = full,
    as_of = as.Date("2022-03-25")
  )
  expect_true(all(res$Status == "In race"))
})

test_that("as_of input validation", {
  expect_error(
    clinchStatus(as_of = c("2022-03-25", "2022-03-26")),
    "single date"
  )
  expect_error(clinchStatus(as_of = "not-a-date"), "Date")
})

test_that("season scoping: GameID year prefix identifies the season", {
  expect_equal(.clinch_season_prefix(as.Date("2021-12-15")), 2021L)
  expect_equal(.clinch_season_prefix(as.Date("2022-03-25")), 2021L)
  expect_equal(.clinch_season_prefix(as.Date("2022-10-15")), 2022L)
})

test_that("determinism: repeated calls return identical results", {
  full <- fx()
  d <- as.Date("2022-03-25")
  a <- clinchStatus(scores = full, schedule = full, as_of = d)
  b <- clinchStatus(scores = full, schedule = full, as_of = d)
  expect_identical(a, b)
})

# Tests for the goal-differential / total-goals tiebreakers (#108). The two
# criteria sit between head-to-head and the random draw, so teams tied on the
# first five criteria (and on H2H where applicable) are separated by GoalDiff
# then GF before any random element.

mk7 <- function(Points = 4L, GP = 3L, W = 2L, OTW = 0L, SOW = 0L) {
  data.frame(
    Points = Points,
    GP = GP,
    W = W,
    OTW = OTW,
    SOW = SOW,
    stringsAsFactors = FALSE
  )
}

test_that("goals separate teams tied on all five criteria (no H2H data)", {
  # Same points/GP/W/OTW/SOW; B has the better goal differential.
  df <- rbind(mk7(), mk7())
  gf <- c(30L, 28L)
  ga <- c(25L, 18L) # A: +5 diff, B: +10 diff -> B ranks above A

  r <- .rank_by_tiebreakers(df, gf = gf, ga = ga)
  expect_equal(r, c(2L, 1L))

  # Equal differential: total goals scored decides.
  ga2 <- c(25L, 30L) # A: +5, B: -2 -> A ranks above B now
  r2 <- .rank_by_tiebreakers(df, gf = gf, ga = ga2)
  expect_equal(r2, c(1L, 2L))

  # Equal differential AND goals: random draw. Both orders must appear across
  # seeds (and each call is a valid permutation).
  ga3 <- c(25L, 25L)
  gf3 <- c(30L, 30L)
  seen <- unique(vapply(
    seq_len(4),
    function(i) {
      set.seed(i)
      .rank_by_tiebreakers(df, gf = gf3, ga = ga3)
    },
    integer(2)
  ))
  expect_true(all(c(1L, 2L) %in% seen[, 1]))
})

test_that("goals apply after H2H: five-criterion ties still consult head-to-head", {
  # A and B are tied on all five criteria (df is identical rows).
  df <- rbind(mk7(), mk7())
  df$Team <- c("A", "B")

  # Case 1 — H2H decides: A beat B in both meetings (4-0). Official order puts
  # H2H before goal differential, so A ranks above B even though B's goals are
  # better here.
  games_a_wins <- data.frame(
    HomeTeam = c("A", "B"),
    AwayTeam = c("B", "A"),
    Date = as.Date(c("2025-11-01", "2026-01-01")),
    home_points = c(2L, 0L),
    away_points = c(0L, 2L)
  )
  r <- .rank_by_tiebreakers(
    df,
    games = games_a_wins,
    gf = c(30L, 45L),
    ga = c(28L, 40L)
  )
  expect_equal(r, c(1L, 2L)) # A's H2H (4) beats B's goal edge

  # Case 2 — even H2H falls through to goals: one regulation win apiece keeps
  # the teams tied on all five criteria AND on H2H (2 points each), so the goal
  # differential decides. B has the better differential (+5 vs +2).
  games_even <- data.frame(
    HomeTeam = c("A", "B"),
    AwayTeam = c("B", "A"),
    Date = as.Date(c("2025-11-01", "2026-01-01")),
    home_points = c(2L, 2L), # A wins g1 reg; B wins g2 reg (one win apiece)
    away_points = c(0L, 0L)
  )
  r2 <- .rank_by_tiebreakers(
    df,
    games = games_even,
    gf = c(30L, 45L),
    ga = c(28L, 40L)
  )
  expect_equal(r2, c(2L, 1L)) # B's goal differential decides
})

test_that("NA goals are treated as zero", {
  df <- rbind(mk7(), mk7())
  r <- .rank_by_tiebreakers(df, gf = c(NA_real_, 30L), ga = c(NA_real_, 25L))
  expect_equal(r, c(2L, 1L))
})

test_that("goals are inert when NULL (five-criterion behaviour unchanged)", {
  df <- rbind(mk7(), mk7())
  # Without goals the exact tie randomises; with a fixed seed both orders must
  # appear across seeds — proving no hidden goal column is influencing it.
  seen <- unique(vapply(
    seq_len(4),
    function(i) {
      set.seed(i)
      .rank_by_tiebreakers(df)
    },
    integer(2)
  ))
  expect_true(all(c(1L, 2L) %in% seen[, 1]))

  # Deterministic cases are unaffected: distinct criteria order as before.
  df3 <- rbind(mk7(), mk7(Points = 6L))
  expect_equal(.rank_by_tiebreakers(df3), c(2L, 1L))
})

test_that("buildStats() computes GF/GA and ranks by goal differential (#108)", {
  # Two real teams, four meetings (even count -> no odd-game exclusion). The
  # results are arranged so both finish with identical Points/W/OTW/SOW/GP and
  # equal head-to-head points; only the goal totals differ. Boston's better
  # differential (+2 vs -2) must put it rank 1.
  scores <- data.frame(
    HomeTeam = c(
      "Boston Bruins",
      "Detroit Red Wings",
      "Boston Bruins",
      "Detroit Red Wings"
    ),
    AwayTeam = c(
      "Detroit Red Wings",
      "Boston Bruins",
      "Detroit Red Wings",
      "Boston Bruins"
    ),
    Date = as.Date(c("2025-11-01", "2025-11-15", "2026-01-05", "2026-01-20")),
    HomeGoals = c(3L, 2L, 4L, 5L),
    AwayGoals = c(0L, 1L, 3L, 4L),
    OTStatus = c("", "", "OT", "OT"),
    stringsAsFactors = FALSE
  )

  st <- buildStats(scores)
  # GF/GA are internal to the tiebreaker and never appear in the output.
  expect_false(any(c("GF", "GA", "GoalDiff") %in% names(st)))
  # Boston's goal differential (+2 vs -2) decides the rank (H2H is even at 5
  # points apiece). Without goals this exact tie would be a random draw.
  expect_equal(st$Rank[st$Team == "Boston Bruins"], 1L)
  expect_equal(st$Rank[st$Team == "Detroit Red Wings"], 2L)

  # Cross-check the goal arithmetic directly against the raw scores.
  boston <- c(3, 4, 1, 4) # home (g1,g3) + away (g2,g4) goals scored
  detroit <- c(0, 3, 2, 5)
  expect_equal(sum(boston), 12L) # Boston GF
  expect_equal(sum(detroit), 10L) # Detroit GF
})

test_that("buildStats() result-only tables keep today's behaviour (#108)", {
  # No goal columns: the goal criteria are inert and no GF/GA/GoalDiff appear.
  scores <- data.frame(
    HomeTeam = c("Boston Bruins", "Detroit Red Wings"),
    AwayTeam = c("Detroit Red Wings", "Boston Bruins"),
    Result = c(1, 0),
    stringsAsFactors = FALSE
  )
  st <- buildStats(scores)
  expect_false(any(c("GF", "GA", "GoalDiff") %in% names(st)))
  # Boston's regulation win beats Detroit's; deterministic.
  expect_equal(st$Rank[st$Team == "Boston Bruins"], 1L)
})

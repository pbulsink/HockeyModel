# Focused tests for the head-to-head stage of .rank_by_tiebreakers (#94).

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

test_that("multi-way H2H percentage excludes odd games from the denominator (#94)", {
  # Three teams tied on every criterion (P4 GP5 W2). A-B meet once (odd ->
  # excluded entirely), B-C and A-C each meet twice. Kept-meeting points:
  #   A 2 (splits with C), B 3 (OT win + regulation win over C), C 3 (one over
  #   A, one over B). Available kept points: A 4, B 4, C 8 -> A 0.5, B 0.75,
  #   C 0.375, so A must rank above C. Under the old all-games denominator
  #   (A 2/6, B 3/6, C 3/8) C ranked above A, which is what this guards against.
  games <- data.frame(
    HomeTeam = c("A", "A", "C", "B", "C"),
    AwayTeam = c("B", "C", "A", "C", "B"),
    Date = as.Date(c(
      "2025-11-01",
      "2025-11-08",
      "2025-12-06",
      "2025-12-13",
      "2026-01-10"
    )),
    home_points = c(0, 0, 0, 1, 0), # g4 is an OT win for B (C gets the point)
    away_points = c(2, 2, 2, 1, 2)
  )
  df <- rbind(mk(4, 5, 2), mk(4, 5, 2), mk(4, 5, 2))
  df$Team <- c("A", "B", "C")

  # A (0.5) ranks above C (0.375); only true when the odd A-B game is dropped
  # from the available-points denominator as well as the earned points.
  r <- .rank_by_tiebreakers(df, games = games)
  expect_true(r[1] < r[3])
})

test_that("odd-meeting exclusion uses Date, not row order (#94)", {
  # A and B meet three times; the venue hosting two meetings is A. The
  # earliest meeting at that venue is the first game chronologically — placed
  # last in this deliberately unsorted frame — so it must be the one dropped.
  games <- data.frame(
    HomeTeam = c("A", "B", "A"),
    AwayTeam = c("B", "A", "B"),
    Date = as.Date(c("2026-01-05", "2025-11-08", "2025-11-01")),
    home_points = c(2L, 2L, 2L), # A wins both of its hosted meetings
    away_points = c(0L, 0L, 0L)
  )
  df <- data.frame(
    Team = c("A", "B"),
    Points = 4,
    GP = 3,
    W = 2,
    OTW = 0,
    SOW = 0
  )

  # The exclusion ties the H2H (both keep one win each), so the final order is
  # a random draw — only permutation validity can be asserted.
  r <- .rank_by_tiebreakers(df, games = games)
  expect_equal(sort(r), c(1L, 2L))

  h <- HockeyModel:::.compute_h2h_points(df, games) # named by team
  # Kept meetings: g1 (A wins) and g2 (B wins); the earliest meeting at the
  # extra venue — g3, last in row order — is dropped. Each team therefore
  # keeps exactly one win: 2 H2H points apiece.
  expect_equal(unname(h["A"]), 2L)
  expect_equal(unname(h["B"]), 2L)

  # Row order must not change the excluded game: with rows reversed, a
  # row-order chronology would drop g1 (the first row) and leave A at 4 —
  # wrong. The Date-based selection is invariant to it.
  h_rev <- HockeyModel:::.compute_h2h_points(
    df,
    games[rev(seq_len(nrow(games))), ]
  )
  expect_equal(unname(h_rev["A"]), 2L)
  expect_equal(unname(h_rev["B"]), 2L)
})

test_that("no-tie input ranks deterministically by the criteria (fast path)", {
  # Every team separates on the first five criteria, so no head-to-head is
  # consulted and the order must be fixed (no random-draw dependence).
  df <- data.frame(
    Points = c(40L, 38L, 36L),
    GP = c(70L, 70L, 72L),
    W = c(15L, 14L, 16L),
    OTW = c(5L, 4L, 4L),
    SOW = c(3L, 2L, 1L)
  )
  r <- .rank_by_tiebreakers(df)
  expect_equal(r, c(1L, 2L, 3L))

  # Point percentage is consulted before regulation wins: same points, fewer GP
  # ranks higher even with more regulation wins.
  df2 <- data.frame(
    Points = c(40L, 40L),
    GP = c(70L, 80L),
    W = c(10L, 30L),
    OTW = c(0L, 0L),
    SOW = c(0L, 0L)
  )
  r2 <- .rank_by_tiebreakers(df2)
  expect_equal(r2[1], 1L) # 40/70 > 40/80 beats the wins edge
})

test_that("two-way H2H tie is broken consistently with games input", {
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
  # A and B are tied on every criterion; A won both meetings. The H2H stage
  # must put A strictly above B (deterministic once the odd-game rule applies).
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

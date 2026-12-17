# Tests for .rank_by_tiebreakers_batch (#94 performance follow-up). It must
# reproduce the per-sim .rank_by_tiebreakers() output: deterministically when no
# teams tie on all five criteria, and consistently (H2H + random draw) when they do.

test_that("batch rank is deterministic and criterion-correct with no ties", {
  # Two simulations, three teams each; every team separates on the criteria, so
  # the ranking must be fixed (no random-draw dependence).
  points <- rbind(c(40L, 38L, 36L), c(50L, 49L, 12L))
  gp <- rbind(c(70L, 70L, 72L), c(80L, 78L, 60L))
  w <- rbind(c(15L, 14L, 16L), c(20L, 19L, 5L))
  otw <- rbind(c(5L, 4L, 3L), c(3L, 2L, 4L))
  sow <- rbind(c(3L, 2L, 1L), c(2L, 1L, 0L))

  r <- .rank_by_tiebreakers_batch(points, gp, w, otw, sow)
  expect_equal(dim(r), c(2L, 3L))
  # Sim 1: points order 40 > 38 > 36. Sim 2: 50 > 49 > 12.
  expect_equal(unname(r[1, ]), c(1L, 2L, 3L))
  expect_equal(unname(r[2, ]), c(1L, 2L, 3L))

  # Point percentage is consulted before regulation wins: same points, fewer GP
  # ranks higher even with more regulation wins.
  p2 <- rbind(c(40L, 40L))
  g2 <- rbind(c(70L, 80L))
  w2 <- rbind(c(10L, 30L))
  o2 <- rbind(c(0L, 0L))
  s2 <- rbind(c(0L, 0L))
  expect_equal(
    unname(.rank_by_tiebreakers_batch(p2, g2, w2, o2, s2)[1, ]),
    c(1L, 2L)
  )
})

test_that("batch rank matches the per-sim function for tied teams with H2H", {
  # One sim, two teams exactly tied on all five criteria; A beat B in both
  # meetings (4-0). The H2H term must put A strictly above B.
  points <- matrix(c(4L, 4L), nrow = 1)
  gp <- matrix(c(2L, 2L), nrow = 1)
  w <- matrix(c(2L, 2L), nrow = 1)
  otw <- matrix(c(0L, 0L), nrow = 1)
  sow <- matrix(c(0L, 0L), nrow = 1)
  h2h <- matrix(c(4L, 0L), nrow = 1)

  expect_equal(
    unname(.rank_by_tiebreakers_batch(points, gp, w, otw, sow, h2h)[1, ]),
    c(1L, 2L)
  )

  # Cross-check against the canonical per-sim implementation using a games table
  # that yields the same H2H split (A wins both meetings -> A 4, B 0).
  df <- data.frame(
    Team = c("A", "B"),
    Points = 4L,
    GP = 2L,
    W = 2L,
    OTW = 0L,
    SOW = 0L
  )
  games <- data.frame(
    HomeTeam = c("A", "B"),
    AwayTeam = c("B", "A"),
    Date = as.Date(c("2025-11-01", "2026-01-01")),
    home_points = c(2L, 0L),
    away_points = c(0L, 2L)
  )
  r <- .rank_by_tiebreakers(df, games = games)
  expect_true(r[1] < r[2]) # A above B in both implementations
})

test_that("batch rank falls back to a random draw on exact ties without H2H", {
  # Tied teams with no H2H data: the order is not fixed, so it must be a valid
  # permutation of 1..n (the only invariant we can assert deterministically).
  points <- rbind(c(4L, 4L), c(9L, 1L))
  gp <- rbind(c(2L, 2L), c(5L, 3L))
  w <- rbind(c(2L, 2L), c(4L, 0L))
  otw <- matrix(c(0L, 0L, 0L, 0L), nrow = 2)
  sow <- matrix(c(0L, 0L, 0L, 0L), nrow = 2)

  r <- .rank_by_tiebreakers_batch(points, gp, w, otw, sow)
  expect_equal(sort(r[1, ]), c(1L, 2L)) # a permutation of 1:2
})

test_that("batch rank applies goal criteria after H2H (#108)", {
  # One sim, three teams tied on the first five criteria. A and B have equal
  # H2H (4 apiece) but B has the better goal differential; C is below both on
  # H2H (0). Expected order: B > A > C — goals decide only within the H2H tie.
  points <- matrix(c(4L, 4L, 4L), nrow = 1)
  gp <- matrix(c(3L, 3L, 3L), nrow = 1)
  w <- matrix(c(2L, 2L, 2L), nrow = 1)
  otw <- matrix(c(0L, 0L, 0L), nrow = 1)
  sow <- matrix(c(0L, 0L, 0L), nrow = 1)
  h2h <- matrix(c(4L, 4L, 0L), nrow = 1)
  gf <- matrix(c(30L, 45L, 40L), nrow = 1)
  ga <- matrix(c(25L, 38L, 39L), nrow = 1) # diffs: A +5, B +7, C +1

  r <- .rank_by_tiebreakers_batch(
    points,
    gp,
    w,
    otw,
    sow,
    h2h,
    gf = gf,
    ga = ga
  )
  expect_equal(unname(r[1, ]), c(2L, 1L, 3L))

  # With no H2H supplied the goal criteria decide directly: B > A > C.
  r2 <- .rank_by_tiebreakers_batch(points, gp, w, otw, sow, gf = gf, ga = ga)
  expect_equal(unname(r2[1, ]), c(2L, 1L, 3L))

  # Goals absent: the five-criterion tie randomises (permutation only).
  r3 <- .rank_by_tiebreakers_batch(points, gp, w, otw, sow)
  expect_equal(sort(r3[1, ]), c(1L, 2L, 3L))

  # Seven-column fast path: teams separated on goals alone are deterministic.
  gf4 <- matrix(c(30L, 45L, 60L), nrow = 1)
  ga4 <- matrix(c(25L, 38L, 70L), nrow = 1) # diffs +5, +7, -10
  r4 <- .rank_by_tiebreakers_batch(points, gp, w, otw, sow, gf = gf4, ga = ga4)
  expect_equal(unname(r4[1, ]), c(2L, 1L, 3L)) # B > A > C by differential
})

test_that("batch rank is unchanged when goals are NULL (regression guard)", {
  points <- rbind(c(4L, 4L), c(50L, 49L))
  gp <- rbind(c(3L, 3L), c(80L, 78L))
  w <- rbind(c(2L, 2L), c(20L, 19L))
  otw <- matrix(c(0L, 0L, 3L, 2L), nrow = 2)
  sow <- matrix(c(0L, 0L, 4L, 1L), nrow = 2)

  r_null <- .rank_by_tiebreakers_batch(points, gp, w, otw, sow)
  # Same inputs with explicit NULL goals must give the same deterministic order.
  r_explicit <- .rank_by_tiebreakers_batch(
    points,
    gp,
    w,
    otw,
    sow,
    gf = NULL,
    ga = NULL
  )
  expect_equal(r_null, r_explicit)
})

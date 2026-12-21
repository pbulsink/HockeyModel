test_that(".league_names returns the known leagues (#42)", {
  expect_identical(.league_names(), c("NHL", "PWHL"))
})

test_that(".resolve_leagues mirrors the old frontend resolver (#42)", {
  expect_equal(.resolve_leagues(NULL), c("NHL", "PWHL"))
  expect_equal(.resolve_leagues(NA_character_), c("NHL", "PWHL"))
  expect_equal(.resolve_leagues("both"), c("NHL", "PWHL"))
  expect_equal(.resolve_leagues("nhl"), "NHL")
  expect_equal(.resolve_leagues("PWHL"), "PWHL")
  expect_error(.resolve_leagues("ahl"), "league")
  expect_error(.resolve_leagues(c("nhl", "pwhl")), "league")
})

test_that("frontend aliases delegate to the shared resolvers (#42)", {
  expect_identical(
    .resolve_frontend_leagues("nhl"),
    .resolve_leagues("nhl")
  )
  expect_identical(
    .simplify_frontend_result(list(nhl = 1), "NHL"),
    .simplify_league_result(list(nhl = 1), "NHL")
  )
})

test_that(".simplify_league_result unwraps single-league results (#42)", {
  expect_identical(
    .simplify_league_result(list(nhl = "a", pwhl = "b"), "NHL"),
    "a"
  )
  expect_identical(
    .simplify_league_result(list(nhl = "a", pwhl = "b"), c("NHL", "PWHL")),
    list(nhl = "a", pwhl = "b")
  )
})

test_that(".value_for_league splits named lists and defaults (#42)", {
  expect_identical(.value_for_league(list(nhl = 1, pwhl = 2), "pwhl"), 2)
  expect_identical(.value_for_league(list(NHL = 1), "NHL"), 1)
  expect_identical(.value_for_league(NULL, "NHL", default = 9), 9)
  expect_identical(
    .value_for_league("scalar", "pwhl", use_default = TRUE, default = 9),
    9
  )
  # Unnamed lists and scalars pass through untouched
  expect_identical(.value_for_league(list(1, 2), "pwhl"), list(1, 2))
  expect_identical(.value_for_league("x", "pwhl"), "x")
})

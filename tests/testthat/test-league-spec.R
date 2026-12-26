test_that(".league_spec describes both leagues (#42)", {
  nhl <- .league_spec("NHL")
  pwhl <- .league_spec("pwhl")

  expect_setequal(
    names(nhl),
    c(
      "name",
      "schedule",
      "scores",
      "params",
      "weights",
      "b2b",
      "ot_split",
      "points",
      "prepare",
      "team_colours",
      "data_objects"
    )
  )
  expect_equal(nhl$name, "NHL")
  expect_equal(pwhl$name, "PWHL")
  expect_null(nhl$prepare)
  expect_identical(.league_spec("pwhl")$prepare, .pwhl_add_result)
})

test_that("the spec points at each league's data objects (#42)", {
  expect_equal(.league_data("NHL", "schedule"), HockeyModel::schedule)
  expect_equal(.league_data("PWHL", "schedule"), HockeyModel::pwhlSchedule)
  expect_equal(
    .league_data("PWHL", "params"),
    list(
      m = HockeyModel::pwhl_m,
      rho = HockeyModel::pwhl_rho,
      beta = HockeyModel::pwhl_beta,
      eta = HockeyModel::pwhl_eta,
      k = HockeyModel::pwhl_k
    )
  )
  expect_equal(
    .league_data("NHL", "weights"),
    list(xi = DC_XI_NHL, upsilon = DC_UPSILON_NHL, nu = DC_NU_NHL)
  )
  expect_equal(.league_data("PWHL", "weights")$nu, DC_NU_PWHL)
})

test_that("b2b and the OT split are league-independent (#42, Q1)", {
  expect_identical(.league_spec("NHL")$b2b, .league_spec("PWHL")$b2b)
  expect_identical(
    .league_spec("NHL")$ot_split,
    list(ot = 0.6858606, so = 0.3141394)
  )
})

test_that("the points map matches what the simulators award (#42)", {
  nhl <- .league_spec("NHL")$points
  expect_identical(
    nhl$home[["0.75"]],
    2L
  )
  expect_equal(
    nhl$home,
    c("1" = 2L, "0.75" = 2L, "0.6" = 2L, "0.4" = 1L, "0.25" = 1L, "0" = 0L)
  )
  # PWHL: regulation win is worth more than an OT/SO win
  pwhl <- .league_spec("PWHL")$points
  expect_equal(
    pwhl$home,
    c("1" = 3L, "0.75" = 2L, "0.6" = 2L, "0.4" = 1L, "0.25" = 1L, "0" = 0L)
  )
  expect_equal(
    pwhl$away,
    c("1" = 0L, "0.75" = 2L, "0.6" = 2L, "0.4" = 1L, "0.25" = 1L, "0" = 3L)
  )
})

test_that(".league_spec rejects invalid leagues (#42)", {
  expect_error(.league_spec("ahl"), "league")
  expect_error(.league_spec(c("NHL", "PWHL")), "league")
  expect_error(.league_spec("both"), "single league")
})

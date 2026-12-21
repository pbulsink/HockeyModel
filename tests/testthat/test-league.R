test_that(".assert_league accepts known leagues case-insensitively (#42)", {
  expect_identical(.assert_league("NHL"), "NHL")
  expect_identical(.assert_league("nhl"), "NHL")
  expect_identical(.assert_league("PWHL"), "PWHL")
  expect_identical(.assert_league("pwhl"), "PWHL")
  expect_identical(.assert_league("both"), "BOTH")
})

test_that(".assert_league errors on invalid input (#42)", {
  expect_error(.assert_league("ahl"), "league")
  expect_error(.assert_league("NHL "), "league")
  expect_error(.assert_league(c("NHL", "PWHL")), "league")
  expect_error(.assert_league(NA_character_), "league")
  expect_error(.assert_league(1), "league")
  expect_error(.assert_league(NULL), "league")
})

test_that("graphics functions reject unknown leagues (#42)", {
  # Previously an invalid league silently fell through to the NHL branch;
  # it must now error at the argument.
  expect_error(
    format_playoff_odds(data.frame(), league = "ahl"),
    "league"
  )
  expect_error(
    plot_odds_today(league = "ahl"),
    "league"
  )
  expect_error(
    plot_team_rating(league = "ahl"),
    "league"
  )
})

test_that(".tune_dc_weight validates through .assert_league (#42)", {
  expect_error(.tune_dc_weight(league = "ahl"), "league")
  # lowercase input is uppercased and passes validation instead of tripping
  # match.arg's partial-matching error
  expect_silent(.assert_league("pwhl"))
})

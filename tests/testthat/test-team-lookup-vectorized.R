test_that(".getTeamConferences() and .getTeamDivisions() map every team vectorized", {
  tc <- HockeyModel::teamColours
  # Current-franchise names (cleaned), as used by scores/sim_engine.
  teams <- .clean_names(tc$Team)[nzchar(tc$Conference)]

  conf <- .getTeamConferences(teams)
  div <- .getTeamDivisions(teams)

  expect_type(conf, "character")
  expect_identical(
    conf,
    unname(tc$Conference[match(teams, tc$Team)])
  )
  expect_identical(
    div,
    unname(tc$Division[match(teams, tc$Team)])
  )
})

test_that(".getTeamConferences() and .getTeamDivisions() keep single-team behaviour", {
  # Named, so a scalar lookup still carries its team name.
  tc <- HockeyModel::teamColours

  expect_identical(
    .getTeamConferences("Boston Bruins"),
    setNames(tc$Conference[tc$Team == "Boston Bruins"], "Boston Bruins")
  )
  expect_identical(
    .getTeamDivisions("Boston Bruins"),
    setNames(tc$Division[tc$Team == "Boston Bruins"], "Boston Bruins")
  )
})

test_that(".getTeamConferences() and .getTeamDivisions() error on unknown teams", {
  expect_error(
    .getTeamConferences("Vermont Lake Monsters"),
    "Vermont Lake Monsters"
  )
  expect_error(
    .getTeamDivisions("Vermont Lake Monsters"),
    "Vermont Lake Monsters"
  )
})

test_that("Utah Mammoth is not shadowed by the legacy Arizona Coyotes row (#122)", {
  expect_equal(unname(.getTeamDivisions("Utah Mammoth")), "Central")
  expect_equal(unname(.getTeamDivisions("Utah  Mammoth")), "Central")
  expect_equal(unname(.getTeamDivisions("Arizona Coyotes")), "Central")
})

test_that(".getDivisions() lists only the four NHL divisions for pace posts (#122)", {
  expect_setequal(
    .getDivisions(),
    c("Atlantic", "Central", "Metropolitan", "Pacific")
  )
})

test_that(".getDivisions() skips missing and blank names and preserves order (#122)", {
  team_colours <- data.frame(
    Division = c("Central", NA_character_, " ", "Atlantic", "", "Central")
  )

  expect_identical(.getDivisions(team_colours), c("Central", "Atlantic"))
})

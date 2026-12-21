test_that("teamColours is one table with a League column", {
  tc <- HockeyModel::teamColours
  expect_true(all(c("League", "Logo", "PWHLID") %in% names(tc)))
  expect_setequal(unique(tc$League), c("NHL", "PWHL"))
  expect_equal(sum(tc$League == "PWHL"), 12L)
  expect_true(all(is.na(tc$Logo[tc$League == "PWHL"])))
  expect_true(all(is.na(tc$PWHLID[tc$League == "NHL"])))
  expect_false(
    "pwhlTeamColours" %in% data(package = "HockeyModel")$results[, "Item"]
  )
})

test_that("non-current NHL franchises stay in the dataset and resolve by name", {
  retired <- c(
    "Arizona Coyotes",
    "Atlanta Thrashers",
    "Hartford Whalers",
    "Quebec Nordiques",
    "Minnesota North Stars"
  )
  expect_true(all(retired %in% HockeyModel::teamColours$Team))
  # Hartford has no .clean_names() alias, so it resolves as itself; the others
  # are aliased to their successor franchise before lookup (pre-existing).
  expect_equal(.getShortTeam("Hartford Whalers"), "HFD")
  expect_equal(.getTeamDivisions("Hartford Whalers")[[1]], "")
})

test_that(".league_teams() excludes non-current franchises", {
  nhl <- .league_teams("NHL")
  expect_equal(nrow(nhl), 32L)
  expect_false(any(nhl$Division == ""))
  expect_equal(nrow(.league_teams("PWHL")), 12L)
})

test_that(".getDivisions()/.getConferences() have no blank levels", {
  expect_false("" %in% .getDivisions())
  expect_false("" %in% .getConferences())
  expect_setequal(
    .getDivisions(),
    c("Pacific", "Central", "Metropolitan", "Atlantic")
  )
  expect_setequal(.getConferences("PWHL"), "PWHL")
})

test_that("ShortCode collisions resolve by league and error when ambiguous", {
  expect_equal(.getLongTeam("BOS", league = "NHL"), "Boston Bruins")
  expect_equal(.getLongTeam("BOS", league = "PWHL"), "Boston Fleet")
  expect_equal(.getShortTeam("Boston Fleet", league = "PWHL"), "BOS")
  expect_error(
    .getLongTeam("BOS", league = NULL),
    "ambiguous",
    ignore.case = TRUE
  )
})

test_that("PWHL names bypass the NHL franchise chain", {
  expect_equal(.getTeamDivisions("Boston Fleet", league = "PWHL")[[1]], "PWHL")
  expect_equal(
    .getLongTeam(c("MIN", "NY"), league = "PWHL"),
    c("Minnesota Frost", "New York Sirens")
  )
})

test_that(".pwhl_resolve_team_name() maps PWHLID through the merged table", {
  expect_equal(.pwhl_resolve_team_name(1), "Boston Fleet")
})

test_that("raw names are matched before cleaned ones (#122)", {
  expect_equal(unname(.getTeamDivisions("Utah Mammoth")), "Central")
})

# League resolvers for the season getters (#42): `getSeasonStartDate()`,
# `getSeasonEndDate()`, and `getSeason()` gain a `league` argument and
# dispatch to league-specific implementations. Season IDs differ by league
# (NHL eight-digit string, PWHL integer), so these never fan out to both.

mock_pwhl_seasons <- data.frame(
  id = c(1L, 2L, 3L),
  name = c("2023-24", "2024-25", "2025-26"),
  shortname = c("23-24", "24-25", "25-26"),
  career = c(1L, 1L, 1L),
  playoff = c(0L, 0L, 0L),
  start_date = as.Date(c("2023-10-01", "2024-10-01", "2025-10-01")),
  end_date = as.Date(c("2024-04-10", "2025-04-10", "2026-04-10")),
  stringsAsFactors = FALSE
)

test_that("getSeasonStartDate resolves PWHL seasons (#42)", {
  local_mocked_bindings(
    getPWHLSeasons = function() mock_pwhl_seasons,
    .package = "HockeyModel"
  )

  expect_equal(
    getSeasonStartDate(season = 2L, league = "PWHL"),
    as.Date("2024-10-01")
  )
  # The default season is the most recent regular season.
  expect_equal(getSeasonStartDate(league = "PWHL"), as.Date("2025-10-01"))
  # Lowercase league names are accepted, like everywhere else.
  expect_equal(
    getSeasonStartDate(season = 2L, league = "pwhl"),
    as.Date("2024-10-01")
  )
})

test_that("getSeasonStartDate rejects BOTH and unknown leagues (#42)", {
  expect_error(getSeasonStartDate(league = "both"), "single league")
  expect_error(getSeasonStartDate(league = "ahl"), "league")
})

test_that("getSeasonStartDate errors for an unknown PWHL season (#42)", {
  local_mocked_bindings(
    getPWHLSeasons = function() mock_pwhl_seasons,
    .package = "HockeyModel"
  )

  expect_error(
    getSeasonStartDate(season = 99L, league = "PWHL"),
    "unavailable"
  )
})

test_that("getSeasonStartDate falls back to the PWHL schedule offline (#42)", {
  local_mocked_bindings(
    getPWHLSeasons = function() cli::cli_abort("no network access"),
    .package = "HockeyModel"
  )

  offline_pwhl_schedule <- data.frame(
    Date = as.Date(c("2025-10-05", "2025-11-20")),
    GameType = c("R", "R"),
    stringsAsFactors = FALSE
  )

  expect_equal(
    getSeasonStartDate(schedule = offline_pwhl_schedule, league = "PWHL"),
    as.Date("2025-10-05")
  )
  # A specific season cannot be derived from the schedule: no season column.
  expect_error(
    getSeasonStartDate(
      season = 2L,
      schedule = offline_pwhl_schedule,
      league = "PWHL"
    ),
    "unavailable"
  )
})

test_that("getSeasonEndDate resolves PWHL seasons (#42)", {
  local_mocked_bindings(
    getPWHLSeasons = function() mock_pwhl_seasons,
    .package = "HockeyModel"
  )

  expect_equal(
    getSeasonEndDate(season = 2L, league = "PWHL"),
    as.Date("2025-04-10")
  )
  expect_equal(getSeasonEndDate(league = "PWHL"), as.Date("2026-04-10"))
})

test_that("getSeason maps PWHL dates to season IDs (#42)", {
  local_mocked_bindings(
    getPWHLSeasons = function() mock_pwhl_seasons,
    .package = "HockeyModel"
  )

  expect_equal(getSeason(as.Date("2025-01-15"), league = "PWHL"), 2L)
  # A date outside every season window has no match.
  expect_null(getSeason(as.Date("2022-01-15"), league = "PWHL"))
})

test_that("getSeason errors when the PWHL season API is unavailable (#42)", {
  local_mocked_bindings(
    getPWHLSeasons = function() cli::cli_abort("no network access"),
    .package = "HockeyModel"
  )

  expect_error(getSeason(as.Date("2025-01-15"), league = "PWHL"), "unavailable")
})

test_that("NHL season getters keep working with the default league (#42)", {
  local_mocked_bindings(
    .fetch_nhl_seasons = function() NULL,
    .package = "HockeyModel"
  )

  offline_nhl_schedule <- data.frame(
    Date = c(as.Date("2019-04-06"), as.Date("2019-05-30")),
    HomeTeam = c("Team A", "Team B"),
    AwayTeam = c("Team B", "Team A"),
    GameID = c(2018012345, 2018999999),
    GameType = c("R", "P"),
    GameStatus = c("Final", "FUT"),
    stringsAsFactors = FALSE
  )

  expect_equal(
    getSeasonStartDate(season = "20182019", schedule = offline_nhl_schedule),
    as.Date("2019-04-06")
  )
  expect_equal(
    getSeasonEndDate(season = "20182019", schedule = offline_nhl_schedule),
    as.Date("2019-05-30")
  )
  expect_equal(
    getSeason(as.Date("2019-04-20"), schedule = offline_nhl_schedule),
    "20182019"
  )
})

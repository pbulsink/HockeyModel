# Build the 2021-22 clinch backtest fixture
# (tests/testthat/fixtures/clinch-2021-22-season.rds)
#
# The clinch tests need a complete, offline season: played scores plus the
# remaining schedule, so a mid-season snapshot can be cut at any date without
# network access. HockeyModel::scores already holds the whole season, so the
# fixture is a pure slice of it — no API calls, reproducible from package data.
#
# Only regular-season rows are kept. The 2021 season's GameID prefix also
# carries the 89 playoff games (2022-05-02 to 2022-06-26), and those would be
# counted as *played* games in every snapshot cut before May: buildStats()
# folds them into GP/Points/W, inflating the playoff teams (Colorado reached
# GP 102 / 152 points instead of 82 / 126). The season is still a complete
# 82-game round robin over 32 teams once they are dropped.

library(dplyr)

out <- "tests/testthat/fixtures/clinch-2021-22-season.rds"

season_year <- 2021L # the season's GameID prefix (October start year)

fx <- HockeyModel::scores |>
  filter(
    substr(as.character(GameID), 1L, 4L) == as.character(season_year),
    GameType == "R"
  ) |>
  droplevels()

stopifnot(nrow(fx) == 1312L)
stopifnot(length(unique(c(fx$HomeTeam, fx$AwayTeam))) == 32L)
# A complete regular season is 32 teams x 82 games / 2.
stopifnot(nrow(fx) == 32L * 82L / 2L)

saveRDS(fx, out, version = 2)
writeLines(
  sprintf(
    "Built %s: %d regular-season games, %s to %s.",
    out,
    nrow(fx),
    format(min(fx$Date)),
    format(max(fx$Date))
  ),
  file.path("data-raw", "build-clinch-fixture.log")
)

# League resolvers for the season getters (#42).
#
# `getSeasonStartDate()`, `getSeasonEndDate()`, and `getSeason()` gain a
# `league` argument and dispatch to league-specific implementations. Season
# IDs differ by league (NHL eight-digit string, PWHL integer), and the two
# APIs are standalone (the user's explicit decision — see the plan's Phase 2
# override), so these never fan out to both leagues: `league = "both"` errors.

#' Get Season Start Date
#'
#' @description Resolves a season's start date. The season argument's type
#'   follows the league: an eight-character code (e.g. `"20182019"`) for the
#'   NHL, an integer for the PWHL. When the API is unavailable the NHL falls
#'   back to its schedule; the PWHL schedule carries no season information, so
#'   only the current season can be derived there, and an end date cannot.
#'
#' @param season Season ID, or NULL for the current/most recent season.
#' @param schedule Schedule used to derive dates when the API is unavailable.
#'   Defaults to the league's package data (see `league`).
#' @param league (`character(1)`) `"NHL"` (default) or `"PWHL"`,
#'   case-insensitive. `"both"` is rejected: season lookups are single-league.
#'
#' @return Season start date as date
#' @export
getSeasonStartDate <- function(
  season = NULL,
  schedule = HockeyModel::schedule,
  league = "NHL"
) {
  league <- .assert_single_league(league)
  if (missing(schedule)) {
    schedule <- .league_data(league, "schedule")
  }
  switch(
    league,
    NHL = .get_season_start_date_nhl(
      season = season,
      schedule = schedule
    ),
    PWHL = .get_season_start_date_pwhl(
      season = season,
      schedule = schedule
    )
  )
}

#' Get Season End Date
#'
#' @inheritParams getSeasonStartDate
#'
#' @return Season end date (as date)
#' @export
getSeasonEndDate <- function(
  season = NULL,
  schedule = HockeyModel::schedule,
  league = "NHL"
) {
  league <- .assert_single_league(league)
  if (missing(schedule)) {
    schedule <- .league_data(league, "schedule")
  }
  switch(
    league,
    NHL = .get_season_end_date_nhl(
      season = season,
      schedule = schedule
    ),
    PWHL = .get_season_end_date_pwhl(
      season = season,
      schedule = schedule
    )
  )
}

#' Get Season from Game Date
#'
#' @param gamedate The date of the game to check for season.
#' @param schedule Schedule used to derive the season when the API is
#'   unavailable. Defaults to the league's package data (see `league`).
#' @param league (`character(1)`) `"NHL"` (default) or `"PWHL"`,
#'   case-insensitive. `"both"` is rejected: season lookups are single-league.
#'
#' @return a season id — character for the NHL (e.g. `"20172018"`), integer
#'   for the PWHL — or `NULL` when no season window contains the date.
#' @export
getSeason <- function(
  gamedate = Sys.Date(),
  schedule = HockeyModel::schedule,
  league = "NHL"
) {
  league <- .assert_single_league(league)
  if (missing(schedule)) {
    schedule <- .league_data(league, "schedule")
  }
  switch(
    league,
    NHL = .get_season_nhl(
      gamedate = gamedate,
      schedule = schedule
    ),
    # No schedule fallback for PWHL (see `.get_season_pwhl()`), so the
    # league's schedule default is simply not passed on.
    PWHL = .get_season_pwhl(gamedate = gamedate)
  )
}

#' Assert that `league` names one league, not both
#'
#' @param league (`character(1)`) Value to validate.
#' @returns (`character(1)`) The uppercased league name.
#' @keywords internal
.assert_single_league <- function(league) {
  league <- .assert_league(league)
  if (league == "BOTH") {
    cli::cli_abort(
      "{.arg league} must be a single league ({.or {.val nhl}, {.val pwhl}}), not {.val BOTH}: season lookups are league-specific."
    )
  }
  league
}

#' Season start date (PWHL implementation)
#'
#' @description League-specific implementation behind [getSeasonStartDate()].
#'   The PWHL schedule carries no season column, so when the API is
#'   unavailable only the current season can be derived, from regular-season
#'   game dates.
#'
#' @param season PWHL season ID or NULL for the most recent regular season.
#' @param schedule PWHL schedule used for the offline fallback.
#' @returns Season start date as date
#' @keywords internal
.get_season_start_date_pwhl <- function(
  season = NULL,
  schedule = HockeyModel::pwhlSchedule
) {
  seasons <- tryCatch(getPWHLSeasons(), error = function(e) NULL)

  if (!is.null(seasons) && nrow(seasons) > 0) {
    reg <- .pwhl_regular_seasons(seasons)
    if (is.null(season)) {
      if (nrow(reg) == 0) {
        cli::cli_abort("No PWHL regular season found in the API data.")
      }
      return(reg$start_date[which.max(reg$id)])
    }
    if (season %in% reg$id) {
      return(as.Date(reg[reg$id == season, ]$start_date))
    }
    cli::cli_abort(
      "Season start date for {.val {season}} unavailable: the PWHL API knows no such season."
    )
  }

  # API unavailable: the schedule has no season information, so only the
  # current season can be derived.
  if (!is.null(season)) {
    cli::cli_abort(
      "Season start date for {.val {season}} unavailable: no network access and the PWHL schedule carries no season information."
    )
  }
  start <- .pwhl_season_start_date(schedule)
  if (is.na(start)) {
    cli::cli_abort(
      "PWHL season start date unavailable: no network access and no games found in the local schedule."
    )
  }
  start
}

#' Season end date (PWHL implementation)
#'
#' @description League-specific implementation behind [getSeasonEndDate()].
#'   There is no schedule-based fallback: the PWHL schedule carries no season
#'   information, so an end date exists only in the API data.
#'
#' @inheritParams .get_season_start_date_pwhl
#' @returns Season end date as date
#' @keywords internal
.get_season_end_date_pwhl <- function(
  season = NULL,
  schedule = HockeyModel::pwhlSchedule
) {
  # `schedule` is intentionally unused: the PWHL schedule carries no season
  # information, so there is nothing to fall back to when the API is down.
  seasons <- tryCatch(getPWHLSeasons(), error = function(e) NULL)

  if (!is.null(seasons) && nrow(seasons) > 0) {
    reg <- .pwhl_regular_seasons(seasons)
    if (is.null(season)) {
      if (nrow(reg) == 0) {
        cli::cli_abort("No PWHL regular season found in the API data.")
      }
      return(reg$end_date[which.max(reg$id)])
    }
    if (season %in% reg$id) {
      return(as.Date(reg[reg$id == season, ]$end_date))
    }
    cli::cli_abort(
      "Season end date for {.val {season}} unavailable: the PWHL API knows no such season."
    )
  }

  # The PWHL schedule carries no season information, so there is no
  # schedule-based fallback: an end date exists only in the API data.
  cli::cli_abort(
    "Season end date for {.val {if (is.null(season)) \"current\" else season}} unavailable: no network access and the PWHL schedule carries no season information."
  )
}

#' Season from game date (PWHL implementation)
#'
#' @description League-specific implementation behind [getSeason()]. Maps a
#'   date onto the PWHL regular season whose window contains it; unlike the
#'   NHL there is no schedule-based fallback, because the PWHL schedule
#'   carries no season information to reconstruct windows from.
#'
#' @param gamedate (`Date` or date-like) Date to map.
#' @returns (`integer(1)` or `NULL`) The season ID containing the date.
#' @keywords internal
.get_season_pwhl <- function(gamedate = Sys.Date()) {
  if (!is.Date(gamedate)) {
    cli::cli_abort("{.arg gamedate} must be a Date or date-like value.")
  }

  seasons <- tryCatch(getPWHLSeasons(), error = function(e) NULL)
  if (is.null(seasons) || nrow(seasons) == 0) {
    cli::cli_abort(
      "Cannot map dates to PWHL seasons: no network access and season metadata is unavailable."
    )
  }

  reg <- .pwhl_regular_seasons(seasons)
  gamedate <- as.Date(gamedate)
  matches <- reg[reg$start_date <= gamedate & reg$end_date >= gamedate, ]
  if (nrow(matches) == 1) {
    return(matches$id)
  }
  NULL
}

#' PWHL regular-season rows from season metadata
#'
#' @description Career seasons minus preseason entries, matching the filter
#'   [getCurrentPWHLSeason()] applies.
#'
#' @param seasons (`data.frame`) Season metadata from [getPWHLSeasons()].
#' @returns (`data.frame`) Regular-season rows.
#' @keywords internal
.pwhl_regular_seasons <- function(seasons) {
  reg <- seasons[seasons$career == 1, ]
  reg[!grepl("pre", tolower(reg$name)), ]
}

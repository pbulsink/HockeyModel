# League-agnostic team metadata lookups over the merged `teamColours` table.
# Non-current NHL franchises (blank Division/Conference) stay in the table so
# historical graphs still resolve; only the current-teams view drops them.

#' Full team table for one league
#'
#' @details Retired franchises are included: lookups must resolve them by name
#'   so historical plots keep working. Use `.league_teams()` for enumeration.
#'
#' @param league (`character(1)`) `"NHL"` or `"PWHL"`, or `NULL` for both.
#' @param teamColours (`data.frame`) Team metadata table.
#' @returns (`data.frame`) Rows of `teamColours` for `league`.
#' @keywords internal
.league_table <- function(
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  league <- .team_league(league, teamColours)
  if (is.null(league) || !"League" %in% names(teamColours)) {
    return(teamColours)
  }
  teamColours[teamColours$League == league, , drop = FALSE]
}

#' Current teams for one league
#'
#' @details Non-current franchises are marked by a blank `Division`; that
#'   inference is documented here only, so a `Current` column isn't needed.
#'
#' @inheritParams .league_table
#' @returns (`data.frame`) Current-team rows of `teamColours`.
#' @keywords internal
.league_teams <- function(
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  tbl <- .league_table(league, teamColours)
  tbl[tbl$Division != "", , drop = FALSE]
}

#' Get conference names for a league
#'
#' @inheritParams .league_teams
#' @returns (`character`) Unique conference names of current teams.
#' @keywords internal
.getConferences <- function(
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  unique(.league_teams(league, teamColours)$Conference)
}

#' Get division names for a league
#'
#' @inheritParams .league_teams
#' @returns (`character`) Unique division names of current teams.
#' @keywords internal
.getDivisions <- function(
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  unique(.league_teams(league, teamColours)$Division)
}

#' Team metadata column lookup, vectorized
#'
#' @details NHL names are first run through [.clean_names()] franchise-chain
#'   mapping; PWHL names are not, since the chain only knows NHL franchises.
#'   Raw table names are matched before cleaned ones: `.clean_names()` aliases
#'   historical franchises (e.g. Arizona Coyotes) to their current name, so
#'   cleaning the table too made the stale alias row shadow the real one (#122).
#'
#' @param teams (`character`) Team names.
#' @param column (`character(1)`) Column of `teamColours` to return.
#' @param league (`character(1)`) `"NHL"` or `"PWHL"`.
#' @param teamColours (`data.frame`) Team metadata table.
#' @returns (`character`) The column's values for each input team, in input
#'   order. A single team keeps its name as result name.
#' @keywords internal
.getTeamColumn <- function(
  teams,
  column,
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  if (!column %in% names(teamColours)) {
    cli::cli_abort(
      "{.arg column} {.val {column}} is not in {.arg teamColours}."
    )
  }
  tbl <- .league_table(league, teamColours)
  cleaned <- gsub("\\s+", " ", trimws(teams))
  if (!identical(.team_league(league, teamColours), "PWHL")) {
    cleaned <- .clean_names(cleaned)
  }
  idx <- match(cleaned, tbl$Team)
  miss <- is.na(idx)
  if (any(miss) && !identical(.team_league(league, teamColours), "PWHL")) {
    idx[miss] <- match(cleaned[miss], .clean_names(tbl$Team))
  }
  # Silently returning NA made downstream ranking and grouping fail far away
  # from the cause (e.g. a misspelled team), so surface it here instead.
  if (anyNA(idx)) {
    cli::cli_abort("Unknown team{?s}: {.val {unique(teams[is.na(idx)])}}.")
  }
  out <- unname(tbl[[column]][idx])
  if (length(teams) == 1L) {
    return(stats::setNames(out, teams))
  }
  out
}

#' Get conferences for one or more teams
#'
#' @inheritParams .getTeamColumn
#' @returns (`character`) Conference name for each input team.
#' @keywords internal
.getTeamConferences <- function(
  teams,
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  .getTeamColumn(teams, "Conference", league, teamColours)
}

#' Get divisions for one or more teams
#'
#' @inheritParams .getTeamColumn
#' @returns (`character`) Division name for each input team.
#' @keywords internal
.getTeamDivisions <- function(
  teams,
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  .getTeamColumn(teams, "Division", league, teamColours)
}

#' Match a key column to a value column within one league
#'
#' @param x (`character`) Keys to look up.
#' @param key,value (`character(1)`) Column names of `tbl`.
#' @param tbl (`data.frame`) League-filtered (or, for `league = NULL`,
#'   unfiltered) team table.
#' @returns (`character`) `value` per `x`, `NA` when unmatched.
#' @noRd
.match_team_key <- function(x, key, value, tbl) {
  if (anyDuplicated(tbl[[key]][tbl[[key]] %in% x]) > 0L) {
    dup <- unique(tbl[[key]][duplicated(tbl[[key]]) & tbl[[key]] %in% x])
    cli::cli_abort(
      "{.val {dup}} is ambiguous across leagues; supply {.arg league}."
    )
  }
  unname(tbl[[value]][match(x, tbl[[key]])])
}

#' Convert long team names to short codes
#'
#' @inheritParams .getTeamColumn
#' @param league (`character(1)`) `"NHL"` or `"PWHL"`; `NULL` searches both.
#' @returns (`character`) Team short code for each input team, `NA` if unknown.
#' @keywords internal
.getShortTeam <- function(
  teams,
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  if (!identical(.team_league(league, teamColours), "PWHL")) {
    teams <- .clean_names(teams)
  }
  .match_team_key(
    teams,
    "Team",
    "ShortCode",
    .league_table(league, teamColours)
  )
}

#' Convert short team codes to long names
#'
#' @details `ShortCode` collides across leagues (BOS, DET, MIN, MTL, OTT, SEA,
#'   TOR, VAN), so the table is filtered by `league` before matching.
#'
#' @inheritParams .getShortTeam
#' @param teams (`character`) Team short codes.
#' @returns (`character`) Long-form team name for each input code, `NA` if
#'   unknown.
#' @keywords internal
.getLongTeam <- function(
  teams,
  league = "NHL",
  teamColours = HockeyModel::teamColours
) {
  if (!identical(.team_league(league, teamColours), "PWHL")) {
    teams <- .clean_names(teams)
  }
  .match_team_key(
    teams,
    "ShortCode",
    "Team",
    .league_table(league, teamColours)
  )
}

#' Normalise a single-league argument for team lookups
#'
#' @param league (`character(1)` or `NULL`) `NULL` means "no league filter".
#' @param teamColours (`data.frame`) A table already filtered to one league
#'   pins that league, so callers passing one needn't repeat it.
#' @returns `NULL` or an uppercase league name.
#' @noRd
.team_league <- function(league, teamColours = NULL) {
  if (!is.null(teamColours) && "League" %in% names(teamColours)) {
    present <- unique(teamColours$League)
    if (length(present) == 1L) {
      return(present)
    }
  }
  if (is.null(league)) {
    return(NULL)
  }
  league <- .assert_league(league)
  if (league == "BOTH") {
    cli::cli_abort("{.arg league} must be a single league for team lookups.")
  }
  league
}

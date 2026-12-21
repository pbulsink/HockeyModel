# League vocabulary and resolution helpers shared by the whole package.
#
# This file is the single source of truth for what a `league` argument may
# contain and how a league selector fans out.  Everything else validates
# through `.assert_league()` / `.resolve_leagues()` instead of hand-rolling
# comparisons, so invalid values fail loudly at the argument instead of
# silently rendering the NHL table.

#' Known league names
#'
#' @returns (`character(2)`) `c("NHL", "PWHL")`.
#' @keywords internal
.league_names <- function() {
  c("NHL", "PWHL")
}

#' Assert that `league` is one of the known leagues
#'
#' Accepts `character(1)`, case-insensitive (`"pwhl"` is fine), and `"both"`,
#' which graphics functions use as "render per-league tables in one call".
#'
#' @param league (`character(1)`) Value to validate.
#' @returns (`character(1)`) The uppercased league name.
#' @keywords internal
.assert_league <- function(league) {
  if (!is.character(league) || length(league) != 1L || is.na(league)) {
    cli::cli_abort(
      "{.arg league} must be one of {.or {.val NHL}, {.val PWHL}, {.val both}}."
    )
  }
  league <- toupper(league)
  if (!(league %in% c(.league_names(), "BOTH"))) {
    cli::cli_abort(
      "{.arg league} must be one of {.or {.val NHL}, {.val PWHL}, {.val both}}, not {.val {league}}."
    )
  }
  league
}

#' Resolve a league selector to one or more leagues
#'
#' @param league (`character(1)` or `NULL`) Requested league selector. `NULL`,
#'   `NA`, and `"both"` expand to both leagues (or, with `active_only = TRUE`,
#'   to whichever leagues are currently active).
#' @param active_only (`logical(1)`) When `TRUE` and `league` is `NULL` or `NA`,
#'   only leagues that currently have games on (regular season or playoffs)
#'   are returned, via [.active_frontend_leagues()]. Workflow entry points use
#'   this; date-query functions like [inRegularSeason()] do not.
#' @returns (`character`) Normalised league names.
#' @keywords internal
.resolve_leagues <- function(league = NULL, active_only = FALSE) {
  if (is.null(league) || (length(league) == 1 && is.na(league))) {
    # Default selection only touches leagues that currently have games on.
    return(if (active_only) .active_leagues() else .league_names())
  }

  if (!is.character(league) || length(league) != 1) {
    cli::cli_abort(
      "{.arg league} must be NULL, NA, {.val both}, {.val nhl}, or {.val pwhl}."
    )
  }

  league <- toupper(league)
  if (league == "BOTH") {
    return(.league_names())
  }

  if (league %in% .league_names()) {
    return(league)
  }

  cli::cli_abort(
    "{.arg league} must be NULL, NA, {.val both}, {.val nhl}, or {.val pwhl}."
  )
}

#' Simplify multi-league results
#'
#' @param result (`list`) Per-league result list.
#' @param leagues (`character`) Normalised league names from
#'   `.resolve_leagues()`.
#' @returns Either a single-league result or the original named list.
#' @keywords internal
.simplify_league_result <- function(result, leagues) {
  if (length(leagues) == 1) {
    return(result[[tolower(leagues)]])
  }

  result
}

#' Select a league-specific value
#'
#' @param x (`any`) Candidate input value.
#' @param league (`character(1)`) Normalised league name.
#' @param use_default (`logical(1)`) Whether the caller omitted the argument and
#'   should therefore use the league-specific default.
#' @param default (`any`) Fallback value used when `x` is `NULL`.
#' @returns A league-specific value.
#' @keywords internal
.value_for_league <- function(
  x,
  league,
  use_default = FALSE,
  default = NULL
) {
  if (isTRUE(use_default) || is.null(x)) {
    return(default)
  }

  if (is.list(x) && !is.data.frame(x) && !is.null(names(x))) {
    league_name <- tolower(league)
    if (league_name %in% names(x)) {
      return(x[[league_name]])
    }

    upper_names <- toupper(names(x))
    if (league %in% upper_names) {
      return(x[[which(upper_names == league)[1]]])
    }
  }

  x
}

#' Resolve leagues with games on
#'
#' @description Used when a caller omits `league` (`NULL` or `NA`). A league is
#'   considered active while it has games on — regular season or playoffs — so
#'   the NHL stays active through its June playoffs and the PWHL through its
#'   spring cup. Leagues in their off-season are skipped, and an error is
#'   raised when neither league is active.
#' @returns (`character`) Active league names, in NHL/PWHL order.
#' @keywords internal
.active_leagues <- function() {
  l <- character(0)

  if (!isTRUE(.in_off_season_nhl())) {
    l <- c(l, "NHL")
  }

  if (!isTRUE(.in_off_season_pwhl())) {
    l <- c(l, "PWHL")
  }

  if (length(l) == 0L) {
    cli::cli_abort(
      "Neither NHL nor PWHL are active now; to force a league you must specify one or both explicitly."
    )
  }

  l
}

#' Resolve requested front-end leagues
#'
#' @description Thin alias of [.resolve_leagues()] kept for the front-end
#'   workflow; new code should call `.resolve_leagues()` directly.
#' @inheritParams .resolve_leagues
#' @returns (`character`) Normalised league names.
#' @keywords internal
.resolve_frontend_leagues <- function(league = NULL, active_only = FALSE) {
  .resolve_leagues(league = league, active_only = active_only)
}

#' Resolve active front-end leagues for default league selection
#'
#' @description Thin alias of [.active_leagues()].
#' @returns (`character`) Active league names, in NHL/PWHL order.
#' @keywords internal
.active_frontend_leagues <- function() {
  .active_leagues()
}

#' Simplify multi-league front-end results
#'
#' @description Thin alias of [.simplify_league_result()].
#' @inheritParams .simplify_league_result
#' @returns Either a single-league result or the original named list.
#' @keywords internal
.simplify_frontend_result <- function(result, leagues) {
  .simplify_league_result(result = result, leagues = leagues)
}

#' Select a league-specific front-end value
#'
#' @description Thin alias of [.value_for_league()].
#' @inheritParams .value_for_league
#' @returns A league-specific value.
#' @keywords internal
.frontend_value_for_league <- function(
  x,
  league,
  use_default = FALSE,
  default = NULL
) {
  .value_for_league(
    x = x,
    league = league,
    use_default = use_default,
    default = default
  )
}

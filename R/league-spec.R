# The single answer to "what differs between the leagues".
#
# Everything a function needs that is league-specific is read from here instead
# of being re-derived from an `if (league == "PWHL")` branch at each call site.
# The values themselves live in `constants.R` and the package data objects; this
# file only says *which* value belongs to *which* league.
#
# Two views are exposed:
#
#   * `.league_spec(league)` — the whole descriptor, for callers that have
#     already resolved a single league.
#   * `.league_data(league, column)` — one element, evaluated lazily, so a
#     function's default can stay league-neutral while still following `league`.

#' The league descriptor
#'
#' @param league (`character(1)`) `"NHL"` (default) or `"PWHL"`, case-insensitive.
#' @returns (`list`) A named list with elements `name`, `schedule`, `scores`,
#'   `params`, `weights`, `b2b`, `ot_split`, `points`, `prepare`,
#'   `team_colours`, and `data_objects`.
#' @keywords internal
.league_spec <- function(league = "NHL") {
  league <- .assert_league(league)
  if (league == "BOTH") {
    cli::cli_abort("{.arg league} must be a single league, not {.val BOTH}.")
  }

  if (league == "NHL") {
    return(list(
      name = "NHL",
      schedule = "schedule",
      scores = "scores",
      params = .dc_param_names("m", "rho", "beta", "eta", "k"),
      weights = list(xi = DC_XI_NHL, upsilon = DC_UPSILON_NHL, nu = DC_NU_NHL),
      b2b = list(home = B2B_HOME, away = B2B_AWAY),
      ot_split = .ot_split(),
      points = .points_map(2L, 2L, 2L, 1L),
      prepare = NULL,
      team_colours = "NHL",
      data_objects = c(
        schedule = "schedule",
        scores = "scores",
        m = "m",
        rho = "rho",
        beta = "beta",
        eta = "eta",
        k = "k"
      )
    ))
  }

  # PWHL reuses the league-independent b2b and OT-split values (Q1, #42).
  list(
    name = "PWHL",
    schedule = "pwhlSchedule",
    scores = "pwhlScores",
    params = .dc_param_names(
      "pwhl_m",
      "pwhl_rho",
      "pwhl_beta",
      "pwhl_eta",
      "pwhl_k"
    ),
    weights = list(
      xi = DC_XI_PWHL,
      upsilon = DC_UPSILON_PWHL,
      nu = DC_NU_PWHL
    ),
    b2b = list(home = B2B_HOME, away = B2B_AWAY),
    ot_split = .ot_split(),
    # Not linear in the Result code: a regulation win is worth more than an
    # overtime or shootout win.
    points = .points_map(3L, 2L, 2L, 1L),
    prepare = .pwhl_add_result,
    team_colours = "PWHL",
    data_objects = c(
      schedule = "pwhlSchedule",
      scores = "pwhlScores",
      m = "pwhl_m",
      rho = "pwhl_rho",
      beta = "pwhl_beta",
      eta = "pwhl_eta",
      k = "pwhl_k"
    )
  )
}

#' One league-specific object, evaluated lazily
#'
#' @details Data frames and parameter lists are stored as the *names* of their
#'   package data objects, so reading one is deferred to the call: a caller that
#'   passes no `league` still gets that league's default. Character elements
#'   (the `params` entry) resolve to the named object; lists are returned as-is.
#'
#' @param league (`character(1)`) `"NHL"` or `"PWHL"`.
#' @param column (`character(1)`) Element of the league descriptor, e.g.
#'   `"schedule"`, `"scores"`, or `"params"`.
#' @returns The object, resolved from the league's package data where applicable.
#' @keywords internal
.league_data <- function(league = "NHL", column) {
  object <- .league_spec(league)[[column]]
  if (identical(column, "params")) {
    return(.dc_params(league))
  }
  if (is.character(object) && length(object) == 1L) {
    return(.get(object))
  }
  object
}

#' The OT/SO split of a drawn game
#'
#' @description Share of a game decided in overtime that goes to a shootout.
#'   Both leagues use the same value, so it is league-independent (Q1, #42) —
#'   but the literal appears at five sites, so they read it from here.
#' @returns (`list`) `ot` and `so`, summing to 1.
#' @keywords internal
.ot_split <- function() {
  list(ot = 0.6858606, so = 0.3141394)
}

#' League standings points by result outcome
#'
#' @param W,OTW,SOW,OTL (`integer(1)`) Points for a regulation win, an
#'   overtime/shootout win, and an overtime/shootout loss. A regulation loss is
#'   always worth 0.
#' @returns (`list`) `home` and `away` maps keyed by the `Result` code.
#' @keywords internal
.points_map <- function(W, OTW, SOW, OTL) {
  # Result codes: 1 = regulation win, 0.75 = OT/SO win, 0 = loss, mirrored.
  list(
    home = c(
      "1" = W,
      "0.75" = OTW,
      "0.6" = SOW,
      "0.4" = OTL,
      "0.25" = OTL,
      "0" = 0L
    ),
    away = c(
      "1" = 0L,
      "0.75" = OTW,
      "0.6" = SOW,
      "0.4" = OTL,
      "0.25" = OTL,
      "0" = W
    )
  )
}

#' Dixon-Coles parameter object names for a league
#'
#' @description The descriptor stores the five DC data objects as *names*, so
#'   reading them is deferred to the call. [.league_data()] resolves a
#'   character element; `.parse_dc_params()` resolves all five at once.
#'
#' @param m,rho,beta,eta,k (`character(1)`) Names of the five data objects.
#' @returns (`list`) Named list of character(1) object names.
#' @keywords internal
.dc_param_names <- function(m, rho, beta, eta, k) {
  stats::setNames(
    list(m = m, rho = rho, beta = beta, eta = eta, k = k),
    c("m", "rho", "beta", "eta", "k")
  )
}

#' Resolve a league's Dixon-Coles parameter list from the descriptor
#'
#' @description Reads the `params` element (object names) and evaluates each
#'   name against the package namespace. `m` is a fitted model object rather
#'   than a scalar, so only `rho`, `beta`, `eta`, and `k` are guaranteed
#'   numeric; callers that need a scalar DC list use `.parse_dc_params()`.
#'
#' @param league (`character(1)`) `"NHL"` or `"PWHL"`, case-insensitive.
#' @returns (`list`) Named list with `m`, `rho`, `beta`, `eta`, and `k`.
#' @keywords internal
.dc_params <- function(league = "NHL") {
  # `.league_spec()` takes exactly "NHL"/"PWHL", so normalise here to keep
  # the case-insensitivity this function promises.
  names <- .league_spec(toupper(league))$params
  # The five data objects are lazy data (`LazyData: true`), not namespace
  # bindings, so `get()` walks past the package into stats/base and finds,
  # e.g., `stats::beta`. `::` resolves them correctly; `.get()` keeps the
  # name-to-object mapping in one place.
  values <- lapply(names, function(name) .get(name))
  stats::setNames(values, names(names))
}

#' Resolve a package data object by name
#'
#' @description Lazy data objects are not namespace bindings, so they must be
#'   read through `::` rather than `get()`. `::` requires a literal name, so
#'   the mapping lives here.
#'
#' @param name (`character(1)`) One of `"m"`, `"rho"`, `"beta"`, `"eta"`,
#'   `"k"`, `"pwhl_m"`, `"pwhl_rho"`, `"pwhl_beta"`, `"pwhl_eta"`,
#'   `"pwhl_k"`, `"schedule"`, `"scores"`, `"pwhlSchedule"`, `"pwhlScores"`.
#' @returns The data object.
#' @keywords internal
.get <- function(name) {
  switch(
    name,
    m = HockeyModel::m,
    rho = HockeyModel::rho,
    beta = HockeyModel::beta,
    eta = HockeyModel::eta,
    k = HockeyModel::k,
    pwhl_m = HockeyModel::pwhl_m,
    pwhl_rho = HockeyModel::pwhl_rho,
    pwhl_beta = HockeyModel::pwhl_beta,
    pwhl_eta = HockeyModel::pwhl_eta,
    pwhl_k = HockeyModel::pwhl_k,
    schedule = HockeyModel::schedule,
    scores = HockeyModel::scores,
    pwhlSchedule = HockeyModel::pwhlSchedule,
    pwhlScores = HockeyModel::pwhlScores,
    teamColours = HockeyModel::teamColours,
    cli::cli_abort("Unknown data object {.val {name}}.")
  )
}

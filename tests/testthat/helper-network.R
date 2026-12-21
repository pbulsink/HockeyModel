url_is_reachable <- function(url) {
  req <- httr2::request(url) |>
    httr2::req_timeout(seconds = 0.5) |>
    httr2::req_error(is_error = function(resp) FALSE)
  resp <- try(httr2::req_perform(req), silent = TRUE)
  !inherits(resp, "try-error")
}

skip_if_hockey_apis_unavailable <- function(
  urls = c(
    "https://api.nhle.com",
    "https://api-web.nhle.com",
    "https://data.naturalstattrick.com"
  )
) {
  if (!all(vapply(urls, url_is_reachable, logical(1)))) {
    testthat::skip(
      "NHL/Natural Stat Trick APIs are unavailable in this environment"
    )
  }
}

# Guard against real social-media posts during the test suite: `atrrr::post()`
# talks to Bluesky and can trigger an interactive login prompt on a developer
# machine. Tests that exercise posting intentionally must mock it with
# `local_mocked_bindings(post = ..., .package = "atrrr")` (see
# test-frontend-social.R); anything reaching this fallback is a leak.
setup({
  local_mocked_bindings(
    post = function(...) {
      stop(
        "atrrr::post() was called without a test mock; ",
        "mock it with local_mocked_bindings(post = ..., .package = 'atrrr')."
      )
    },
    .package = "atrrr",
    .env = globalenv()
  )
})

# #87: clear the session-level NHL seasons cache so tests of the fallback and
# caching behaviour start from a clean state regardless of test order. The
# cache is an environment in the package namespace (the enclosing env of
# .fetch_nhl_seasons), stable across load_all / installed builds.
clear_nhl_seasons_cache <- function() {
  ns_env <- environment(HockeyModel:::.fetch_nhl_seasons)
  rlang::env_unbind(get("nhl_seasons_cache", envir = ns_env), "data")
}

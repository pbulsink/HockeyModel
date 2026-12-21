# Data work. Includes updates of data (daily)

## Datasets Documentation ##

#' Historical NHL and WHA scores.
#'
#' A dataset containing historical NHL and WHA scores.
#'
#' @format A data frame with  variables:
#' \describe{
#'   \item{Date}{Date of the game}
#'   \item{AwayTeam}{Name of visiting team}
#'   \item{AwayGoals}{Number of goals for the visiting team}
#'   \item{HomeTeam}{Name of the home team}
#'   \item{HomeGoals}{Number of goals for the home team}
#'   \item{OTStatus}{The OT status of the game (none, OT, SO, 2OT, 3OT, ...)}
#'   \item{GameID}{Unique GameID for each game}
#'   \item{GameType}{Game Type for each game}
#'   \item{GameStatus}{Game Status - 'Final'}
#'   \item{Result}{A numerically coded result for Hoome Team. Win=1, OTWin = 0.75, SOWin = 0.6, Tie = 0.5, SOLoss = 0.4, OTLoss = 0.25, Loss = 0}
#'   \item{HomexG}{Home Team's xG}
#'   \item{AwayxG}{Away Team's xG}
#'   \item{AwayCF}{Advanced Stats Properties}
#'   \item{AwayCFpk}{Advanced Stats Properties}
#'   \item{AwayCFpp}{Advanced Stats Properties}
#'   \item{AwayG}{Advanced Stats Properties}
#'   \item{AwayGpk}{Advanced Stats Properties}
#'   \item{AwayGpp}{Advanced Stats Properties}
#'   \item{AwayxGpk}{Advanced Stats Properties}
#'   \item{AwayxGpp}{Advanced Stats Properties}
#'   \item{HomeCF}{Advanced Stats Properties}
#'   \item{HomeCFpk}{Advanced Stats Properties}
#'   \item{HomeCFpp}{Advanced Stats Properties}
#'   \item{HomeG}{Advanced Stats Properties}
#'   \item{HomeGpk}{Advanced Stats Properties}
#'   \item{HomeGpp}{Advanced Stats Properties}
#'   \item{HomexGpk}{Advanced Stats Properties}
#'   \item{HomexGpp}{Advanced Stats Properties}
#' }
#' @source \url{http://www.hockey-reference.com/}
"scores"

#' Schedule for current season.
#'
#' A dataframe with the schedule (no scores included) for current season.
#'
#' @format A data frame with  variables:
#' \describe{
#'   \item{Date}{Date of the game played/to be played}
#'   \item{AwayTeam}{Name of the visiting team}
#'   \item{HomeTeam}{Name of the home team}
#'   \item{GameID}{Unique GameID for each game}
#'   \item{GameStatus}{Game Status}
#'   \item{GameType}{Game Type for each game}
#' }
#' @source \url{http://www.hockey-reference.com/}
"schedule"

#' Dixon Coles' `m`
#'
#' Model fit for each team's attack and defend strength, as well as home ice advantage.
#'
#' @format a glm model fit
"m"

#' Dixon-Coles low-score correction parameter \eqn{\rho}
#'
#' The Dixon-Coles low-score correction (\eqn{\rho}) accounts for the fact that
#' low-scoring scorelines (0-0, 1-0, 0-1, 1-1) are more common than a plain
#' bivariate Poisson would predict.  A *negative* \eqn{\rho} suppresses the
#' 0-0 cell and inflates the 1-1 tie cell, while the 1-0 and 0-1 cells are
#' lifted.  It is fitted with [getRho()] and applied to the score matrix in
#' [.prob_matrix()].  Typical NHL values are around \eqn{-0.25}.
#'
#' @format a single numeric value, usually around \eqn{-0.25}
"rho"

#' Weibull shape parameter \eqn{\beta}
#'
#' The shape (\eqn{\beta}) of the Weibull distribution used for the
#' HockeyModel *diagonal (tie) enhancement*: [.prob_matrix()] inflates each
#' tied cell \eqn{(x,x)} by \eqn{k \cdot \text{Weibull}(x;\beta,\eta)} before
#' renormalising, so the *shape* of the diagonal mass matches the observed
#' distribution of tied scorelines (0-0, 1-1, 2-2, ...).  Fitted with
#' [.fit_weibull_params()] / [getWeibullParams()].  Typical values are around
#' 2.
#'
#' @format a single numeric value, usually around 2
"beta"

#' Weibull scale parameter \eqn{\eta}
#'
#' The scale (\eqn{\eta}) of the Weibull distribution for the diagonal
#' (tie) enhancement.  Together with the shape \eqn{\beta} (see [beta]) it
#' controls how the diagonal mass is distributed across tied scorelines.  Fitted
#' with [.fit_weibull_params()] / [getWeibullParams()].  Typical values are
#' around 3.
#'
#' @format a single numeric value, usually around 3
"eta"

#' Weibull multiplier \eqn{k}
#'
#' The overall scale (\eqn{k}) applied to the Weibull diagonal-enhancement
#' multiplier in [.prob_matrix()] (\eqn{k \cdot \text{Weibull}(x;\beta,\eta)}).
#' It sets the *strength* of the tie boost relative to the raw bivariate
#' Poisson diagonal.  Fitted with [.fit_weibull_params()] / [getWeibullParams()].
#' Typical values are around 5 or 6.
#'
#' @format a single numeric value, usually around 5 or 6
"k"


#' Team Colours
#'
#' Team metadata for the NHL and PWHL in one table. Non-current NHL franchises
#' (blank `Division` and `Conference`) are kept deliberately so historical
#' work can still be graphed; use `.league_teams()` for the current teams.
#' `ShortCode` is not unique across leagues (e.g. `BOS`), so filter by
#' `League` before matching on it.
#'
#' @format A data frame with variables:
#' \describe{
#'   \item{League}{`"NHL"` or `"PWHL"`}
#'   \item{Team}{Full team name}
#'   \item{Hex}{Primary colour hex code}
#'   \item{AltHex}{Secondary colour hex code}
#'   \item{Hashtag}{Official social media hashtag}
#'   \item{ShortCode}{Team abbreviation}
#'   \item{Division}{League division (`"PWHL"` for all PWHL teams)}
#'   \item{Conference}{League conference (`"PWHL"` for all PWHL teams)}
#'   \item{Logo}{Path to the team logo (`NA` for PWHL teams)}
#'   \item{PWHLID}{Integer HockeyTech team ID (`NA` for NHL teams)}
#' }
"teamColours"


#' PWHL Schedule
#'
#' Schedule for the current PWHL season (no scores included).
#'
#' @format A data frame with variables:
#' \describe{
#'   \item{Date}{Date the game is/was played}
#'   \item{HomeTeam}{Name of the home team}
#'   \item{AwayTeam}{Name of the visiting team}
#'   \item{GameID}{Unique PWHL game ID}
#'   \item{GameType}{`"R"` for regular season, `"P"` for playoff}
#'   \item{GameStatus}{`"Scheduled"` or `"Final"`}
#' }
#' @source \url{https://www.thepwhl.com/}
"pwhlSchedule"


#' PWHL Scores
#'
#' Historical PWHL game scores.
#'
#' @format A data frame with variables:
#' \describe{
#'   \item{Date}{Date the game was played}
#'   \item{HomeTeam}{Name of the home team}
#'   \item{AwayTeam}{Name of the visiting team}
#'   \item{GameID}{Unique PWHL game ID}
#'   \item{HomeGoals}{Goals scored by the home team}
#'   \item{AwayGoals}{Goals scored by the away team}
#'   \item{OTStatus}{Overtime status: `""` (regulation), `"OT"`, or `"SO"`}
#'   \item{GameType}{`"R"` for regular season, `"P"` for playoff}
#'   \item{GameStatus}{`"Final"`}
#' }
#' @source \url{https://www.thepwhl.com/}
"pwhlScores"


#' PWHL Dixon-Coles model `m`
#'
#' Fitted GLM capturing each PWHL team's attack and defence strength plus home
#' ice advantage. Populated by [.update_dc_pwhl()].
#'
#' @format a glm model fit, or `NULL` when not yet fitted
"pwhl_m"


#' PWHL Dixon-Coles `rho`
#'
#' Low-score correction parameter for the PWHL model. Populated by
#' [.update_dc_pwhl()].
#'
#' @format a single numeric value, or `NULL` when not yet fitted
"pwhl_rho"


#' PWHL `beta`
#'
#' Weibull shape parameter for PWHL tie-game enhancement. Populated by
#' [.update_dc_pwhl()].
#'
#' @format a single numeric value, or `NULL` when not yet fitted
"pwhl_beta"


#' PWHL `eta`
#'
#' Weibull scale parameter for PWHL tie-game enhancement. Populated by
#' [.update_dc_pwhl()].
#'
#' @format a single numeric value, or `NULL` when not yet fitted
"pwhl_eta"


#' PWHL `k`
#'
#' Weibull multiplier for PWHL tie-game enhancement. Populated by
#' [.update_dc_pwhl()].
#'
#' @format a single numeric value, or `NULL` when not yet fitted
"pwhl_k"


#' Summary Results (Testing)
#' A snapshot of season simulation results from 2026-11-10, used as a stable
#' testing fixture for `simulatePlayoffs()` and related functions. Not for
#' regular use.
#'
#' @format a data frame
"summary_results_testing"

#' Example Predictions
#' A example 'predictions' compiled for each team's change in predictions over the 2020-2021 season (Contains predictions from 2021-01-12 to 2021-05-08)
#'
#' @format a tibble
"example_predictions"

#' Example Raw Predictions
#' A example 'raw predictions' compiled for testing purposes
#'
#' @format a tibble
"example_raw_predictions"

#' Rebuild `teamColours` package data from the source CSVs
#'
#' @details Reads the NHL and PWHL CSVs in `data-raw/logos/` and stacks them
#'   into one table with a `League` column.
#'
#' @returns `NULL` (invisibly). Writes updated data when `usethis` is
#'   available.
#' @keywords internal
.build_team_colours <- function() {
  cols <- c(
    "League",
    "Team",
    "Hex",
    "AltHex",
    "Hashtag",
    "ShortCode",
    "Division",
    "Conference",
    "Logo",
    "PWHLID"
  )
  nhl <- utils::read.csv(
    "./data-raw/logos/team_colours.csv",
    stringsAsFactors = FALSE
  )
  nhl$League <- "NHL"
  nhl$Logo <- file.path(
    "./data-raw",
    "logos",
    paste0(tolower(gsub(" ", "_", nhl$Team)), ".png")
  )
  nhl$PWHLID <- NA_integer_
  pwhl <- utils::read.csv(
    "./data-raw/logos/pwhl_team_colours.csv",
    stringsAsFactors = FALSE
  )
  pwhl$League <- "PWHL"
  pwhl$Logo <- NA_character_
  teamColours <- rbind(nhl[cols], pwhl[cols])
  if (requireNamespace("usethis", quietly = TRUE)) {
    usethis::use_data(teamColours, overwrite = TRUE)
  } else {
    warning(
      "Can't write teamColours to file, usethis package must be installed."
    )
  }
  invisible(NULL)
}

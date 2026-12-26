# Dixon-Coles model fitting: parameter estimation (m, rho, weibull), weighting, and helpers

#' Fit the Dixon-Coles attack/defence model (`m`)
#'
#' @description Fits the base Dixon-Coles (1997) model to historical scores.
#'   Home and away goals are modelled as independent Poisson counts in a single
#'   weighted GLM:
#'   \deqn{\text{Goals} \sim \text{Poisson}(\exp(\alpha_{\text{team}} +
#'   \beta_{\text{opponent}} + \gamma \cdot \text{Home})).}
#'   Each coefficient is a log-rate, so a team's expected goals against a given
#'   opponent on a given side of the ice is
#'   \eqn{\exp(\alpha + \beta + \gamma \cdot \text{Home})}.
#'
#'   Every historical match is weighted by [.DCweights()] so that recent games
#'   (and, when `nu != 0`, recent seasons) dominate the fit; the model is
#'   restricted to roughly the last 11 years of data, beyond which it grows
#'   without improving.
#'
#'   This is the first of the five Dixon-Coles parameters — it supplies the
#'   expected-goals `lambda` (home) and `mu` (away) that [getRho()],
#'   [getWeibullParams()], and [DCPredict()] build on.
#'
#' @param scores (`data.frame`) Historical game scores containing `Date`,
#'   `GameID`, `HomeTeam`, `AwayTeam`, `HomeGoals`, and `AwayGoals`.  Defaults
#'   to [HockeyModel::scores].
#' @param currentDate (`Date`) Reference date used to compute time-decay
#'   weights (more recent games are weighted more heavily).  Defaults to
#'   [Sys.Date()].
#' @param xi (`double(1)`) Logistic slope for within-season time decay.
#'   Defaults to [DC_XI_NHL].
#' @param upsilon (`double(1)`) Logistic midpoint (days) for within-season time
#'   decay.  Defaults to [DC_UPSILON_NHL].
#' @param nu (`double(1)`) Cross-season discounting exponent.  `0` (the default
#'   [DC_NU_NHL]) disables cross-season discounting.  Pass `DC_NU_PWHL` (or a
#'   custom value) to discount older seasons for leagues with high year-to-year
#'   roster volatility.
#'
#' @returns (`glm`) A fitted Poisson GLM (`m`) holding the per-team attack
#'   (`Team*`), defence (`Opponent*`), and home-ice (`Home`) log-rate
#'   coefficients, plus the weighted game matrix in `m$data`.
#' @keywords internal
#'
#' @examples \dontrun{
#'   # Refit the model as of a specific date
#'   m <- getM(currentDate = as.Date("2024-02-01"))
#' }
getM <- function(
  scores = HockeyModel::scores,
  currentDate = Sys.Date(),
  xi = DC_XI_NHL,
  upsilon = DC_UPSILON_NHL,
  nu = DC_NU_NHL
) {
  # stopifnot(is.Date(currentDate))
  currentDate <- as.Date(currentDate)

  scores <- scores[scores$Date >= (currentDate - 4000), ] # auto-trim to ~11 years of data, past then the model doesn't get better, just bigger

  # Fit on regulation-time scores: the Dixon-Coles low-score correction (rho)
  # is only estimable when tied games exist, and final (OT/SO) scores have none
  # (#103). The OT/SO decider goal is removed so tied games re-enter the fit.
  if ("Result" %in% names(scores)) {
    scores <- .regulation_scores(scores)
  }

  # Derive per-season start dates when cross-season discounting is active
  season_start_dates <- if (nu != 0) {
    .derive_season_starts(scores$Date)
  } else {
    NULL
  }

  weights <- .DCweights(
    dates = scores$Date,
    currentDate = currentDate,
    xi = xi,
    upsilon = upsilon,
    nu = nu,
    season_start_dates = season_start_dates
  )

  df.indep <- data.frame(
    Date = c(scores$Date, scores$Date),
    GameID = c(scores$GameID, scores$GameID),
    Weight = c(weights, weights),
    Team = as.factor(c(
      as.character(scores$HomeTeam),
      as.character(scores$AwayTeam)
    )),
    Opponent = as.factor(c(
      as.character(scores$AwayTeam),
      as.character(scores$HomeTeam)
    )),
    Goals = c(scores$HomeGoals, scores$AwayGoals),
    Home = c(rep(1, nrow(scores)), rep(0, nrow(scores)))
  )
  # df.indep <- df.indep[df.indep$Weight > 1e-8,]
  # Using a (+0) to remove intercept and give a value for each team instead of assuming 'Anaheim Ducks' = 0 (reference)
  m <- stats::glm(
    Goals ~ Team + Opponent + Home + 0,
    data = df.indep,
    weights = df.indep$Weight,
    family = stats::poisson(link = log),
    start = rep(0.01, length(unique(df.indep$Team)) * 2),
    model = FALSE
  )
  m <- .cleanModel(m) # reduce M size
  return(m)
}

#' Estimate the Dixon-Coles low-score parameter (`rho`)
#'
#' @description Dixon-Coles (1997) showed that the two teams' goal counts are
#'   not independent in low-scoring games: in a tight game each team is slightly
#'   more likely to be the one to score first, which inflates the frequency of
#'   0-0, 1-0, 0-1, and 1-1 results relative to independent Poissons.
#'
#'   `rho` captures that dependence through the scaling factor [tau()], applied
#'   to those four low-score cells only:
#'   \deqn{\tau(0,0) = 1 - \lambda\mu\rho,\quad
#'   \tau(0,1) = 1 + \lambda\rho,\quad
#'   \tau(1,0) = 1 + \mu\rho,\quad \tau(1,1) = 1 - \rho.}
#'
#'   `rho` is estimated by maximising the full Dixon-Coles log-likelihood
#'   ([.DCRhoLogLik()]) with [stats::optim()] (Brent, bounded to `[-0.5, 0.5]`).
#'   Negative `rho` is typical for hockey (observed values around `-0.17` to
#'   `-0.28`), meaning low-scoring games occur more often than the independent
#'   model predicts.
#'
#' @param m (`glm` or `NULL`) The model from [getM()].  If `NULL`, it is fit
#'   internally via [getM()].
#' @param scores (`data.frame`) Historical scores used to evaluate the
#'   likelihood.  Defaults to [HockeyModel::scores].
#'
#' @returns (`double(1)`) The estimated `rho`.  Typically in `[−0.5, 0]`.
#' @keywords internal
#'
#' @examples \dontrun{
#'   m <- getM()
#'   rho <- getRho(m = m)
#' }
getRho <- function(m = HockeyModel::m, scores = HockeyModel::scores) {
  if (is.null(m)) {
    m <- getM(scores)
  }
  scores <- scores[scores$GameID %in% unique(m$data$GameID), ]
  # Evaluate against regulation-time scores to match getM()'s fit: rho's
  # low-score cells (0-0, 1-1) only exist in regulation, and on final scores
  # the likelihood is monotone in rho and pins it to the boundary (#103).
  if ("Result" %in% names(scores)) {
    scores <- .regulation_scores(scores)
  }
  expected <- stats::fitted(m)
  home.expected <- as.vector(expected[seq_len(nrow(scores))])
  away.expected <- as.vector(expected[(nrow(scores) + 1):(nrow(scores) * 2)])
  weights <- m$data$Weight[seq_len(nrow(scores))]

  # .DCRhoLogLik() contracts `lambda` as the HOME expected-goals rate (it
  # scores dpois(y1 = HomeGoals, lambda)), so home and away expectations must
  # go in under those names (#69).
  .DCoptimRhoFn.fast <- function(par) {
    -.DCRhoLogLik(
      y1 = scores$HomeGoals,
      y2 = scores$AwayGoals,
      lambda = home.expected,
      mu = away.expected,
      rho = par,
      weights = weights
    )
  }

  res <- stats::optim(
    par = 0,
    fn = .DCoptimRhoFn.fast,
    method = "Brent",
    lower = -0.5,
    upper = 0.5
  )

  if (res$convergence != 0) {
    warning(
      "Rho estimation did not converge. Parameter estimates are unreliable."
    )
  }

  return(res$par)

  # of course, res$par is rho. Ranges from -0.2779 for last decade, -0.175 for 20152016 or 0.09 fo the whole league's history
}

#' Fit the Weibull tie-enhancement parameters (`beta`, `eta`, `k`)
#'
#' @description A standard Dixon-Coles model treats a tied final score (0-0,
#'   1-1, ...) as a regulation draw.  Hockey resolves ties in extra time, so the
#'   teams are incentivised to play to a draw instead of risking a loss when tied late.
#'   Thus the raw diagonal of the score matrix under-represents tied games.  This
#'   function fits a Weibull *diagonal enhancement* that rescales every tied
#'   cell \eqn{(x,x)} of the probability matrix by
#'   \deqn{w_x = \text{Weibull}(x;\, \text{shape}=\beta,\, \text{scale}=\eta) \cdot k,}
#'   so the diagonal mass grows toward the empirical tie rate.  The off-diagonal
#'   (win/loss) mass is then renormalised against the inflated diagonal (see
#'   [.prob_matrix()]), which is why the final result is independent of the
#'   absolute scale of `k` — only the relative Weibull shape across `x` matters.
#'
#'   The three parameters are fit by least-squares ([stats::optim()]) so the
#'   Weibull curve matches the observed ratio of tied games (by the lower
#'   scoring total, shifted up by one so that `x = 0` maps to a 0-0 tie) to
#'   non-tied games scoring that total:
#'   \deqn{\min_{\beta,\,\eta,\,k}\ \sum_{x} \big(R_x - \text{Weibull}(x;\beta,\eta)\cdot k\big)^2,}
#'   where \eqn{R_x} is the doubled tied-to-scoring ratio for goal total
#'   \eqn{x}.
#'
#'   This is the third and final Dixon-Coles parameter set — with `m`
#'   ([getM()]) and `rho` ([getRho()]) it fully describes the prediction model
#'   used by [DCPredict()] and [dcSample()].
#'
#' @param m (`glm` or `NULL`) The model from [getM()].  If `NULL`, it is fit
#'   internally.
#' @param rho (`double(1)` or `NULL`) The parameter from [getRho()].  If
#'   `NULL`, it is estimated internally.
#' @param scores (`data.frame`) Historical scores containing `GameID`,
#'   `Result`, `HomeGoals`, and `AwayGoals`.  Defaults to [HockeyModel::scores].
#'
#' @returns (`list`) A named list with elements `beta` (shape), `eta` (scale),
#'   and `k` (diagonal multiplier).
#' @keywords internal
#'
#' @examples \dontrun{
#'   m <- getM()
#'   rho <- getRho(m = m)
#'   wp <- getWeibullParams(m = m, rho = rho)
#' }
getWeibullParams <- function(
  m = HockeyModel::m,
  rho = HockeyModel::rho,
  scores = HockeyModel::scores
) {
  if (is.null(m)) {
    m <- getM(scores)
  }
  if (is.null(rho)) {
    rho <- getRho(m = m, scores = scores)
  }

  # Have to grab the 'low score' of each tie game, then add one for modelling purposes (Weibull @ x=0 is 0)
  scores <- scores |>
    dplyr::filter(.data$GameID %in% unique(m$data$GameID)) |>
    # Match getM()/getRho()'s regulation-time basis: the tie diagonal is built
    # from regulation-tied games, so the final-score OT/SO decider is removed
    # before the tie low-score is reconstructed (#103).
    {
      \(x) if ("Result" %in% names(x)) .regulation_scores(x) else x
    }() |>
    dplyr::mutate(
      "weight" = m$data$Weight[seq_len(dplyr::n())],
      "mu" = stats::fitted(m)[seq_len(dplyr::n())],
      "lambda" = stats::fitted(m)[(dplyr::n() + 1):(dplyr::n() * 2)]
    ) |>
    dplyr::mutate(
      "Goals" = dplyr::case_when(
        .data$Result == 0.25 ~ .data$HomeGoals + 1,
        .data$Result == 0.4 ~ .data$HomeGoals + 1,
        .data$Result == 0.5 ~ .data$HomeGoals + 1,
        .data$Result == 0.6 ~ .data$AwayGoals + 1,
        .data$Result == 0.75 ~ .data$AwayGoals + 1,
        TRUE ~ NA_real_
      )
    )
  .DCoptimTheta.fast <- function(par) {
    beta <- par[1]
    eta <- par[2]
    k <- par[3]
    #message("beta: ", beta, ", eta: ", eta, ", k: ", k)
    # This gets multiplied by two because each tie game has 2 teams getting x goals, whereas non-tie games where either team get x goals get pulled in.
    goalratios <- purrr::map_dbl(
      1:max(scores$Goals, na.rm = TRUE),
      function(x) {
        (nrow(scores[scores$Goals == x & !is.na(scores$Goals), ]) /
          nrow(scores[!is.na(scores$Goals), ])) /
          (nrow(scores[
            (scores$HomeGoals == x | scores$AwayGoals == x) &
              is.na(scores$Goals),
          ]) /
            nrow(scores[is.na(scores$Goals), ]))
      }
    ) *
      2
    weibulldist <- stats::dweibull(
      1:max(scores$Goals, na.rm = TRUE),
      shape = beta,
      scale = eta
    ) *
      k
    return(sum((goalratios - weibulldist)^2))
  }

  # Bounds: shape/scale must stay non-negative (Weibull domain), but the
  # 1e-6 lower floor + upper cap added in f558a41d flattened the gradient and
  # pinned beta/eta to the corner. Restoring the open bounds lets L-BFGS-B
  # reach the interior least-squares minimum (#103).
  # But negative range for beta / eta crashed PWHL fits, so .Machine$double.eps
  # is the next logical limit.
  #
  # The objective is a sum of squares over only a handful of goal totals
  # (x = 1..6 for PWHL) whose empirical ratios span ~0.2 to ~2, so the surface
  # is tiny and badly scaled. L-BFGS-B's numerical gradient across the
  # shape>=0 boundary then drives beta -> 0 (the collapse #103 warned about)
  # even though a far better interior minimum exists. Try several starts and
  # keep the best; if L-BFGS-B still lands on the boundary, fall back to
  # Nelder-Mead, which handles the small kinked surface far better.
  starts <- list(c(3, 1, 6), c(1, 2, 0.05), c(2, 3, 1), c(4, 4, 4))
  fits <- lapply(starts, function(st) {
    tryCatch(
      stats::optim(
        par = st,
        fn = .DCoptimTheta.fast,
        lower = c(.Machine$double.eps, .Machine$double.eps, -Inf),
        method = "L-BFGS-B"
      ),
      error = function(e) NULL
    )
  })
  fits <- fits[!vapply(fits, is.null, logical(1))]
  # A fit without a recorded objective value (e.g. a mocked optim) can't be
  # ranked; treat it as infinitely bad so it is only used as a last resort.
  fit_values <- vapply(
    fits,
    function(f) if (is.null(f$value) || length(f$value) == 0) Inf else f$value,
    numeric(1)
  )
  res <- fits[[which.min(fit_values)]]

  if (res$par[1] < 0.1 || res$par[2] < 0.1) {
    nm <- tryCatch(
      stats::optim(
        par = c(3, 1, 6),
        fn = .DCoptimTheta.fast,
        method = "Nelder-Mead"
      ),
      error = function(e) NULL
    )
    # Nelder-Mead is unbounded; only accept it if it stays in the Weibull
    # domain (beta, eta > 0) and genuinely improves the fit. A missing value
    # (e.g. a mocked optim) can't be compared, so don't accept it then.
    if (
      !is.null(nm) &&
        isTRUE(nm$par[1] > 0) &&
        isTRUE(nm$par[2] > 0) &&
        !is.null(nm$value) &&
        isTRUE(nm$value < res$value)
    ) {
      res <- nm
    }
  }

  # A fit pinned to the Weibull domain boundary (beta/eta ~ 0) makes every
  # dweibull diagonal weight ~ 0, so .prob_matrix() silently discards the tie
  # mass and simulations lose wins/points league-wide. Warn loudly instead of
  # returning a degenerate fit that poisons downstream predictions (#103).
  if (res$par[1] < 0.1 || res$par[2] < 0.1) {
    cli::cli_warn(c(
      "Weibull tie-enhancement fit collapsed to the parameter boundary.",
      "x" = "beta = {round(res$par[1], 4)}, eta = {round(res$par[2], 4)}.",
      "i" = "Check that {.arg scores} contains regulation-time ties (see {.fn .regulation_scores}) before trusting predictions."
    ))
  }

  return(list("beta" = res$par[1], "eta" = res$par[2], "k" = res$par[3]))
}

#' Reconstruct regulation-time scores from final scores
#'
#' @description NHL `scores` record the *final* (OT/SO-decided) score, in which
#'   a tie is impossible.  The Dixon-Coles low-score parameter `rho` is only
#'   estimable from regulation-time scores, where tied games (0-0, 1-1, ...)
#'   exist; on final scores the likelihood is monotone in `rho` and pins it to
#'   its boundary (#103).  This helper subtracts the extra time winner's goal
#'   so that OT/SO games become regulation ties:
#'
#'   * `Result` 0.25 / 0.4 (away OT/SO win): the away team scored the decider,
#'     so `AwayGoals - 1`, leaving a regulation tie.
#'   * `Result` 0.6 / 0.75 (home OT/SO win): the home team scored the decider,
#'     so `HomeGoals - 1`, leaving a regulation tie.
#'   * Regulation-decided games (`Result` 0, 0.5, 1) are unchanged.
#'
#' @param scores (`data.frame`) Historical scores with `HomeGoals`,
#'   `AwayGoals`, and `Result`.
#'
#' @returns (`data.frame`) `scores` with `HomeGoals`/`AwayGoals` adjusted to
#'   regulation time.
#' @keywords internal
.regulation_scores <- function(scores) {
  ot_home <- scores$Result %in% c(0.6, 0.75)
  ot_away <- scores$Result %in% c(0.25, 0.4)
  scores$HomeGoals[ot_home] <- scores$HomeGoals[ot_home] - 1L
  scores$AwayGoals[ot_away] <- scores$AwayGoals[ot_away] - 1L
  scores
}

#' Compute one Dixon-Coles low-score adjustment factor
#'
#' @description Returns the Dixon-Coles \eqn{\tau(x,y)} scaling factor for a
#'   single score pair.  It adjusts the four low-score cells of the score
#'   matrix for the dependence between the two teams' counts in tight games,
#'   and is `1` (no adjustment) for every other score.
#'   \deqn{\tau(0,0)=1-\lambda\mu\rho,\ \tau(0,1)=1+\lambda\rho,\ \tau(1,0)=1+\mu\rho,\ \tau(1,1)=1-\rho.}
#'
#' @param xx (`integer(1)`) Home goals.
#' @param yy (`integer(1)`) Away goals.
#' @param lambda (`double(1)`) Home expected goals.
#' @param mu (`double(1)`) Away expected goals.
#' @param rho (`double(1)`) Low-score dependence parameter (see [getRho()]).
#' @returns (`double(1)`) Tau scaling factor for one score pair.
#' @keywords internal
.tau_singular <- function(xx, yy, lambda, mu, rho) {
  if (xx == 0 && yy == 0) {
    return(1 - (lambda * mu * rho))
  } else if (xx == 0 && yy == 1) {
    return(1 + (lambda * rho))
  } else if (xx == 1 && yy == 0) {
    return(1 + (mu * rho))
  } else if (xx == 1 && yy == 1) {
    return(1 - rho)
  } else {
    return(1)
  }
}

#' Dixon-Coles low-score adjustment factor (`tau`)
#'
#' @description Vectorised version of [.tau_singular()].  Returns the
#'   Dixon-Coles \eqn{\tau(x,y)} factor for each (score, expected-goals) pair,
#'   adjusting the four low-score cells of the score matrix for the dependence
#'   between the two teams' goal counts in tight games (see [getRho()]).
#'   Scores outside the \eqn{(0,1)} block are unadjusted (`1`).
#'
#' @param xx (`integer` or `double`) Home goal count(s) to adjust.
#' @param yy (`integer` or `double`) Away goal count(s) to adjust.
#' @param lambda (`double`) Home expected goal(s).
#' @param mu (`double`) Away expected goal(s).
#' @param rho (`double(1)`) Low-score dependence parameter.
#'
#' @returns (`double`) A vector of \eqn{\tau} factors, one per input element.
#' @keywords internal
#'
#' @examples \dontrun{
#'   # Adjust the four low-score cells of a 2 x 2 matrix
#'   tau(c(0, 0, 1, 1), c(0, 1, 0, 1), lambda = 2.5, mu = 2.4, rho = -0.2)
#' }
tau <- Vectorize(.tau_singular, c("xx", "yy", "lambda", "mu"))

#' Compute sigmoid time-decay weights for historical matches
#'
#' @description Computes per-game weights as the product of two components:
#'
#'   1. **Sigmoid within-season decay** — games closer to `currentDate` receive
#'      higher weight.  Controlled by `xi` (slope) and `upsilon` (midpoint in
#'      days).
#'
#'   2. **Cross-season multiplier** *(optional)* — each game's weight is
#'      multiplied by `1 / (1 + s^nu)`, where `s` is the number of complete
#'      seasons between the game and the current season (s = 0 for the current
#'      season, 1 for the previous season, etc.).  Larger `nu` discounts older
#'      seasons more aggressively.  Set `nu = 0` (the default) to disable this
#'      component.
#'
#' @param dates (`Date`) Match dates.
#' @param currentDate (`Date`) Reference date for weighting.
#' @param xi (`double(1)`) Logistic slope (within-season decay speed).
#' @param upsilon (`double(1)`) Logistic midpoint (days). Weights are ≈0.5 at
#'   this age.
#' @param nu (`double(1)`) Cross-season exponent.  `nu = 0` (default) disables
#'   cross-season discounting.  Larger values discount older seasons more
#'   aggressively; PWHL uses `nu = 1` ([DC_NU_PWHL]) to reflect its high
#'   year-to-year roster volatility.
#' @param season_start_dates (`Date` or `NULL`) A sorted vector of season start
#'   dates used to determine which season each game belongs to.  Required when
#'   `nu != 0`; if `NULL` and `nu != 0` an error is raised.  Obtain from
#'   [.derive_season_starts()].
#'
#' @returns (`double`) Weight per input date in `[0, 1]`.
#' @keywords internal
.DCweights <- function(
  dates,
  currentDate = Sys.Date(),
  xi = DC_XI_NHL,
  upsilon = DC_UPSILON_NHL,
  nu = DC_NU_NHL,
  season_start_dates = NULL
) {
  datediffs <- dates - as.Date(currentDate)
  datediffs <- as.numeric(datediffs * -1)
  # Component 1: sigmoid within-season decay
  w <- 1 - 1 / (1 + exp(-xi * (datediffs - upsilon)))
  w[datediffs <= 0] <- 0 # Future dates should have zero weights

  # Component 2: cross-season multiplier (skipped when nu == 0)
  if (nu != 0) {
    if (is.null(season_start_dates) || length(season_start_dates) == 0) {
      cli::cli_abort(
        "{.arg season_start_dates} must be supplied when {.arg nu} != 0."
      )
    }
    sorted_starts <- as.numeric(sort(as.Date(season_start_dates)))
    # Index of the season containing currentDate (1-based)
    current_idx <- findInterval(as.numeric(as.Date(currentDate)), sorted_starts)
    # Index of the season containing each game date
    game_idx <- findInterval(as.numeric(as.Date(dates)), sorted_starts)
    # s = how many seasons back; clamped to >= 0
    s <- pmax(current_idx - game_idx, 0L)
    w <- w * (1 / (1 + s^nu))
  }

  return(w)
}

#' Evaluate Dixon-Coles log-likelihood for a rho value
#'
#' @param y1 (`integer`) Home goals.
#' @param y2 (`integer`) Away goals.
#' @param lambda (`double`) Home expected goals.
#' @param mu (`double`) Away expected goals.
#' @param rho (`double(1)`) Dependence parameter.
#' @param weights (`double` or `NULL`) Optional per-match weights.
#' @returns (`double(1)`) Summed (optionally weighted) log-likelihood.
#' @keywords internal
.DCRhoLogLik <- function(y1, y2, lambda, mu, rho = 0, weights = NULL) {
  # At rho = 0 the two counts are independent Poissons. Contract (matching
  # roxygen): y1/home goals go against `lambda`, y2/away goals against `mu`.
  # tau can cross zero at extreme rho (e.g. tau(0,0) = 1 - lambda*mu*rho), so
  # clamp to a positive floor before log() to keep the likelihood well-defined
  # and warning-free across the whole optimizer search space.
  t <- pmax(tau(y1, y2, lambda, mu, rho), .Machine$double.xmin)
  loglik <- log(t) + log(stats::dpois(y1, lambda)) + log(stats::dpois(y2, mu))
  if (is.null(weights)) {
    return(sum(loglik, na.rm = TRUE))
  } else {
    return(sum(loglik * weights, na.rm = TRUE))
  }
}

#' Derive season start dates from a vector of game dates
#'
#' @description Groups game dates by "season year" — the calendar year of the
#'   season's end — and returns the first game date in each season.  Games
#'   played in or after `season_month_cutoff` (default August) are assigned to
#'   the **following** season year (e.g. a game in October 2024 belongs to the
#'   2024-25 season, season year 2025).
#'
#' @param dates (`Date`) Vector of game dates.
#' @param season_month_cutoff (`integer(1)`) Month number (inclusive) from
#'   which a new season is considered to begin.  Games in this month or later
#'   are assigned to the next calendar year.  Default `8L` (August).
#'
#' @returns A sorted `Date` vector with one entry per season, each being the
#'   first game date of that season.
#' @keywords internal
.derive_season_starts <- function(dates, season_month_cutoff = 8L) {
  dates <- as.Date(dates)
  year <- as.integer(format(dates, "%Y"))
  month <- as.integer(format(dates, "%m"))
  # Games in or after the cutoff month start a new season (season year = year+1)
  season_year <- ifelse(month >= season_month_cutoff, year + 1L, year)
  # First game date per season year (unname to drop tapply's season-year names)
  starts <- tapply(as.numeric(dates), season_year, min)
  sort(as.Date(unname(starts), origin = "1970-01-01"))
}

#' Normalize nested Dixon-Coles parameter lists
#'
#' @description Unwraps `params` nested under a `params` element and fills any
#'   missing member from the league's package-level defaults. `league` selects
#'   those defaults: `"NHL"` reads `m`/`rho`/`beta`/`eta`/`k`, `"PWHL"` reads
#'   the `pwhl_*` objects (issue #42).
#'
#' @param params (`list` or `NULL`) Candidate parameters, optionally nested
#'   under a `params` element.
#' @param defaults (`list` or `NULL`) Default values for `m`, `rho`, `beta`,
#'   `eta`, and `k`. When `NULL`, the given league's package-level defaults
#'   are used.
#' @param league (`character(1)`) `"NHL"` (default) or `"PWHL"`,
#'   case-insensitive. Only consulted when `defaults` is `NULL`.
#' @returns (`list`) Named list containing `m`, `rho`, `beta`, `eta`, and `k`.
#' @keywords internal
.parse_dc_params <- function(params = NULL, defaults = NULL, league = "NHL") {
  while ("params" %in% names(params)) {
    params <- params$params
  }

  if (is.null(defaults)) {
    defaults <- .dc_params(league)
  }

  list(
    m = if ("m" %in% names(params)) params$m else defaults$m,
    rho = if ("rho" %in% names(params)) params$rho else defaults$rho,
    beta = if ("beta" %in% names(params)) params$beta else defaults$beta,
    eta = if ("eta" %in% names(params)) params$eta else defaults$eta,
    k = if ("k" %in% names(params)) params$k else defaults$k
  )
}

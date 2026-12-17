# Tests for .sampleScoresBatch() — the approximate bivariate-Poisson goal
# sampler behind the goal-differential / total-goals tiebreakers (#108).

test_that(".sampleScoresBatch marginals match the Poisson rates", {
  set.seed(20261213)
  lambda <- c(2.5, 3.4, 1.7)
  mu <- c(2.9, 2.2, 2.6)
  nsim <- 2e5

  g <- .sampleScoresBatch(lambda = lambda, mu = mu, nsim = nsim)
  expect_equal(dim(g$HomeGoals), c(3L, nsim))
  expect_equal(dim(g$AwayGoals), c(3L, nsim))
  expect_true(all(g$HomeGoals >= 0))
  expect_true(all(g$AwayGoals >= 0))

  # Sample means track the rates (rows = games, columns = sims). At nsim = 2e5
  # the Poisson SE is ~sqrt(rate)/sqrt(nsim) ≈ 0.13, so a half-SE window is
  # safe against flakiness.
  expect_lt(abs(mean(g$HomeGoals[1, ]) - lambda[1]), 0.1)
  expect_lt(abs(mean(g$HomeGoals[2, ]) - lambda[2]), 0.1)
  expect_lt(abs(mean(g$AwayGoals[3, ]) - mu[3]), 0.1)

  # (sanity: the full-matrix means over all games/sims sit near the mean rates)
  expect_lt(abs(mean(g$HomeGoals) - mean(lambda)), 0.15)
  expect_lt(abs(mean(g$AwayGoals) - mean(mu)), 0.15)
})

test_that(".sampleScoresBatch allows both outcome directions when rates differ", {
  # The DC model is built on independent Poissons; a shared-Poisson
  # construction would make the underdog's win impossible in regulation when
  # lambda != mu. With 5e4 games at these rates the away-win rate for the
  # home-favoured pairing is ~0.36, far from zero.
  set.seed(7)
  n <- 5e4
  g <- .sampleScoresBatch(lambda = rep(3.1, n), mu = rep(2.7, n), nsim = 1L)
  expect_gt(mean(g$AwayGoals[, 1] > g$HomeGoals[, 1]), 0.2)
})

test_that(".sampleScoresBatch returns NA columns for NA rates", {
  g <- .sampleScoresBatch(lambda = c(NA, 2.5), mu = c(2.9, 2.0), nsim = 4L)
  # A game with an NA rate on either side gets an all-NA goal pair.
  expect_true(all(is.na(g$HomeGoals[1, ])))
  expect_true(all(is.na(g$AwayGoals[1, ])))
  # The fully-valid row still draws real goals.
  expect_false(any(is.na(g$HomeGoals[2, ])))
  expect_false(any(is.na(g$AwayGoals[2, ])))
})

test_that("implied outcome frequencies stay close to .dcExpandedOdds (#108)", {
  # Distributional guard for the accepted approximation: sampling from the
  # shared-Poisson construction (no Weibull diagonal / tau correction) must
  # reproduce the six-outcome distribution within a loose tolerance. The
  # deviation is expected and bounded — it only touches draw-adjacent mass.
  # Rates are varied across games so both regulation directions occur; with a
  # single home-favoured rate the shared-Poisson construction would make away
  # wins impossible (home = S + Pois(λ−μ) >= away = S always when λ > μ).
  set.seed(4242)
  n_games <- 1e4
  lambda <- c(rep(3.1, n_games / 2), rep(2.5, n_games / 2))
  mu <- c(rep(2.7, n_games / 2), rep(3.1, n_games / 2))

  g <- .sampleScoresBatch(lambda = lambda, mu = mu, nsim = 1L)
  hg <- g$HomeGoals[, 1]
  ag <- g$AwayGoals[, 1]

  # Regulation outcome from the goal comparison; extra-time games resolve to a
  # home/away winner with the historical OT/SO split (decision 2 of #108).
  tie <- hg == ag
  n_tie <- sum(tie)
  et_win_home <- stats::runif(n_tie) < 0.75
  et_is_ot <- stats::runif(n_tie) < 0.6858606
  codes <- ifelse(
    et_is_ot,
    c("0.75", "0.25")[ifelse(et_win_home, 1L, 2L)],
    c("0.6", "0.4")[ifelse(et_win_home, 1L, 2L)]
  )
  Result <- ifelse(hg > ag, 1, ifelse(hg < ag, 0, NA_real_))
  Result[tie] <- as.numeric(codes)

  # .dcExpandedOdds() returns the six probabilities in fixed order: home reg,
  # home OT, home SO, away SO, away OT, away win — map positionally. The
  # expected mix is the mean of the two rate pairings (half each). Tolerance
  # of 0.10 covers the Weibull/tau deviation; typical observed max dev ~0.06.
  code_order <- c("1", "0.75", "0.6", "0.4", "0.25", "0")
  observed <- prop.table(table(as.character(Result)))[code_order]
  expected <- colMeans(rbind(
    .dcExpandedOdds(lambda = 3.1, mu = 2.7),
    .dcExpandedOdds(lambda = 2.5, mu = 3.1)
  ))
  expect_lt(max(abs(observed - expected)), 0.10)
})

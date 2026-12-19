# Tests for lookahead clinching scenarios (issue #120).
#
# The search returns *sound* scenarios: every outcome combination it lists
# really clinches the team, verified here by re-running the exact 0-day
# qualification check on each returned scenario. The negative side is
# conservative (a team left "cannot clinch" may still be able to), so the
# tests pin the sound direction and the trivial presolve answers rather
# than completeness.

fx <- function() {
  readRDS(testthat::test_path("fixtures", "clinch-2021-22-season.rds"))
}

# A 2022-04-10 snapshot of the 2021-22 season: the window is the seven
# games played that day.
snap <- function(cut = as.Date("2022-04-10")) {
  full <- fx()
  list(
    played = full[full$Date < cut, ],
    fut = full[full$Date >= cut, ],
    cut = cut
  )
}

# A window and its game table, shared by the tests below.
window_of <- function(s, lookahead = 1L) {
  prefix <- HockeyModel:::.clinch_season_prefix(s$cut)
  remaining <- HockeyModel:::.add_postponed_to_schedule_end(
    HockeyModel:::.clinch_filter_season(s$fut, prefix)
  )
  HockeyModel:::.clinch_lookahead_window(remaining, s$cut, lookahead)
}

# Does a scenario really clinch team k? Goes through the production point and
# ranking path rather than re-deriving it, so the test cannot drift away from
# the code it is checking. The scenario's canonical outcome rank (0-5) is
# mapped back to the point class (0-2) the search evaluates.
verifies_clinch <- function(st, k, win, scen) {
  fixed <- HockeyModel:::.clinch_la_rank_class(scen$HomeMin)
  names(fixed) <- NULL
  HockeyModel:::.clinch_la_clinches(st, k, cbind(win, fixed = fixed))
}

# The teams the presolve resolves trivially, so the tree-side assertions can
# focus on the teams that actually reach it.
status_of <- function(st) {
  vapply(
    seq_len(st$nt),
    function(i) HockeyModel:::.clinch_team_status(st, i),
    character(1)
  )
}

test_that("scenario sets verify under the exact 0-day check", {
  s <- snap()
  st <- HockeyModel:::.clinch_build_state(s$played, s$fut, s$cut)
  win <- window_of(s)
  res <- clinchLookahead(scores = s$played, schedule = s$fut, as_of = s$cut)

  expect_identical(res$Team, st$teams)
  checked <- 0L
  for (k in seq_along(res$Team)) {
    for (scen in res$ClinchScenarios[[k]]) {
      if (nrow(scen) == 0L) {
        next
      }
      checked <- checked + 1L
      expect_true(
        verifies_clinch(st, k, win, scen),
        info = paste("scenario for", res$Team[k], "does not clinch")
      )
    }
  }
  # The 2022-04-10 window resolves most teams; a silent all-empty result
  # would pass the loop above vacuously.
  expect_gt(checked, 0L)
})

test_that("scenario sets are always a list of scenario data frames", {
  # Regression: the "cannot clinch" branch used to return a bare zero-row
  # data frame, so `length()` reported the column count (8) instead of one
  # scenario and consumers had to special-case it.
  s <- snap()
  res <- clinchLookahead(scores = s$played, schedule = s$fut, as_of = s$cut)
  for (cell in res$ClinchScenarios) {
    expect_type(cell, "list")
    expect_gte(length(cell), 1L)
    for (scen in cell) {
      expect_s3_class(scen, "data.frame")
    }
  }
})

test_that("clinched and eliminated teams get the trivial answers", {
  s <- snap()
  st <- HockeyModel:::.clinch_build_state(s$played, s$fut, s$cut)
  status <- status_of(st)
  res <- clinchLookahead(scores = s$played, schedule = s$fut, as_of = s$cut)
  ng <- nrow(window_of(s))

  for (i in seq_along(status)) {
    scen <- res$ClinchScenarios[[i]]
    if (status[i] == "Eliminated") {
      # Exactly one (empty) scenario set: nothing clinches.
      expect_length(scen, 1L)
      expect_identical(nrow(scen[[1]]), 0L)
    } else if (status[i] == "Clinched") {
      # One all-free scenario over the window's games.
      expect_length(scen, 1L)
      expect_identical(nrow(scen[[1]]), ng)
      expect_true(all(is.na(scen[[1]]$HomeMin)))
    }
  }
  # Both trivial branches must actually be exercised by this snapshot.
  expect_true(any(status == "Clinched"))
  expect_true(any(status == "Eliminated"))
})

test_that("an undecided team's scenarios are minimal and well-formed", {
  # A team the presolve leaves "In race" gets either nothing (it cannot
  # clinch) or scenario sets that really clinch it. An all-free scenario is
  # legitimate for such a team — it means the window's outcomes are
  # irrelevant — so only minimality is asserted, not that something is fixed.
  #
  # The 2022-04-10 cut resolves its contenders before the window matters
  # (every team that clinches, clinches regardless of the day's games), so
  # this uses 2022-04-05, where the tree must branch: at least one team's
  # scenarios fix a specific game outcome.
  s <- snap(as.Date("2022-04-05"))
  st <- HockeyModel:::.clinch_build_state(s$played, s$fut, s$cut)
  status <- status_of(st)
  win <- window_of(s)
  res <- clinchLookahead(scores = s$played, schedule = s$fut, as_of = s$cut)

  undecided <- which(status == "In race")
  expect_gt(length(undecided), 0L)

  searched <- 0L
  for (k in undecided) {
    scen <- res$ClinchScenarios[[k]]
    # A team still "In race" with no game in the window has nothing in the
    # window under its control, so it cannot be given a clinching scenario.
    plays <- win$HomeTeam == st$teams[k] | win$AwayTeam == st$teams[k]
    if (!any(plays)) {
      expect_identical(nrow(scen[[1]]), 0L)
      next
    }
    if (nrow(scen[[1]]) == 0L) {
      next
    }
    searched <- searched + 1L
    # Minimality: dropping any single decided game must break the clinch,
    # otherwise the scenario fixes games it does not need. A scenario with
    # nothing decided is trivially minimal.
    for (sc in scen) {
      dec <- which(!is.na(sc$HomeMin))
      for (j in dec) {
        stripped <- sc
        stripped$HomeMin[j] <- NA_integer_
        stripped$HomeMax[j] <- NA_integer_
        stripped$AwayMin[j] <- NA_integer_
        stripped$AwayMax[j] <- NA_integer_
        expect_false(
          verifies_clinch(st, k, win, stripped),
          info = paste(
            "scenario for",
            st$teams[k],
            "is not minimal:",
            "game",
            j,
            "is not needed"
          )
        )
      }
    }
  }
  # At least one undecided team must reach the search with a non-empty,
  # non-trivial answer, or these assertions prove nothing.
  non_trivial <- vapply(
    undecided,
    function(k) {
      sc <- res$ClinchScenarios[[k]][[1]]
      nrow(sc) > 0L && any(!is.na(sc$HomeMin))
    },
    logical(1)
  )
  expect_true(any(non_trivial))
  expect_gt(searched, 0L)
})

test_that("scenarios are deterministic and well-formed", {
  s <- snap()
  res <- clinchLookahead(scores = s$played, schedule = s$fut, as_of = s$cut)
  res2 <- clinchLookahead(scores = s$played, schedule = s$fut, as_of = s$cut)
  expect_identical(res, res2)

  for (scen in res$ClinchScenarios) {
    for (sc in scen) {
      if (nrow(sc) == 0L) {
        next
      }
      # Fixed games carry Min = Max; free games are NA.
      expect_identical(
        sc$HomeMin[!is.na(sc$HomeMin)],
        sc$HomeMax[!is.na(sc$HomeMax)]
      )
      expect_identical(
        sc$AwayMin[!is.na(sc$AwayMin)],
        sc$AwayMax[!is.na(sc$AwayMax)]
      )
      expect_true(all(sc$HomeMin[!is.na(sc$HomeMin)] %in% 0:5))
      # A fixed game's two sides must not both claim the win.
      fixed <- which(!is.na(sc$HomeMin))
      expect_true(all(sc$HomeMin[fixed] >= 3L | sc$AwayMin[fixed] >= 3L))
    }
  }
})

test_that("lookahead windows isolate the right games", {
  s <- snap()
  w1 <- window_of(s, 1L)
  expect_true(all(w1$Date >= s$cut))
  expect_true(all(w1$Date < s$cut + 1L))
  w3 <- window_of(s, 3L)
  expect_gte(nrow(w3), nrow(w1))
  expect_true(all(w3$Date < s$cut + 3L))
  expect_true(all(w3$Date >= s$cut))
})

test_that("a window with no scheduled games warns and returns empty sets", {
  full <- fx()
  # A day with no games scheduled: nothing to search, every team gets the
  # empty scenario set and a warning. A game-free day late in the season —
  # a final-day cut would resolve nothing here, because max(Date) *is* a
  # game day and the window comes back non-empty (regression: an earlier
  # version of this test used max(Date) and never warned).
  quiet_day <- as.Date("2022-04-30")
  expect_false(any(full$Date == quiet_day))
  expect_warning(
    res <- clinchLookahead(
      scores = full[full$Date < quiet_day, ],
      schedule = full[full$Date >= quiet_day, ],
      as_of = quiet_day
    ),
    "lookahead window"
  )
  expect_equal(nrow(res), 32L)
  for (cell in res$ClinchScenarios) {
    expect_length(cell, 1L)
    expect_identical(nrow(cell[[1]]), 0L)
  }
})

test_that("validation rejects bad inputs", {
  s <- snap()
  expect_error(clinchLookahead(as_of = s$cut, lookahead = 0), "lookahead")
  expect_error(clinchLookahead(as_of = s$cut, lookahead = -1), "lookahead")
  expect_error(clinchLookahead(as_of = "not a date"), "as_of")
})

test_that("an undecided game awards no points to either team", {
  # The search relies on this: a free game must leave both sides at their
  # played totals, or an all-free scenario would prove a clinch against a
  # field no real assignment produces.
  s <- snap()
  st <- HockeyModel:::.clinch_build_state(s$played, s$fut, s$cut)
  win <- window_of(s)
  p <- HockeyModel:::.clinch_la_points(st, cbind(win, fixed = NA_integer_))
  expect_identical(p$pts, st$pts)
  expect_identical(p$wins, st$wreg)
  expect_identical(p$row, st$row)
})

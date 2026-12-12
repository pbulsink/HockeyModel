test_that("dailySummary uses option-based graphic defaults for both leagues (#39)", {
  withr::local_options(
    list(
      HockeyModel.graphics.path = "/tmp/nhl-graphics",
      HockeyModel.prediction.path = "/tmp/prediction-root"
    )
  )

  observed <- new.env(parent = emptyenv())

  local_mocked_bindings(
    .active_frontend_leagues = function() c("NHL", "PWHL"),
    .daily_summary_nhl = function(graphic_dir, ...) {
      observed$nhl <- graphic_dir
      "nhl-summary"
    },
    .daily_summary_pwhl = function(graphic_dir, ...) {
      observed$pwhl <- graphic_dir
      "pwhl-summary"
    },
    .package = "HockeyModel"
  )

  expect_identical(
    dailySummary(),
    list(nhl = "nhl-summary", pwhl = "pwhl-summary")
  )
  expect_identical(observed$nhl, "/tmp/nhl-graphics")
  expect_identical(
    observed$pwhl,
    file.path("/tmp/prediction-root", "pwhl_graphics")
  )
})

test_that(".in_final_stretch_nhl() uses league-wide remaining fraction (#114)", {
  today <- as.Date("2026-03-01")
  make_schedule <- function(n_total, n_remaining) {
    dates <- c(
      seq(
        today - (n_total - n_remaining + 1),
        by = "day",
        length.out = max(n_total - n_remaining, 0L)
      ),
      seq(today + 1, by = "day", length.out = n_remaining)
    )
    data.frame(Date = as.Date(dates), GameType = rep("R", length(dates)))
  }

  # 5 of 200 remaining -> 2.5% <= 10% -> TRUE
  expect_true(.in_final_stretch_nhl(make_schedule(200, 5), today = today))
  # exactly at the boundary: 20 of 200 -> 10% <= 10% -> TRUE
  expect_true(.in_final_stretch_nhl(make_schedule(200, 20), today = today))
  # 40 of 200 remaining -> 20% > 10% -> FALSE
  expect_false(.in_final_stretch_nhl(make_schedule(200, 40), today = today))
  # no regular-season games -> cannot be in the final stretch
  expect_false(
    .in_final_stretch_nhl(
      data.frame(Date = Sys.Date(), GameType = "P"),
      today = today
    )
  )
})

test_that(".daily_summary_nhl() only posts series in the final stretch or when forced (#114)", {
  today <- Sys.Date()
  schedule_final <- data.frame(
    Date = c(
      seq(today - 195, by = "day", length.out = 195),
      seq(today + 1, by = "day", length.out = 5)
    ),
    GameType = rep("R", 200)
  )
  schedule_mid <- data.frame(
    Date = c(
      seq(today - 160, by = "day", length.out = 160),
      seq(today + 1, by = "day", length.out = 40)
    ),
    GameType = rep("R", 200)
  )
  ongoing_series <- data.frame(
    HomeTeam = "A",
    AwayTeam = "B",
    HomeWins = 0L,
    AwayWins = 0L,
    Status = "Ongoing"
  )

  run_summary <- function(schedule, force) {
    observed <- new.env(parent = emptyenv())
    local_mocked_bindings(
      inOffSeason = function(...) FALSE,
      updateModel = function(...) {
        list(schedule = schedule, scores = data.frame())
      },
      .parse_dc_params = function(...) list(),
      games_today = function(...) NULL,
      inRegularSeason = function(...) TRUE,
      inPlayoffs = function(...) FALSE,
      .valid_todays_predictions = function() FALSE,
      getAPISeries = function(...) ongoing_series,
      tweetSeries = function(graphic_dir, params, ...) {
        observed$series_called <- TRUE
        data.frame(
          description = "series odds",
          success = TRUE,
          error = NA_character_
        )
      },
      .package = "HockeyModel"
    )

    suppressWarnings(
      .daily_summary_nhl(
        graphic_dir = withr::local_tempdir(),
        delay = 0,
        force_playoff_posting = force
      )
    )
    isTRUE(observed$series_called)
  }

  # ongoing series + final stretch -> posts
  expect_true(run_summary(schedule_final, force = FALSE))
  # ongoing series + mid-season, not forced -> no post (the #114 fix)
  expect_false(run_summary(schedule_mid, force = FALSE))
  # ongoing series + mid-season, forced -> posts
  expect_true(run_summary(schedule_mid, force = TRUE))
})

test_that(".daily_summary_nhl() does not post without an ongoing series even when forced (#114)", {
  today <- Sys.Date()
  schedule_final <- data.frame(
    Date = c(
      seq(today - 195, by = "day", length.out = 195),
      seq(today + 1, by = "day", length.out = 5)
    ),
    GameType = rep("R", 200)
  )
  completed_series <- data.frame(
    HomeTeam = "A",
    AwayTeam = "B",
    HomeWins = 4L,
    AwayWins = 0L,
    Status = "Complete"
  )

  observed <- new.env(parent = emptyenv())
  local_mocked_bindings(
    inOffSeason = function(...) FALSE,
    updateModel = function(...) {
      list(schedule = schedule_final, scores = data.frame())
    },
    .parse_dc_params = function(...) list(),
    games_today = function(...) NULL,
    inRegularSeason = function(...) TRUE,
    inPlayoffs = function(...) FALSE,
    .valid_todays_predictions = function() FALSE,
    getAPISeries = function(...) completed_series,
    tweetSeries = function(graphic_dir, params, ...) {
      observed$series_called <- TRUE
      data.frame(description = "series odds", success = TRUE, error = NULL)
    },
    .package = "HockeyModel"
  )

  suppressWarnings(
    .daily_summary_nhl(
      graphic_dir = withr::local_tempdir(),
      delay = 0,
      force_playoff_posting = TRUE
    )
  )
  expect_false(isTRUE(observed$series_called))
})

test_that("dailySummary() forwards force_playoff_posting to the NHL workflow (#114)", {
  observed <- new.env(parent = emptyenv())
  withr::local_options(list(HockeyModel.graphics.path = "/tmp/nhl-graphics"))
  local_mocked_bindings(
    .active_frontend_leagues = function() "NHL",
    .daily_summary_nhl = function(
      graphic_dir,
      subdir,
      delay,
      force_playoff_posting
    ) {
      observed$force <- force_playoff_posting
      "nhl-summary"
    },
    .package = "HockeyModel"
  )

  expect_identical(dailySummary(force_playoff_posting = TRUE), "nhl-summary")
  expect_true(observed$force)
})

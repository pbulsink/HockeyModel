# Front-end daily summary: combined daily update/graphics/social workflow

#' Is the NHL regular season within its final stretch?
#'
#' @description Counts league-wide remaining regular-season games against total
#'   regular-season games in `schedule`, so the threshold is a fraction of all
#'   games rather than a per-team count. Used to gate playoff series posts,
#'   which are only meaningful once the season is nearly over (#114).
#'
#' @param schedule (`data.frame`) NHL schedule with `Date` and `GameType` columns.
#' @param cutoff (`numeric(1)`) Maximum fraction of regular-season games that may
#'   remain for the season to count as being in its final stretch.
#' @param today (`Date`) Reference date; games dated after it are remaining.
#' @returns (`logical(1)`).
#' @keywords internal
.in_final_stretch_nhl <- function(schedule, cutoff = 0.10, today = Sys.Date()) {
  for (col in c("Date", "GameType")) {
    if (!col %in% names(schedule)) {
      cli::cli_abort(
        "{.arg schedule} must contain a {.field {col}} column.",
        call = rlang::caller_env()
      )
    }
  }

  rs <- schedule[schedule$GameType == "R", , drop = FALSE]
  total_rs <- nrow(rs)
  if (total_rs == 0) {
    return(FALSE)
  }

  remaining_rs <- sum(rs$Date > today, na.rm = TRUE)
  remaining_rs / total_rs <= cutoff
}


#' Daily functions, rolled into one call
#'
#' @param graphic_dir Directory for graphic files
#' @param subdir subdirectory to `graphic_dir` for pace plots
#' @param delay delay between .tweet posts
#' @param force_playoff_posting When `TRUE`, post playoff series odds even when
#'   the regular season is not within its final stretch (see #114).
#' @returns (`data.frame`) A combined summary of every attempted social post
#'   across the run (see `.summarize_post_results()` in `frontend-social.R`),
#'   invisibly.
#' @keywords internal
.daily_summary_nhl <- function(
  graphic_dir = .default_nhl_graphics_dir(),
  subdir = "pace",
  delay = stats::runif(1, min = 2, max = 6) * 60,
  force_playoff_posting = FALSE
) {
  if (inOffSeason(league = "NHL")) {
    if (
      getSeasonStartDate() - Sys.Date() > 7 ||
        getSeasonStartDate() - Sys.Date() < 0
    ) {
      stop("Offseason")
    }
  }
  post_results <- list()
  modelparams <- updateModel(league = "NHL")
  sc <- modelparams$schedule
  params <- .parse_dc_params(params = modelparams)

  if (Sys.Date() > max(sc$Date)) {
    stop("No future games planned")
  }

  if (!dir.exists(graphic_dir)) {
    dir.create(graphic_dir, recursive = TRUE)
  }

  message("Creating graphics...")

  # generate plots; each step is guarded so one failure doesn't abort the run
  if (!is.null(games_today())) {
    today <- tryCatch(
      todayOddsPlot(
        params = params,
        schedule = modelparams$schedule,
        scores = modelparams$scores,
        league = "NHL"
      ),
      error = function(e) {
        cli::cli_warn("todayOddsPlot failed: {conditionMessage(e)}")
        NULL
      }
    )
    # save to files.
    if (!is.null(today)) {
      grDevices::png(
        filename = file.path(graphic_dir, "today_odds.png"),
        width = 11,
        height = 8.5,
        units = "in",
        res = 300
      )
      print(today)
      Sys.sleep(5)
      while (grDevices::dev.cur() != 1) {
        grDevices::dev.off()
      }
    }

    today_table <- tryCatch(
      daily_odds_table(
        params = params,
        schedule = modelparams$schedule
      ),
      error = function(e) {
        cli::cli_warn("daily_odds_table failed: {conditionMessage(e)}")
        NULL
      }
    )
    if (!is.null(today_table)) {
      save_gt_as_png(
        today_table,
        filename = file.path(graphic_dir, "today_odds_table.png")
      )
    }

    if (!is.null(today_table)) {
      post_results[[length(post_results) + 1]] <- .safe_post(
        "today's odds table",
        text = "Predicted odds table for today's #NHL games.",
        image = file.path(graphic_dir, "today_odds_table.png"),
        image_alt = paste0(
          "Odds table for Today's NHL games, for date ",
          Sys.Date(),
          "."
        )
      )
    }

    if (!is.null(today)) {
      post_results[[length(post_results) + 1]] <- .safe_post(
        "today's odds",
        text = "Predicted odds for today's #NHL games.",
        image = file.path(graphic_dir, "today_odds.png"),
        image_alt = paste0(
          "Odds graphic for Today's NHL games, for date ",
          Sys.Date(),
          "."
        )
      )
    }

    rating <- tryCatch(
      ratings(params$m, league = "NHL"),
      error = function(e) {
        cli::cli_warn("ratings failed: {conditionMessage(e)}")
        NULL
      }
    )
    # save to files.
    if (!is.null(rating)) {
      grDevices::png(
        filename = file.path(graphic_dir, "current_rating.png"),
        width = 11,
        height = 8.5,
        units = "in",
        res = 300
      )
      print(rating)
      Sys.sleep(5)
      while (grDevices::dev.cur() != 1) {
        grDevices::dev.off()
      }

      post_results[[length(post_results) + 1]] <- .safe_post(
        "current ratings",
        text = paste0("Current team ratings (as of ", Sys.Date(), ")."),
        image = file.path(graphic_dir, "current_rating.png"),
        image_alt = paste0("Current team rating graphic for ", Sys.Date(), ".")
      )
    }
  }

  # Season graphics and posts depend on today's simulation; skip them entirely
  # when the snapshot shows the league-wide instability from #68.
  valid_predictions <- inRegularSeason(league = "NHL") &&
    .valid_todays_predictions()
  if (inRegularSeason(league = "NHL") && !valid_predictions) {
    cli::cli_warn(
      "Today's NHL simulation is implausible (< 2.15 league-average points per game, #68); skipping season graphics and posts."
    )
  }

  if (valid_predictions) {
    tryCatch(
      updatePredictions(
        scores = modelparams$scores,
        schedule = modelparams$schedule,
        params = params,
        league = "NHL"
      ),
      error = function(e) {
        cli::cli_warn("updatePredictions failed: {conditionMessage(e)}")
      }
    )

    # Each plot is built and saved independently so one failure doesn't abort
    # the rest.
    season_plots <- list(
      playoff_odds = function() playoffOdds(league = "NHL"),
      president_odds = function() presidentOdds(league = "NHL"),
      point_predict = function() pointPredict(league = "NHL")
    )
    for (nm in names(season_plots)) {
      plt <- tryCatch(
        season_plots[[nm]](),
        error = function(e) {
          cli::cli_warn("{nm} plot failed: {conditionMessage(e)}")
          NULL
        }
      )
      if (is.null(plt)) {
        next
      }
      grDevices::png(
        filename = file.path(graphic_dir, paste0(nm, ".png")),
        width = 11,
        height = 8.5,
        units = "in",
        res = 300
      )
      print(plt)
      Sys.sleep(5)
      while (grDevices::dev.cur() != 1) {
        grDevices::dev.off()
      }
    }

    # Make Pace Plots
    tryCatch(
      plot_pace_by_team(
        graphic_dir = graphic_dir,
        subdir = subdir,
        scores = modelparams$scores
      ),
      error = function(e) {
        cli::cli_warn("plot_pace_by_team failed: {conditionMessage(e)}")
      }
    )
    tryCatch(
      plot_pace_by_division(
        graphic_dir = graphic_dir,
        subdir = subdir,
        scores = modelparams$scores
      ),
      error = function(e) {
        cli::cli_warn("plot_pace_by_division failed: {conditionMessage(e)}")
      }
    )
    tryCatch(
      plot_point_likelihood(graphic_dir = graphic_dir, subdir = subdir),
      error = function(e) {
        cli::cli_warn("plot_point_likelihood failed: {conditionMessage(e)}")
      }
    )
  }

  if (valid_predictions) {
    message("Posting Tweets...")
    post_results[[length(post_results) + 1]] <- .tweet(
      graphic_dir = graphic_dir,
      delay = delay
    )

    message("Delaying ", delay, " seconds to space tweets...")
    Sys.sleep(delay)
  }

  if (valid_predictions) {
    post_results[[length(post_results) + 1]] <- tweetPlayoffOdds(
      graphic_dir = graphic_dir,
      params = params
    )

    message("Delaying ", delay / 2, " seconds to space tweets...")
    Sys.sleep(delay / 2)

    # updatePredictions() above wrote today's snapshot, so the table reads it
    post_results[[length(post_results) + 1]] <- tweetSeasonFinish(
      graphic_dir = graphic_dir
    )

    message("Delaying ", delay / 2, " seconds to space tweets...")
    Sys.sleep(delay / 2)
  } else if (inPlayoffs(league = "NHL")) {
    message("Calculating Playoff Odds")
    post_results[[length(post_results) + 1]] <- tweetPlayoffOdds(
      graphic_dir = graphic_dir,
      trimcup = TRUE
    )
  }

  if (as.numeric(format(Sys.Date(), "%w")) == 1 && valid_predictions) {
    # On monday post pace plots
    post_results[[length(post_results) + 1]] <- tweetPace(
      delay = delay,
      graphic_dir = graphic_dir
    )
  }

  if (as.numeric(format(Sys.Date(), "%w")) == 0 && valid_predictions) {
    message("Tweeting Metrics")
    # On Sunday post metrics
    post_results[[length(post_results) + 1]] <- tweetMetrics()
  }

  if (as.numeric(format(Sys.Date(), "%w")) == 2 && valid_predictions) {
    message("Tweeting Likelihoods")
    # On Tuesday post expected points (likelihood)
    post_results[[length(post_results) + 1]] <- tweetLikelihoods(
      delay = delay,
      graphic_dir = graphic_dir
    )
  }

  series <- getAPISeries()
  ongoing_series <- !is.null(series) &&
    nrow(series[series$Status == "Ongoing", ]) > 0

  # The bracket API fills round-1 matchups with real team names early in the
  # season, so an ongoing series alone does not mean playoffs are near. Only
  # post once the regular season is within its final stretch, or when forced
  # (#114).
  if (ongoing_series && (force_playoff_posting || .in_final_stretch_nhl(sc))) {
    message("Tweeting Series")
    post_results[[length(post_results) + 1]] <- tweetSeries(
      graphic_dir = graphic_dir,
      params = params
    )
    Sys.sleep(delay)
  }

  post_summary <- dplyr::bind_rows(post_results)
  n_failed <- if (nrow(post_summary) == 0) 0 else sum(!post_summary$success)
  if (n_failed > 0) {
    cli::cli_warn(
      "{n_failed} of {nrow(post_summary)} social post{?s} failed during today's summary; see warnings above for details."
    )
  }

  invisible(post_summary)
}


#' Daily front-end summary
#'
#' Runs the daily front-end workflow for NHL, PWHL, or both leagues.
#'
#' @param graphic_dir (`character(1)`) Directory for graphic files. When
#'   omitted, NHL uses [getOption()] `HockeyModel.graphics.path` and PWHL uses
#'   `file.path(getOption("HockeyModel.prediction.path"), "pwhl_graphics")`.
#' @param subdir (`character(1)`) Subdirectory to `graphic_dir` for pace plots.
#' @param delay (`double(1)`) Delay between social-media posts in seconds.
#' @param force_playoff_posting (`logical(1)`) When `TRUE`, the NHL workflow
#'   posts playoff series odds even when the regular season is not within its
#'   final stretch (see #114). Only affects the NHL branch.
#' @param league (`character(1)` or `NULL`) Which league front-end to run. Can
#'   be one of:
#'   * `NULL` or `NA`: Run whichever leagues are currently active (regular
#'     season or playoffs).
#'   * `"both"`: Run both leagues regardless of activity.
#'   * `"nhl"`: Run the NHL workflow only.
#'   * `"pwhl"`: Run the PWHL workflow only.
#'
#' @returns For a single league, `NULL` (invisibly). For both leagues, a named
#'   list with `nhl` and `pwhl` entries.
#' @export
dailySummary <- function(
  graphic_dir = .default_nhl_graphics_dir(),
  subdir = "pace",
  delay = stats::runif(1, min = 2, max = 6) * 60,
  league = NULL,
  force_playoff_posting = FALSE
) {
  graphic_dir_missing <- missing(graphic_dir)
  leagues <- .resolve_frontend_leagues(league, active_only = TRUE)
  result <- list()

  # Each league is dispatched independently so one league's failure does not
  # abort the other's run.
  if ("NHL" %in% leagues) {
    result$nhl <- tryCatch(
      .daily_summary_nhl(
        graphic_dir = .frontend_value_for_league(
          graphic_dir,
          "NHL",
          .default_nhl_graphics_dir()
        ),
        subdir = subdir,
        delay = delay,
        force_playoff_posting = force_playoff_posting
      ),
      error = function(e) {
        cli::cli_warn("NHL daily summary failed: {conditionMessage(e)}")
        NULL
      }
    )
  }
  if ("PWHL" %in% leagues) {
    pwhl_graphic_dir <- if (graphic_dir_missing) {
      .default_pwhl_graphics_dir()
    } else {
      .frontend_value_for_league(
        graphic_dir,
        "PWHL",
        .default_pwhl_graphics_dir()
      )
    }
    result$pwhl <- tryCatch(
      .daily_summary_pwhl(
        graphic_dir = pwhl_graphic_dir,
        delay = delay
      ),
      error = function(e) {
        cli::cli_warn("PWHL daily summary failed: {conditionMessage(e)}")
        NULL
      }
    )
  }

  .simplify_frontend_result(result, leagues)
}

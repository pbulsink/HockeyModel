# Front-end social: social media posting helpers

#' Post to social media, capturing failures instead of silently discarding them
#'
#' Wraps a single `atrrr::post()` call. A bare `try()` (the previous
#' approach) suppresses any error so a failed post is indistinguishable from
#' a successful one; this helper instead catches the error, reports it via
#' `cli::cli_warn()` immediately, and returns a structured result so callers
#' can aggregate and report on failures across a batch of posts.
#'
#' @param description (`character(1)`) Human-readable description of the post,
#'   used in warnings and summaries if the post fails.
#' @param ... Arguments forwarded to `atrrr::post()`.
#' @returns (`list`) With `description` (`character(1)`), `success`
#'   (`logical(1)`), and `error` (`character(1)` or `NA_character_`).
#' @keywords internal
.safe_post <- function(description, ...) {
  tryCatch(
    {
      atrrr::post(...)
      list(description = description, success = TRUE, error = NA_character_)
    },
    error = function(e) {
      cli::cli_warn(
        "Failed to post {.val {description}}: {conditionMessage(e)}"
      )
      list(
        description = description,
        success = FALSE,
        error = conditionMessage(e)
      )
    }
  )
}

#' Summarize a batch of `.safe_post()` results
#'
#' @param results (`list`) List of `.safe_post()` results.
#' @returns (`data.frame`) One row per post, with `description`, `success`,
#'   and `error` columns.
#' @keywords internal
.summarize_post_results <- function(results) {
  if (length(results) == 0) {
    return(data.frame(
      description = character(0),
      success = logical(0),
      error = character(0),
      stringsAsFactors = FALSE
    ))
  }

  summary <- data.frame(
    description = vapply(results, function(r) r$description, character(1)),
    success = vapply(results, function(r) r$success, logical(1)),
    error = vapply(results, function(r) r$error, character(1)),
    stringsAsFactors = FALSE
  )

  n_failed <- sum(!summary$success)
  if (n_failed > 0) {
    cli::cli_warn(
      c(
        "{n_failed} of {nrow(summary)} social post{?s} failed:",
        stats::setNames(
          paste0("{.val ", summary$description[!summary$success], "}"),
          rep("x", n_failed)
        )
      )
    )
  }

  summary
}

#' Post daily model graphics to social media
#'
#' @param graphic_dir (`character(1)`) Directory containing generated images.
#' @param delay (`double(1)`) Delay in seconds between posts.
#' @returns (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @keywords internal
.tweet <- function(
  graphic_dir = .default_nhl_graphics_dir(),
  delay = stats::runif(1, min = 2, max = 6) * 60
) {
  post_results <- list()

  if (inRegularSeason(league = "NHL")) {
    # Only runs if schedule has regular season games remaining
    post_results[[length(post_results) + 1]] <- .safe_post(
      "predicted points",
      text = paste0(
        "Predicted points for #NHL teams (before games on ",
        Sys.Date(),
        ")."
      ),
      image = file.path(graphic_dir, "point_predict.png"), # token = token,
      image_alt = paste0(
        "Points predicted history for the last 14 days, as of ",
        Sys.Date(),
        ""
      )
    )

    message("Delaying ", delay, " seconds to space tweets...")
    Sys.sleep(delay)

    post_results[[length(post_results) + 1]] <- .safe_post(
      "playoff odds",
      text = paste0(
        "Playoff odds for #NHL teams (before games on ",
        Sys.Date(),
        "). #HockeyTwitter"
      ),
      image = file.path(graphic_dir, "playoff_odds.png"),
      image_alt = paste0(
        "Playoff Odds for each NHL team history and today's value as of ",
        Sys.Date(),
        ""
      )
    )

    message("Delaying ", delay, " seconds to space tweets...")
    Sys.sleep(delay)

    post_results[[length(post_results) + 1]] <- .safe_post(
      "president's trophy odds",
      text = paste0(
        "President's trophy odds for #NHL teams (before games on ",
        Sys.Date(),
        "). #HockeyTwitter"
      ),
      image = file.path(graphic_dir, "president_odds.png"),
      image_alt = paste0(
        "President's Trophy Odds for each NHL team history and today's value as of ",
        Sys.Date(),
        ""
      )
    )
  }

  invisible(.summarize_post_results(post_results))
}
#' Tweet Pace Plots
#'
#' @description Posts each NHL team's pace chart and a recap. Division charts
#'   are posted separately by [tweetPaceDivisions()].
#'
#' @param delay Delay between posted tweets
#' @param graphic_dir The graphics directory
#' @param subdir The pace subdirectory in graphics
#' @param prediction_dir The predictions directory
#' @param scores HockeyModel::scores or a custom value
#'
#' @returns (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @export
tweetPace <- function(
  delay = stats::runif(1, min = 1, max = 3) * 60,
  graphic_dir = getOption("HockeyModel.graphics.path"),
  subdir = "pace",
  prediction_dir = getOption("HockeyModel.prediction.path"),
  scores = HockeyModel::scores
) {
  post_results <- list()

  # make sure we're working with the most up-to-date info.
  scores <- updateScoresAPI(save_data = TRUE)

  # Make Pace Plots
  plot_pace_by_team(
    graphic_dir = graphic_dir,
    subdir = subdir,
    prediction_dir = prediction_dir,
    scores = scores
  )

  pdates <- .get_prediction_dates(prediction_dir)
  if (length(pdates) == 0L) {
    cli::cli_abort("No prediction files found in {.path {prediction_dir}}.")
  }
  lastp <- max(pdates)
  current_preds <- readRDS(file.path(
    prediction_dir,
    paste0(lastp, "-predictions.RDS")
  ))
  preds <- readRDS(file.path(
    prediction_dir,
    paste0(getSeasonStartDate(), "-predictions.RDS")
  ))
  scores <- scores[scores$Date > as.Date(getSeasonStartDate()), ]

  teamlist <- unique(preds$Team)

  teamColours <- HockeyModel::teamColours

  reply_id <- NULL
  for (team in teamlist) {
    ngames <- sum(sum(scores$HomeTeam == team), sum(scores$AwayTeam == team))
    status <- paste0(
      team,
      " pace after ",
      ngames,
      " games. The model initially predicted ",
      format(
        round(as.numeric(preds[preds$Team == team, "meanPoints"]), digits = 1),
        nsmall = 1
      ),
      " points, now expecting ",
      format(
        round(
          as.numeric(current_preds[current_preds$Team == team, "meanPoints"]),
          digits = 1
        ),
        nsmall = 1
      ),
      ". #HockeyTwitter ",
      teamColours[teamColours$Team == team, "Hashtag"]
    )

    post_results[[length(post_results) + 1]] <- .safe_post(
      paste0("team pace: ", team),
      text = status,
      image = file.path(
        graphic_dir,
        subdir,
        paste0(tolower(gsub(" ", "_", team)), ".png")
      ),
      image_alt = paste0(
        team,
        "'s Performance against predicted pace as of ",
        Sys.Date(),
        ""
      )
    )

    message("Delaying ", delay, " seconds to space tweets...")
    Sys.sleep(delay)
  }
  pacediff <- data.frame(
    "Team" = current_preds$Team,
    "Initial" = preds$meanPoints,
    "Current" = current_preds$meanPoints,
    stringsAsFactors = FALSE
  )
  pacediff$Diff <- pacediff$Current - pacediff$Initial

  maxteam <- pacediff[which.max(pacediff$Diff), "Team"]
  minteam <- pacediff[which.min(pacediff$Diff), "Team"]

  recapstatus <- paste0(
    "To recap - ",
    "\nFurthest above expectation: ",
    maxteam,
    " ",
    teamColours[teamColours$Team == maxteam, "Hashtag"],
    "\nFurthest below expectation: ",
    minteam,
    " ",
    teamColours[teamColours$Team == minteam, "Hashtag"]
  )
  post_results[[length(post_results) + 1]] <- .safe_post(
    "pace recap",
    text = recapstatus
  )

  invisible(.summarize_post_results(post_results))
}

#' Tweet Division Pace Plots
#'
#' @description Regenerates the NHL division pace plots from the latest scores
#'   and posts one per division. Runs separately from [tweetPace()] so the
#'   division charts can go out on a different day.
#'
#' @param delay Delay between posted tweets
#' @param graphic_dir The graphics directory
#' @param subdir The pace subdirectory in graphics
#' @param prediction_dir The predictions directory
#'
#' @returns (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @export
tweetPaceDivisions <- function(
  delay = stats::runif(1, min = 1, max = 3) * 60,
  graphic_dir = getOption("HockeyModel.graphics.path"),
  subdir = "pace",
  prediction_dir = getOption("HockeyModel.prediction.path")
) {
  post_results <- list()

  scores <- updateScoresAPI(save_data = TRUE)

  plot_pace_by_division(
    graphic_dir = graphic_dir,
    subdir = subdir,
    prediction_dir = prediction_dir,
    scores = scores
  )

  for (division in .getDivisions()) {
    status <- paste(
      "Current Points compared to predicted (at season start) for #NHL teams in the",
      division,
      "division.\nPositive values are exceeding expectation, negative are performing below predicted."
    )

    post_results[[length(post_results) + 1]] <- .safe_post(
      paste0("division pace: ", division),
      text = status,
      image = file.path(graphic_dir, subdir, .pace_division_file(division)),
      image_alt = paste0(
        division,
        " teams pace above/below expected as of ",
        Sys.Date(),
        "."
      )
    )

    message("Delaying ", delay, " seconds to space tweets...")
    Sys.sleep(delay)
  }

  invisible(.summarize_post_results(post_results))
}

#' Tweet Likelihood plots (ggridges)
#'
#' @param delay time to delay. Default 5 min
#' @param graphic_dir graphics directory
#' @param subdir subdirectory - usually 'preds'
#' @param scores updated scores
#'
#' @returns (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @export
tweetLikelihoods <- function(
  delay = stats::runif(1, min = 3, max = 6) * 60,
  graphic_dir = getOption("HockeyModel.graphics.path"),
  subdir = "pace",
  scores = HockeyModel::scores
) {
  post_results <- list()

  # make likelihood plots
  plot_point_likelihood(graphic_dir = graphic_dir, subdir = subdir)

  for (conf in .getConferences()) {
    if (
      file.exists(file.path(
        graphic_dir,
        subdir,
        paste0(tolower(conf), "likelihood.png")
      )) &&
        as.Date(file.mtime(file.path(
          graphic_dir,
          subdir,
          paste0(tolower(conf), "likelihood.png")
        ))) ==
          Sys.Date()
    ) {
      # Tweet them out

      post_results[[length(post_results) + 1]] <- .safe_post(
        paste0("likelihoods: ", conf),
        text = paste0(
          "#NHL ",
          conf,
          " Conference Team final point likelihoods:"
        ),
        image = file.path(
          graphic_dir,
          subdir,
          paste0(tolower(conf), "likelihood.png")
        ),
        image_alt = paste0(
          "Point likelihoods for teams in the ",
          conf,
          " conference."
        )
      )

      # delay
      message("Delaying ", delay / 2, " seconds to space tweets...")
      Sys.sleep(delay / 2)
    }
  }

  invisible(.summarize_post_results(post_results))
}

#' Tweet Game Plots
#'
#' @param games Games to .tweet graphics from
#' @param delay Delay between tweets
#' @param graphic_dir the graphics directory
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#'
#' @returns (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @export
tweetGames <- function(
  games = games_today(),
  delay = stats::runif(1, min = 4, max = 8) * 60,
  graphic_dir = getOption("HockeyModel.graphics.path"),
  params = NULL
) {
  params <- .parse_dc_params(params)
  post_results <- list()
  # Tweet each game
  if (is.null(games)) {
    message("No games to .tweet")
    return(invisible(.summarize_post_results(post_results)))
  }

  if (nrow(games) == 0) {
    message("No games to .tweet")
    return(invisible(.summarize_post_results(post_results)))
  }

  if (!dir.exists(graphic_dir)) {
    dir.create(graphic_dir, recursive = TRUE)
  }

  teamColours <- HockeyModel::teamColours

  for (g in seq_len(nrow(games))) {
    home <- as.character(games[g, "HomeTeam"])
    away <- as.character(games[g, "AwayTeam"])
    plt <- plot_game(home = home, away = away, params = params)
    grDevices::png(
      filename = file.path(graphic_dir, "predicted_goals.png"),
      width = 11,
      height = 8.5,
      units = "in",
      res = 300
    )
    print(plt)
    while (grDevices::dev.cur() != 1) {
      grDevices::dev.off()
    }
    status <- paste0(
      teamColours[teamColours$Team == away, "Hashtag"],
      " at ",
      teamColours[teamColours$Team == home, "Hashtag"],
      " predicted goals. #",
      .getShortTeam(away),
      "vs",
      .getShortTeam(home),
      " #HockeyTwitter"
    )

    post_results[[length(post_results) + 1]] <- .safe_post(
      paste0("game: ", away, " at ", home),
      text = status,
      image = file.path(graphic_dir, "predicted_goals.png"),
      image_alt = paste0(
        "Odds of each goal for both ",
        away,
        " and ",
        home,
        " in their game."
      )
    )

    file.remove(file.path(graphic_dir, "predicted_goals.png"))

    message("Delaying ", delay, " seconds to space tweets...")
    Sys.sleep(delay)
  }

  invisible(.summarize_post_results(post_results))
}

#' Tweet Metrics
#' @description Tweet the metrics (Log Loss and Accuracy)
#'
#' @returns (`data.frame`) A summary of the attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @export
tweetMetrics <- function() {
  metrics <- getSeasonMetricsDC()

  status <- paste0(
    "Metrics as of ",
    Sys.Date(),
    "\nLog Loss: ",
    round(metrics$LogLoss, 4),
    "\nAccuracy: ",
    round(metrics$Accuracy * 100, 2),
    " %"
  )
  message(status)

  invisible(.summarize_post_results(list(.safe_post(
    "metrics",
    text = status
  ))))
}

#' Tweet Series
#' @description Post NHL series odds graphics for ongoing matchups when no more
#'   than 10% of the regular-season schedule remains.
#'
#' @param graphic_dir directory to save the image
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#' @param delay Delay in seconds between posts. Default is a random value between 1 and 3 minutes.
#' @param schedule (`data.frame`) Current NHL season schedule with `Date` and
#'   `GameType` columns. Defaults to fetching the current schedule.
#' @param force_playoff_posting (`logical(1)`) Set to `TRUE` to bypass the
#'   schedule check. An ongoing series is still required.
#'
#' @return (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly. Has zero rows when no posts
#'   were attempted.
#' @examples
#' \dontrun{
#' tweetSeries()
#' }
#' @export
tweetSeries <- function(
  params = NULL,
  graphic_dir = getOption("HockeyModel.graphics.path"),
  delay = stats::runif(1, min = 1, max = 3) * 60,
  schedule = updateScheduleAPI(),
  force_playoff_posting = FALSE
) {
  if (!force_playoff_posting && !.in_final_stretch_nhl(schedule)) {
    message(
      "Skipping NHL series odds: regular season is not in its final stretch."
    )
    return(invisible(.summarize_post_results(list())))
  }

  series <- getAPISeries()
  ongoing <- which(series$Status == "Ongoing")
  if (length(ongoing) == 0L) {
    message("No Series to Tweet")
    return(invisible(.summarize_post_results(list())))
  }
  series <- series[ongoing, c("HomeTeam", "AwayTeam", "HomeWins", "AwayWins")]

  if (!requireNamespace("gt", quietly = TRUE)) {
    cli::cli_abort(
      c(
        "Package {.pkg gt} is required to save the series odds table image.",
        "i" = "Install it with {.code install.packages('gt')}."
      )
    )
  }

  post_results <- list()
  params <- .parse_dc_params(params)
  while (grDevices::dev.cur() != 1) {
    grDevices::dev.off()
  }
  plt <- plot_playoff_series_odds(series = series, params = params)
  grDevices::png(
    filename = file.path(graphic_dir, "series_odds.png"),
    width = 11,
    height = 8.5,
    units = "in",
    res = 300
  )
  print(plt)
  while (grDevices::dev.cur() != 1) {
    grDevices::dev.off()
  }

  status <- paste0(
    "#NHL #StanleyCup Playoff Series Odds before games on ",
    Sys.Date()
  )
  post_results[[length(post_results) + 1]] <- .safe_post(
    "series odds",
    text = status,
    image = file.path(graphic_dir, "series_odds.png"),
    image_alt = "A graphic showing odds for each series' winner"
  )

  message("Delaying ", delay, " seconds to space tweets...")
  Sys.sleep(delay)

  tbl <- series_odds_table(series = series, params = params)
  save_gt_as_png(
    tbl,
    filename = file.path(graphic_dir, "series_odds_table.png")
  )

  post_results[[length(post_results) + 1]] <- .safe_post(
    "series odds table",
    text = paste0(
      "#NHL #StanleyCup Playoff Series Odds table before games on ",
      Sys.Date()
    ),
    image = file.path(graphic_dir, "series_odds_table.png"),
    image_alt = "A table showing odds for each series' winner"
  )

  invisible(.summarize_post_results(post_results))
}


#' Tweet Playoff Odds
#'
#' @description Tweet a graphic of the playoff odds
#'
#' @param summary_results the summary results file, otherwise the most recent will be loaded
#' @param graphic_dir graphic dir
#' @param trimcup trim to just cup winners
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#'
#' @return (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @export
tweetPlayoffOdds <- function(
  summary_results = NULL,
  params = NULL,
  graphic_dir = getOption("HockeyModel.graphics.path"),
  trimcup = FALSE
) {
  if (!requireNamespace("gt", quietly = TRUE)) {
    cli::cli_abort(
      "Package {.pkg gt} is required. Install it with {.code install.packages('gt')}."
    )
  }

  post_results <- list()
  params <- .parse_dc_params(params)
  playoffodds <- simulatePlayoffs(
    summary_results = summary_results,
    params = params
  )

  if (is.null(playoffodds)) {
    return(invisible(.summarize_post_results(post_results)))
  }

  playoffodds$Conference <- .getTeamConferences(playoffodds$Team)
  if (trimcup) {
    plt <- format_playoff_odds(
      playoff_odds = playoffodds,
      caption_text = "NHL Playoffs",
      trim = FALSE,
      trimcup = trimcup
    )
    save_gt_as_png(
      plt,
      filename = file.path(graphic_dir, "playoff_odds.png")
    )

    post_results[[length(post_results) + 1]] <- .safe_post(
      "playoff and cup odds",
      text = paste0(
        "#NHL Playoff and #StanleyCup Odds before games on ",
        Sys.Date(),
        "."
      ),
      image = file.path(graphic_dir, "playoff_odds.png"),
      image_alt = "Playoff Odds"
    )
  } else {
    for (conf in unique(playoffodds$Conference)) {
      plt <- format_playoff_odds(
        playoff_odds = playoffodds[
          playoffodds$Conference == conf,
          which(names(playoffodds) != "Conference")
        ],
        caption_text = paste(conf, "Conference"),
        trim = FALSE,
        trimcup = trimcup
      )
      save_gt_as_png(
        plt,
        filename = file.path(
          graphic_dir,
          paste0(tolower(conf), "_playoff_odds.png")
        )
      )
    }
    status <- paste0(
      "#NHL Eastern and Western Conference Playoff and #StanleyCup Odds before games on ",
      Sys.Date(),
      ". #HockeyTwitter"
    )

    post_results[[length(post_results) + 1]] <- .safe_post(
      "eastern conference playoff odds",
      text = paste0(
        "#NHL Eastern Conference Playoff and #StanleyCup Odds before games on ",
        Sys.Date(),
        "."
      ),
      image = file.path(graphic_dir, "eastern_playoff_odds.png"),
      image_alt = "Eastern Playoff Odds"
    )

    post_results[[length(post_results) + 1]] <- .safe_post(
      "western conference playoff odds",
      text = paste0(
        "#NHL Western Conference Playoff and #StanleyCup Odds before games on ",
        Sys.Date(),
        "."
      ),
      image = file.path(graphic_dir, "western_playoff_odds.png"),
      image_alt = "Western Playoff Odds"
    )
  }

  invisible(.summarize_post_results(post_results))
}


#' Tweet Season Finishing Position Table
#'
#' @description Tweet a graphic of each team's probability of finishing in
#'   positions 1-8 within its conference, plus the chance of missing the
#'   playoffs entirely. Built from `summary_results` when supplied, otherwise
#'   from the most recent prediction file (skipped if none is recent enough).
#'
#' @param summary_results A per-team season simulation summary with columns
#'   `Team`, `meanConfRank`, and `p_rank1` through `p_rank8`; otherwise the
#'   most recent prediction file is loaded
#' @param graphic_dir Graphic dir
#'
#' @return (`data.frame`) A summary of each attempted post (see
#'   `.summarize_post_results()`), invisibly.
#' @export
tweetSeasonFinish <- function(
  summary_results = NULL,
  graphic_dir = getOption("HockeyModel.graphics.path")
) {
  if (!requireNamespace("gt", quietly = TRUE)) {
    cli::cli_abort(
      "Package {.pkg gt} is required. Install it with {.code install.packages('gt')}."
    )
  }

  post_results <- list()
  plt <- season_finish_table(summary_results = summary_results)
  if (is.null(plt)) {
    return(invisible(.summarize_post_results(post_results)))
  }

  save_gt_as_png(
    plt,
    filename = file.path(graphic_dir, "season_finish_table.png")
  )

  post_results[[length(post_results) + 1]] <- .safe_post(
    "season finishing position table",
    text = paste0(
      "#NHL Season Finishing Position odds before games on ",
      Sys.Date(),
      ". #HockeyTwitter"
    ),
    image = file.path(graphic_dir, "season_finish_table.png"),
    image_alt = "Season Finishing Position"
  )

  invisible(.summarize_post_results(post_results))
}

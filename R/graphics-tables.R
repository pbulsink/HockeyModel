# Graphics: gt tables for playoff odds, daily odds, and series odds

#' Format Playoff Odds
#'
#' @description Takes a playoff odds table and returns a gt table
#'
#' @param playoff_odds a playoff odds data frame with columns Team, Make_Playoffs, Win_First_Round, Win_Second_Round, Win_Conference, Win_Cup
#' @param caption_text Additional text to prepend to " Playoff Odds" in table title. E.g. 'Eastern Conference' if only eastteams sent in.
#' @param trim Whether to drop teams that have 0 chance of making playoffs. Default true (ignored for PWHL)
#' @param trimcup Whether to drop teams that have 0 chance of winning cup. Default false (ignored for PWHL)
#' @param league League identifier. `"NHL"` (default) or `"PWHL"`. When
#'   `"PWHL"`, only `Make_Playoffs`, `Make_Finals`, and `Win_Cup` columns are
#'   formatted; team logos are included using the PWHL logo set.
#'
#' @return a gt table
#' @export
format_playoff_odds <- function(
  playoff_odds,
  caption_text = "",
  trim = TRUE,
  trimcup = FALSE,
  league = "NHL"
) {
  league <- .assert_league(league)
  if (!requireNamespace("gt", quietly = TRUE)) {
    cli::cli_abort(
      "Package {.pkg gt} is required. Install it with {.code install.packages('gt')}."
    )
  }
  if (!requireNamespace("scales", quietly = TRUE)) {
    cli::cli_abort(
      "Package {.pkg scales} is required. Install it with {.code install.packages('scales')}."
    )
  }

  # TODO: REsolve league
  if (league == "PWHL") {
    teamColours <- HockeyModel::pwhlTeamColours
    table_title <- paste(caption_text, "Playoff Odds")
  } else {
    teamColours <- HockeyModel::teamColours
    table_title <- paste(caption_text, "NHL Playoff Odds")
  }

  if (league == "PWHL") {
    playoff_odds <- playoff_odds |>
      dplyr::arrange(
        dplyr::desc(.data$Win_Cup),
        dplyr::desc(.data$Make_Finals),
        dplyr::desc(.data$Make_Playoffs),
        .data$Team
      )
    playoff_odds_gt <- playoff_odds |>
      dplyr::select(
        .data$Team,
        .data$Make_Playoffs,
        .data$Make_Finals,
        .data$Win_Cup,
        .data$meanPoints,
        .data$meanRank
      ) |>
      tibble::add_column("block" = "  ", .before = 1) |>
      tibble::add_column("image" = playoff_odds$Team, .after = 1) |>
      gt::gt() |>
      gt::tab_header(
        title = table_title,
        subtitle = paste0(
          "Generated ",
          Sys.Date(),
          " | P. Bulsink (@bot.bulsink.ca)"
        )
      ) |>
      gt::cols_label(
        "block" = " ",
        "image" = " ",
        "Make_Playoffs" = "Make Playoffs",
        "Make_Finals" = "Make Finals",
        "Win_Cup" = "Win Cup",
        "meanPoints" = "Mean Points",
        "meanRank" = "Mean Rank"
      ) |>
      gt::data_color(
        columns = c("Make_Playoffs", "Make_Finals", "Win_Cup"),
        fn = scales::col_numeric(c("#fefffe", "#3ccc3c"), domain = c(0, 1))
      ) |>
      gt::fmt_percent(
        columns = c("Make_Playoffs", "Make_Finals", "Win_Cup"),
        drop_trailing_zeros = FALSE
      ) |>
      gt::fmt_number(columns = c("meanPoints", "meanRank"), decimals = 1) |>
      gt::tab_options(heading.align = "left")
  } else {
    playoff_odds <- playoff_odds |>
      dplyr::arrange(
        dplyr::desc(.data$Win_Cup),
        dplyr::desc(.data$Win_Conference),
        dplyr::desc(.data$Win_Second_Round),
        dplyr::desc(.data$Win_First_Round),
        dplyr::desc(.data$Make_Playoffs),
        .data$Team
      )

    if (trim) {
      playoff_odds <- playoff_odds |>
        dplyr::filter(.data$Make_Playoffs > 0)
    }
    if (trimcup) {
      playoff_odds <- playoff_odds |>
        dplyr::filter(.data$Win_Cup > 0)
    }

    playoff_odds_gt <- playoff_odds |>
      tibble::add_column("block" = "  ", .before = 1) |>
      tibble::add_column("image" = "", .after = 1) |>
      dplyr::mutate("image" = .data$Team) |>
      gt::gt() |>
      gt::tab_header(
        title = table_title,
        subtitle = paste0(
          "Generated ",
          Sys.Date(),
          " | P. Bulsink (@bot.bulsink.ca)"
        )
      ) |>
      gt::cols_label(
        "block" = " ",
        "image" = " ",
        "Make_Playoffs" = "Make Playoffs",
        "Win_First_Round" = "Win First Round",
        "Win_Second_Round" = "Win Second Round",
        "Win_Conference" = "Win Conference",
        "Win_Cup" = "Win Cup"
      ) |>
      gt::data_color(
        columns = 4:8,
        fn = scales::col_numeric(c("#fefffe", "#3ccc3c"), domain = c(0, 1))
      ) |>
      gt::fmt_percent(columns = 4:8, drop_trailing_zeros = FALSE) |>
      gt::tab_options(heading.align = "left")
  }

  for (i in seq_len(nrow(playoff_odds))) {
    fallback_logo <- if (league == "PWHL") "pwhl.png" else "nhl.png"
    playoff_odds_gt <- playoff_odds_gt |>
      gt::tab_style(
        style = gt::cell_fill(
          color = teamColours[teamColours$Team == playoff_odds$Team[i], "Hex"]
        ),
        locations = gt::cells_body(columns = "block", rows = i)
      ) |>
      gt::text_transform(
        locations = gt::cells_body(columns = "image", rows = i),
        fn = function(x) {
          gt::local_image(
            filename = ifelse(
              file.exists(file.path(
                getOption("HockeyModel.data.path"),
                "logos",
                paste0(tolower(gsub(" ", "_", x)), ".png")
              )),
              file.path(
                getOption("HockeyModel.data.path"),
                "logos",
                paste0(tolower(gsub(" ", "_", x)), ".png")
              ),
              file.path(
                getOption("HockeyModel.data.path"),
                "logos",
                fallback_logo
              )
            ),
            height = "30px"
          )
        }
      )
  }

  return(playoff_odds_gt)
}


#' Today Odds Table
#'
#' @description Returns a gt table of odds for today's games (or games for a supplied date)
#'
#' @param today A date for games to create a table. Defaults to today.
#' @param params The named list containing m, rho, beta, eta, and k. See [updateModel()] for information on the params list
#' @param schedule Schedule, or HockeyModel Schedule
#' @param league League identifier. `"NHL"` (default) or `"PWHL"`. When
#'   `"PWHL"`, PWHL team colours and logos are used and the title is set to
#'   `"PWHL Game Odds"`.
#'
#' @return a gt table
#' @export
daily_odds_table <- function(
  today = Sys.Date(),
  params = NULL,
  schedule = HockeyModel::schedule,
  league = "NHL"
) {
  league <- .assert_league(league)
  if (!requireNamespace("gt", quietly = TRUE)) {
    cli::cli_abort(
      "Package {.pkg gt} is required. Install it with {.code install.packages('gt')}."
    )
  }
  if (!requireNamespace("scales", quietly = TRUE)) {
    cli::cli_abort(
      "Package {.pkg scales} is required. Install it with {.code install.packages('scales')}."
    )
  }
  params <- .parse_dc_params(params)
  todayodds <- .todayDC(
    today = as.Date(today),
    params = params,
    schedule = schedule
  )
  if (is.null(todayodds)) {
    return(NULL)
  }
  todayodds$HomexG <- NA
  todayodds$AwayxG <- NA

  for (g in seq_len(nrow(todayodds))) {
    xg <- .dcxG(
      home = todayodds$HomeTeam[g],
      away = todayodds$AwayTeam[g],
      params = params
    )
    todayodds$HomexG[g] <- xg$home
    todayodds$AwayxG[g] <- xg$away
    todayodds[g, c("HomeWin", "AwayWin")] <- normalizeOdds(todayodds[
      g,
      c("HomeWin", "AwayWin")
    ])
  }

  if (league == "PWHL") {
    teamColours <- HockeyModel::pwhlTeamColours
    table_title <- "PWHL Game Odds"
    include_images <- TRUE
  } else {
    teamColours <- HockeyModel::teamColours
    table_title <- "NHL Game Odds"
    include_images <- TRUE
  }

  todayodds_tbl <- todayodds |>
    dplyr::select(
      .data$HomeTeam,
      .data$HomexG,
      .data$HomeWin,
      .data$AwayWin,
      .data$AwayxG,
      .data$AwayTeam
    ) |>
    tibble::add_column("homeblock" = "  ", .before = 1) |>
    tibble::add_column("awayblock" = "  ")

  if (include_images) {
    todayodds_tbl <- todayodds_tbl |>
      tibble::add_column("homeimage" = todayodds$HomeTeam, .after = 1) |>
      tibble::add_column(
        "awayimage" = todayodds$AwayTeam,
        .before = "awayblock"
      ) |>
      dplyr::mutate(
        "homeimage" = .data$HomeTeam,
        "awayimage" = .data$AwayTeam
      )
  }

  todayodds_gt <- todayodds_tbl |>
    gt::gt() |>
    gt::tab_header(
      title = table_title,
      subtitle = paste0(
        "For games ",
        today,
        " | P. Bulsink (@bot.bulsink.ca)"
      )
    ) |>
    gt::tab_spanner(
      label = "Home",
      columns = c("HomeTeam", "HomexG", "HomeWin")
    ) |>
    gt::tab_spanner(
      label = "Away",
      columns = c("AwayWin", "AwayxG", "AwayTeam")
    ) |>
    gt::cols_label(
      "homeblock" = " ",
      "HomexG" = "xG",
      "HomeWin" = "Win",
      "HomeTeam" = "Team",
      "AwayxG" = "xG",
      "AwayWin" = "Win",
      "AwayTeam" = "Team",
      "awayblock" = " "
    ) |>
    gt::data_color(
      columns = c("HomeWin", "AwayWin"),
      fn = scales::col_numeric(
        palette = c("#cc3c3c", "#ffffff", "#3c3ccc"),
        domain = c(0, 1)
      )
    ) |>
    gt::fmt_percent(columns = c("HomeWin", "AwayWin"), decimals = 1) |>
    gt::fmt_number(
      columns = c("HomexG", "AwayxG"),
      drop_trailing_zeros = FALSE,
      decimals = 2
    ) |>
    gt::tab_options(
      heading.align = "left",
      table.border.bottom.color = "white",
      table.border.top.color = "white"
    ) |>
    gt::cols_align(
      align = "left",
      columns = c(2, 6, 7, 8)
    ) |>
    gt::cols_align(
      align = "right",
      columns = c(3, 4, 5, 9)
    )

  if (include_images) {
    todayodds_gt <- todayodds_gt |>
      gt::cols_label("homeimage" = " ", "awayimage" = " ")
  }

  for (i in seq_len(nrow(todayodds))) {
    todayodds_gt <- todayodds_gt |>
      gt::tab_style(
        style = gt::cell_fill(
          color = teamColours[
            teamColours$Team == todayodds$HomeTeam[i],
            "Hex"
          ]
        ),
        locations = gt::cells_body(columns = "homeblock", rows = i)
      ) |>
      gt::tab_style(
        style = gt::cell_fill(
          color = teamColours[
            teamColours$Team == todayodds$AwayTeam[i],
            "Hex"
          ]
        ),
        locations = gt::cells_body(columns = "awayblock", rows = i)
      )
    if (include_images) {
      todayodds_gt <- todayodds_gt |>
        gt::text_transform(
          locations = gt::cells_body(columns = "homeimage", rows = i),
          fn = function(x) {
            gt::local_image(
              filename = ifelse(
                file.exists(file.path(
                  getOption("HockeyModel.data.path"),
                  "logos",
                  paste0(tolower(gsub(" ", "_", x)), ".png")
                )),
                file.path(
                  getOption("HockeyModel.data.path"),
                  "logos",
                  paste0(tolower(gsub(" ", "_", x)), ".png")
                ),
                file.path(
                  getOption("HockeyModel.data.path"),
                  "logos",
                  paste0(tolower(league), ".png")
                )
              ),
              height = "30px"
            )
          }
        ) |>
        gt::text_transform(
          locations = gt::cells_body(columns = "awayimage", rows = i),
          fn = function(x) {
            gt::local_image(
              filename = ifelse(
                file.exists(file.path(
                  getOption("HockeyModel.data.path"),
                  "logos",
                  paste0(tolower(gsub(" ", "_", x)), ".png")
                )),
                file.path(
                  getOption("HockeyModel.data.path"),
                  "logos",
                  paste0(tolower(gsub(" ", "_", x)), ".png")
                ),
                file.path(
                  getOption("HockeyModel.data.path"),
                  "logos",
                  paste0(tolower(league), ".png")
                )
              ),
              height = "30px"
            )
          }
        )
    }
  }

  return(todayodds_gt)
}


#' Series Odds Table
#'
#' @description Returns a gt table of odds for each active playoff series.
#'
#' @param series A data frame with columns HomeTeam, AwayTeam, HomeWins, and
#'   AwayWins describing the current playoff series. Defaults to
#'   [getAPISeries()].
#' @param params The named list containing m, rho, beta, eta, and k. See
#'   [updateModel()] for information on the params list.
#' @param league League identifier. `"NHL"` (default) or `"PWHL"`. When
#'   `"PWHL"`, PWHL team colours and logos are used and the title is set to
#'   `"PWHL Playoff Series Odds"`.
#'
#' @return a gt table
#' @export
series_odds_table <- function(
  series = getAPISeries(),
  params = NULL,
  league = "NHL"
) {
  league <- .assert_league(league)
  if (!requireNamespace("gt", quietly = TRUE)) {
    cli::cli_abort(
      c(
        "Package {.pkg gt} is required by {.fn series_odds_table}.",
        "i" = "Install it with {.code install.packages('gt')}."
      )
    )
  }
  if (!requireNamespace("scales", quietly = TRUE)) {
    cli::cli_abort(
      c(
        "Package {.pkg scales} is required by {.fn series_odds_table}.",
        "i" = "Install it with {.code install.packages('scales')}."
      )
    )
  }

  if (!is.data.frame(series)) {
    cli::cli_abort("{.arg series} must be a data frame.")
  }

  required_cols <- c("HomeTeam", "AwayTeam", "HomeWins", "AwayWins")
  missing_cols <- setdiff(required_cols, names(series))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "{.arg series} must contain the required columns used by {.fn series_odds_table}.",
      "x" = "Missing columns: {.val {missing_cols}}"
    ))
  }

  invalid_cols <- character(0)
  if (!is.character(series$HomeTeam)) {
    invalid_cols <- c(invalid_cols, "HomeTeam (expected character)")
  }
  if (!is.character(series$AwayTeam)) {
    invalid_cols <- c(invalid_cols, "AwayTeam (expected character)")
  }
  if (!is.numeric(series$HomeWins)) {
    invalid_cols <- c(invalid_cols, "HomeWins (expected numeric/integer)")
  }
  if (!is.numeric(series$AwayWins)) {
    invalid_cols <- c(invalid_cols, "AwayWins (expected numeric/integer)")
  }
  if (length(invalid_cols) > 0) {
    cli::cli_abort(c(
      "{.arg series} has required columns with invalid types.",
      "x" = "Invalid columns: {.val {invalid_cols}}"
    ))
  }

  if ("Status" %in% names(series)) {
    series <- series[series$Status == "Ongoing", , drop = FALSE]
  }

  params <- .parse_dc_params(params)

  series <- series[, required_cols]
  series$HomeOdds <- mapply(
    function(home, away, hw, aw) {
      playoffWin(home, away, hw, aw, params = params)
    },
    series$HomeTeam,
    series$AwayTeam,
    series$HomeWins,
    series$AwayWins
  )
  series$AwayOdds <- 1 - series$HomeOdds

  if (league == "PWHL") {
    teamColours <- HockeyModel::pwhlTeamColours
    table_title <- "PWHL Playoff Series Odds"
    series_note <- gt::md("*Best of 5 game series*")
    include_images <- TRUE
  } else {
    teamColours <- HockeyModel::teamColours
    table_title <- "NHL Playoff Series Odds"
    series_note <- gt::md("*Best of 7 game series*")
    include_images <- TRUE
  }

  series_tbl <- series |>
    tibble::add_column("homeblock" = "  ", .before = 1) |>
    tibble::add_column("awayblock" = "  ")

  if (include_images) {
    series_tbl <- series_tbl |>
      tibble::add_column("homeimage" = series$HomeTeam, .after = 1) |>
      tibble::add_column(
        "awayimage" = series$AwayTeam,
        .before = "awayblock"
      ) |>
      dplyr::mutate(
        "homeimage" = .data$HomeTeam,
        "awayimage" = .data$AwayTeam
      )
  }

  series_gt <- series_tbl |>
    gt::gt() |>
    gt::tab_header(
      title = table_title,
      subtitle = paste0(
        "Generated ",
        Sys.Date(),
        " | P. Bulsink (@bot.bulsink.ca)"
      )
    ) |>
    gt::tab_spanner(
      label = "Home",
      columns = c("HomeTeam", "HomeWins", "HomeOdds")
    ) |>
    gt::tab_spanner(
      label = "Away",
      columns = c("AwayOdds", "AwayWins", "AwayTeam")
    ) |>
    gt::cols_label(
      "homeblock" = " ",
      "HomeTeam" = "Team",
      "HomeWins" = "Wins",
      "HomeOdds" = "Series Odds",
      "AwayOdds" = "Series Odds",
      "AwayWins" = "Wins",
      "AwayTeam" = "Team",
      "awayblock" = " "
    ) |>
    gt::data_color(
      columns = c("HomeOdds", "AwayOdds"),
      fn = scales::col_numeric(
        palette = c("#cc3c3c", "#ffffff", "#3c3ccc"),
        domain = c(0, 1)
      )
    ) |>
    gt::fmt_percent(columns = c("HomeOdds", "AwayOdds"), decimals = 1) |>
    gt::tab_options(
      heading.align = "left",
      table.border.bottom.color = "white",
      table.border.top.color = "white"
    ) |>
    gt::tab_source_note(gt::md(series_note))

  if (include_images) {
    series_gt <- series_gt |>
      gt::cols_label("homeimage" = " ", "awayimage" = " ")
  }

  for (i in seq_len(nrow(series))) {
    series_gt <- series_gt |>
      gt::tab_style(
        style = gt::cell_fill(
          color = teamColours[
            teamColours$Team == series$HomeTeam[i],
            "Hex"
          ]
        ),
        locations = gt::cells_body(columns = "homeblock", rows = i)
      ) |>
      gt::tab_style(
        style = gt::cell_fill(
          color = teamColours[
            teamColours$Team == series$AwayTeam[i],
            "Hex"
          ]
        ),
        locations = gt::cells_body(columns = "awayblock", rows = i)
      )
    if (include_images) {
      series_gt <- series_gt |>
        gt::text_transform(
          locations = gt::cells_body(columns = "homeimage", rows = i),
          fn = function(x) {
            gt::local_image(
              filename = .team_logo_path(x, league),
              height = "30px"
            )
          }
        ) |>
        gt::text_transform(
          locations = gt::cells_body(columns = "awayimage", rows = i),
          fn = function(x) {
            gt::local_image(
              filename = .team_logo_path(x, league),
              height = "30px"
            )
          }
        )
    }
  }

  return(series_gt)
}


#' Season Finishing Position Table
#'
#' @description Takes a per-team season simulation summary and returns a gt table of each team's probability of finishing in positions 1-8 within its conference, plus the probability of missing the playoffs entirely. Teams are grouped by conference and sorted by mean conference rank. If `summary_results` is not supplied, it is read from the most recent prediction `.RDS` file under the `HockeyModel.prediction.path` option; if no (recent) prediction files exist, the function returns `NULL`.
#'
#' @param summary_results A data frame of per-team season simulation summaries with columns `Team`, `meanConfRank`, and `p_rank1` through `p_rank8`. Defaults to `NULL`, in which case it is loaded from the most recent prediction `.RDS` file. Legacy files containing only pooled `p_rank_34`/`p_rank_56` are supported; each is split evenly across seeds 3-4 and 5-6.
#' @param caption_text Additional text to prepend to the table title, e.g. `"Eastern Conference"` if only one conference is shown.
#' @param include_images Whether to include a team logo alongside each team name. Default `TRUE`.
#' @param league League identifier. `"NHL"` (default) or `"PWHL"`. When `"PWHL"`, PWHL team colours and logos are used; note the PWHL finishing position table is not yet fully implemented, so results may be meaningless.
#'
#' @return A gt table, or `NULL` if no (recent) prediction files were found.
#' @export
season_finish_table <- function(
  summary_results = NULL,
  caption_text = "",
  include_images = TRUE,
  league = "NHL"
) {
  league <- .assert_league(league)
  # TODO use compile_predictions for this?
  if (is.null(summary_results)) {
    pdates <- .get_prediction_dates(getOption("HockeyModel.prediction.path"))
    if (length(pdates) == 0L) {
      cli::cli_alert_info(
        "No prediction files found; skipping playoff simulation."
      )
      return(invisible(NULL))
    }
    lastp <- max(pdates)
    if (lastp < Sys.Date() - 7) {
      cli::cli_alert_info(
        "Most recent prediction ({.val {lastp}}) is more than 7 days old; skipping playoff simulation."
      )
      return(invisible(NULL))
    }
    summary_results <- readRDS(file.path(
      getOption("HockeyModel.prediction.path"),
      paste0(lastp, "-predictions.RDS")
    ))
  }

  # Legacy prediction files only carry pooled p_rank_34/p_rank_56; split them
  # evenly so both schemas render (matches how simulatePlayoffs() bridges them)
  if (
    !all(
      c("p_rank3", "p_rank4", "p_rank5", "p_rank6") %in% names(summary_results)
    )
  ) {
    if (all(c("p_rank_34", "p_rank_56") %in% names(summary_results))) {
      summary_results <- summary_results |>
        dplyr::mutate(
          p_rank3 = .data$p_rank_34 / 2,
          p_rank4 = .data$p_rank_34 / 2,
          p_rank5 = .data$p_rank_56 / 2,
          p_rank6 = .data$p_rank_56 / 2
        )
    } else {
      # Fallback-day files from the legacy engine carry no rank-probability
      # columns at all; skip like the no-file/stale paths rather than abort
      # (#105).
      cli::cli_alert_info(
        "Prediction file has a legacy schema (no `p_rank1` through `p_rank8`); skipping season finishing position table."
      )
      return(invisible(NULL))
    }
  }

  # TODO: Rssolve league
  if (league == "PWHL") {
    teamColours <- HockeyModel::pwhlTeamColours
    table_title <- paste(caption_text, "PWHL Season Finishing Position")
    cli::cli_alert_warning(
      "PWHL finishing position table is not yet implemented; Results may be meaningless."
    )
  } else {
    teamColours <- HockeyModel::teamColours
    table_title <- paste(caption_text, "NHL Season Finishing Position")
  }

  finish_tbl <- summary_results |>
    dplyr::mutate(
      Conference = .getTeamConferences(.data$Team),
      miss_playoffs = 1 - .data$Playoffs
    ) |>
    dplyr::arrange(
      "Conference",
      "meanConfRank"
    ) |>
    # Explicit names (not a range): the legacy bridge appends p_rank3-6 after
    # p_rank7/8, so a p_rank1:p_rank8 select would drop them (#105).
    dplyr::select(
      "Team",
      "Conference",
      c(
        "p_rank1",
        "p_rank2",
        "p_rank3",
        "p_rank4",
        "p_rank5",
        "p_rank6",
        "p_rank7",
        "p_rank8"
      ),
      "miss_playoffs"
    ) |>
    tibble::add_column("teamcolour" = "  ", .before = 1)

  if (include_images) {
    finish_tbl <- finish_tbl |>
      tibble::add_column("teamimage" = "", .after = 1)
    finish_tbl$teamimage <- finish_tbl$Team
  }

  finish_gt <- finish_tbl |>
    gt::gt(groupname_col = "Conference") |>
    gt::tab_header(
      title = table_title,
      subtitle = paste0(
        "Generated ",
        Sys.Date(),
        " | P. Bulsink (@bot.bulsink.ca)"
      )
    ) |>
    gt::cols_label(
      "teamcolour" = " ",
      "Team" = "Team",
      "Conference" = "Conference",
      "p_rank1" = "1st",
      "p_rank2" = "2nd",
      "p_rank3" = "3rd",
      "p_rank4" = "4th",
      "p_rank5" = "5th",
      "p_rank6" = "6th",
      "p_rank7" = "7th",
      "p_rank8" = "8th",
      "miss_playoffs" = "Miss Playoffs"
    ) |>
    gt::data_color(
      columns = c(
        "p_rank1",
        "p_rank2",
        "p_rank3",
        "p_rank4",
        "p_rank5",
        "p_rank6",
        "p_rank7",
        "p_rank8",
        "miss_playoffs"
      ),
      fn = scales::col_numeric(
        palette = c("#ffffff", "#68c400"),
        domain = c(0, 1)
      )
    ) |>
    gt::fmt_percent(
      columns = c(
        "p_rank1",
        "p_rank2",
        "p_rank3",
        "p_rank4",
        "p_rank5",
        "p_rank6",
        "p_rank7",
        "p_rank8",
        "miss_playoffs"
      ),
      decimals = 1
    ) |>
    gt::tab_options(
      heading.align = "left",
      table.border.bottom.color = "white",
      table.border.top.color = "white"
    )

  if (include_images) {
    finish_gt <- finish_gt |>
      gt::cols_label("teamimage" = " ")
  }

  for (i in seq_len(nrow(finish_tbl))) {
    finish_gt <- finish_gt |>
      gt::tab_style(
        style = gt::cell_fill(
          color = teamColours[
            teamColours$Team == finish_tbl$Team[i],
            "Hex"
          ]
        ),
        locations = gt::cells_body(columns = "teamcolour", rows = i)
      )
    if (include_images) {
      finish_gt <- finish_gt |>
        gt::text_transform(
          locations = gt::cells_body(columns = "teamimage", rows = i),
          fn = function(x) {
            gt::local_image(
              filename = .team_logo_path(x, league),
              height = "30px"
            )
          }
        )
    }
  }
  finish_gt
}

#' Resolve team name to logo path
#'
#' @description Resolve a team name to its local logo path (falls back to nhl or pwhl logo)
#' @param team_name Name of the team
#' @param league League of the team (e.g., "NHL" or "PWHL")
#' @return File path to the team's logo
#' @keywords internal
.team_logo_path <- function(team_name, league) {
  candidate <- file.path(
    getOption("HockeyModel.data.path"),
    "logos",
    paste0(tolower(gsub(" ", "_", team_name)), ".png")
  )
  ifelse(
    file.exists(candidate),
    candidate,
    file.path(
      getOption("HockeyModel.data.path"),
      "logos",
      paste0(tolower(league), ".png")
    )
  )
}

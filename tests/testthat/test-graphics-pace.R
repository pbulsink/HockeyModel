# ============ plot_pace_by_team tests ============
test_that("plot_pace_by_team executes without error", {
  tmpdir <- withr::local_tempdir()
  sc <- data.frame(
    Date = as.Date(c("2019-10-02", "2019-10-03")),
    HomeTeam = c("Toronto Maple Leafs", "Edmonton Oilers"),
    AwayTeam = c("Montreal Canadiens", "Vancouver Canucks"),
    Result = c(1, 0),
    GameType = c("R", "R"),
    GameID = c(1, 2)
  )
  preds <- data.frame(
    Team = unique(c(sc$HomeTeam, sc$AwayTeam)),
    meanPoints = c(100, 95, 90, 85),
    sdPoints = c(8, 8, 8, 8)
  )
  saveRDS(preds, file.path(tmpdir, "2019-10-01-predictions.RDS"))
  saveRDS(preds, file.path(tmpdir, "2019-10-03-predictions.RDS"))

  local_mocked_bindings(
    getSeasonStartDate = function(season = NULL) as.Date("2019-10-01"),
    .getNumGames = function(season = NULL) 82,
    .package = "HockeyModel"
  )

  expect_error(
    suppressWarnings(plot_pace_by_team(
      graphic_dir = tmpdir,
      prediction_dir = tmpdir,
      scores = sc
    )),
    NA
  )
})

# ============ plot_pace_by_division tests ============
test_that("plot_pace_by_division executes without error", {
  tmpdir <- withr::local_tempdir()
  sc <- data.frame(
    Date = as.Date(c("2019-10-02", "2019-10-03")),
    HomeTeam = c("Toronto Maple Leafs", "Edmonton Oilers"),
    AwayTeam = c("Montreal Canadiens", "Vancouver Canucks"),
    Result = c(1, 0),
    GameType = c("R", "R"),
    GameID = c(1, 2)
  )
  preds <- data.frame(
    Team = unique(c(sc$HomeTeam, sc$AwayTeam)),
    meanPoints = c(100, 95, 90, 85),
    sdPoints = c(8, 8, 8, 8)
  )
  saveRDS(preds, file.path(tmpdir, "2019-10-01-predictions.RDS"))

  local_mocked_bindings(
    getSeasonStartDate = function(season = NULL) as.Date("2019-10-01"),
    .getNumGames = function(season = NULL) 82,
    .package = "HockeyModel"
  )

  expect_error(
    suppressWarnings(plot_pace_by_division(
      graphic_dir = tmpdir,
      prediction_dir = tmpdir,
      scores = sc
    )),
    NA
  )
})

test_that(".pace_division_file() matches the file name written by plot_pace_by_division() (#125)", {
  expect_identical(.pace_division_file("Atlantic"), "atlantic_pace.png")
  expect_identical(.pace_division_file("Pacific"), "pacific_pace.png")
})

test_that("tweetPaceDivisions() posts one division chart per division (#125)", {
  posted_images <- character()
  testthat::local_mocked_bindings(
    updateScoresAPI = function(...) data.frame(),
    plot_pace_by_division = function(...) invisible(NULL),
    .getDivisions = function() c("Atlantic", "Pacific"),
    .safe_post = function(description, ...) {
      args <- list(...)
      posted_images <<- c(posted_images, basename(args$image))
      list(description = description, success = TRUE, error = NA_character_)
    },
    .package = "HockeyModel"
  )
  tweetPaceDivisions(delay = 0, graphic_dir = tempdir())
  expect_identical(posted_images, c("atlantic_pace.png", "pacific_pace.png"))
})

test_that("tweetPace() no longer posts division charts (#125)", {
  body_text <- paste(deparse(body(tweetPace)), collapse = "\n")
  expect_false(grepl(".getDivisions()", body_text, fixed = TRUE))
})

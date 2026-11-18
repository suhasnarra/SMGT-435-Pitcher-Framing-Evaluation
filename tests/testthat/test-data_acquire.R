test_that("download_year requests the full calendar year of regular-season games", {
  seen <- NULL
  local_mocked_bindings(
    download_baseballsavant = function(start_date, end_date, game_type, cl) {
      seen <<- list(start = start_date, end = end_date, game_type = game_type, cl = cl)
      data.frame(year = 2024)
    },
    .package = "sabRmetrics"
  )
  out <- download_year(2024, cl = "fake-cluster")
  expect_equal(seen$start, "2024-01-01")
  expect_equal(seen$end, "2024-12-31")
  expect_equal(seen$game_type, "R")
  expect_equal(seen$cl, "fake-cluster")
  expect_equal(nrow(out), 1)
})

test_that("fetch_statcast_seasons reads cached seasons without downloading", {
  dir <- withr::local_tempdir()
  old <- DIR_RAW
  assign("DIR_RAW", dir, envir = globalenv())
  withr::defer(assign("DIR_RAW", old, envir = globalenv()))
  saveRDS(data.frame(year = 2023, x = 1), file.path(dir, "statcast_2023.rds"))
  saveRDS(data.frame(year = 2024, x = 2:3), file.path(dir, "statcast_2024.rds"))
  local_mocked_bindings(
    download_baseballsavant = function(...) stop("should not download"),
    .package = "sabRmetrics"
  )
  out <- fetch_statcast_seasons(2023:2024)
  expect_equal(out$year, c(2023, 2024, 2024))
})

test_that("fetch_statcast_season errors when sabRmetrics returns a payload list", {
  dir <- withr::local_tempdir()
  old <- DIR_RAW
  assign("DIR_RAW", dir, envir = globalenv())
  withr::defer(assign("DIR_RAW", old, envir = globalenv()))
  local_mocked_bindings(
    download_baseballsavant = function(...) list(a = data.frame(), b = data.frame()),
    .package = "sabRmetrics"
  )
  expect_error(fetch_statcast_season(2024, cl = "fake-cluster"), "could not combine")
  expect_false(file.exists(file.path(dir, "statcast_2024.rds")))
})

# Minimal play-by-play feed: play 0 has a mid-PA pitch-level challenge (overturned) and a
# non-ABS review; play 1 has only a play-level challenge of its last pitch (confirmed);
# play 2 has no challenge.
toy_feed <- function() {
  pitch <- function(n, code, review = NULL) {
    e <- list(isPitch = TRUE, pitchNumber = n, details = list(code = code))
    if (!is.null(review)) e$reviewDetails <- review
    e
  }
  abs_review <- function(overturned) list(isOverturned = overturned, reviewType = "MJ",
                                          challengeTeamId = 147, player = list(id = 42))
  list(allPlays = list(
    list(about = list(atBatIndex = 0), playEvents = list(
      pitch(1, "B", abs_review(TRUE)),
      list(isPitch = FALSE, details = list(description = "Mound visit")),
      pitch(2, "C", list(isOverturned = FALSE, reviewType = "MF")),
      pitch(3, "X"))),
    list(about = list(atBatIndex = 1), reviewDetails = abs_review(FALSE),
         playEvents = list(pitch(1, "B"), pitch(2, "C"))),
    list(about = list(atBatIndex = 2), playEvents = list(pitch(1, "X")))
  ))
}

test_that("parse_abs_challenges reads pitch-level and play-level ABS challenges only", {
  out <- parse_abs_challenges(toy_feed(), 777)
  expect_equal(nrow(out), 2)
  expect_equal(out$game_id, c(777L, 777L))
  expect_equal(out$at_bat_number, c(1L, 2L))  # atBatIndex + 1, as in Statcast
  expect_equal(out$pitch_number, c(1L, 2L))   # play-level review -> last pitch
  expect_equal(out$is_overturned, c(TRUE, FALSE))
  expect_equal(out$final_call_code, c("B", "C"))
  expect_equal(out$challenger_id, c(42L, 42L))
  expect_equal(nrow(parse_abs_challenges(list(allPlays = list()), 1)), 0)
})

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

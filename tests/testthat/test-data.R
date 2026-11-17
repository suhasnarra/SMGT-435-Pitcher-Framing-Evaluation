test_that("season windows cover the season without gaps", {
  w <- season_date_windows(2024, days = 6)
  expect_equal(min(w$start), as.Date("2024-03-20"))
  expect_equal(max(w$end), as.Date("2024-10-05"))
  expect_true(all(as.numeric(w$start[-1] - w$end[-nrow(w)]) == 1))
})

test_that("filter_called_pitches keeps only complete called pitches", {
  df <- as.data.frame(setNames(replicate(length(PITCH_CHARACTERISTICS), c(1, 2, NA, 4), simplify = FALSE),
                               PITCH_CHARACTERISTICS))
  df$description <- c("ball", "called_strike", "called_strike", "swinging_strike")
  df$pitcher <- 1:4
  df$fielder_2 <- 5:8
  out <- filter_called_pitches(df)
  expect_equal(nrow(out), 2)
  expect_equal(out$is_strike, c(0L, 1L))
})

# Small synthetic pitch table with every column the cleaning step reads.
make_pitches <- function(n = 4) {
  df <- as.data.frame(setNames(replicate(length(PITCH_CHARACTERISTICS), rep(1, n), simplify = FALSE),
                               PITCH_CHARACTERISTICS))
  df$description <- "ball"
  df$pitcher_id <- seq_len(n)
  df$fielder_2_id <- seq_len(n) + 100
  df$strike_zone_top <- 3.5
  df$strike_zone_bottom <- 1.5
  df$balls <- 0
  df$strikes <- 0
  df$bat_side <- "R"
  df$pitch_type <- "FF"
  df$year <- 2024
  df
}

test_that("filter_called_pitches keeps only complete called pitches", {
  df <- make_pitches(5)
  df$description <- c("ball", "called_strike", "called_strike", "swinging_strike", "automatic_ball")
  df$plate_x[3] <- NA
  out <- filter_called_pitches(df)
  expect_equal(nrow(out), 2)
  expect_equal(out$is_strike, c(0L, 1L))
  expect_s3_class(out$pitcher, "factor")
  expect_s3_class(out$catcher, "factor")
})

test_that("filter_called_pitches drops missing or inverted strike zones", {
  df <- make_pitches(3)
  df$strike_zone_top[1] <- NA
  df$strike_zone_top[2] <- 1.0  # below strike_zone_bottom
  expect_equal(nrow(filter_called_pitches(df)), 1)
})

test_that("normalize_zone_height maps zone bottom to 0 and top to 1", {
  df <- data.frame(plate_z = c(1.5, 3.5, 2.5, 1.0), strike_zone_bottom = c(1.5, 1.5, 1.5, 2.0),
                   strike_zone_top = c(3.5, 3.5, 3.5, 4.0))
  out <- normalize_zone_height(df)
  expect_equal(out$plate_z_norm, c(0, 1, 0.5, -0.5))
})

test_that("add_count builds a 12-level count factor and drops impossible counts", {
  df <- data.frame(balls = c(0, 3, 2, 4), strikes = c(0, 2, 1, 1))
  out <- add_count(df)
  expect_equal(nrow(out), 3)
  expect_equal(as.character(out$count), c("0-0", "3-2", "2-1"))
  expect_equal(levels(out$count), COUNT_LEVELS)
  expect_length(COUNT_LEVELS, 12)
})

test_that("add_pitch_type groups rare codes into families and drops unmapped ones", {
  df <- data.frame(pitch_type = c("FF", "FT", "KC", "SV", "FO", "SC", "KN", "EP", NA, "ST"))
  out <- add_pitch_type(df)
  expect_equal(as.character(out$pitch_type), c("FF", "SI", "CU", "CU", "FS", "CH", "ST"))
  expect_equal(out$pitch_type_code, c("FF", "FT", "KC", "SV", "FO", "SC", "ST"))
  expect_setequal(levels(out$pitch_type), c("FF", "SI", "FC", "SL", "ST", "CU", "CH", "FS"))
})

test_that("clean_pitches composes every step and adds season", {
  df <- make_pitches(4)
  df$description[4] <- "foul"
  df$pitch_type[3] <- "KN"
  out <- clean_pitches(df)
  expect_equal(nrow(out), 2)
  expect_true(all(c("is_strike", "plate_z_norm", "count", "pitch_type", "pitch_type_code",
                    "season") %in% names(out)))
  expect_type(out$season, "integer")
})

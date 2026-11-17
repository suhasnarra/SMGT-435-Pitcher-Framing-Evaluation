# Small synthetic pitch table with every column the cleaning step reads.
make_pitches <- function(n = 4) {
  df <- data.frame(vx0 = rep(5, n), vy0 = -130, vz0 = -4, ax = -10, ay = 27, az = -20,
                   release_pos_y = 54, extension = 6.5, release_speed = 90,
                   plate_x = 0.2, plate_z = 2.5, outs = 1)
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

test_that("filter_called_pitches drops pitches with an unknown batter side", {
  df <- make_pitches(3)
  df$bat_side <- c("L", "R", "S")
  out <- filter_called_pitches(df)
  expect_equal(as.character(out$bat_side), c("L", "R"))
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

test_that("add_zone_location measures height in half-zones and distance outside the zone", {
  df <- data.frame(plate_x = c(0, -0.5, 1.83, 0), plate_z = c(2.5, 3.5, 2.5, 4.62),
                   strike_zone_bottom = 1.5, strike_zone_top = 3.5)
  out <- add_zone_location(df)
  expect_equal(out$zone_z, c(0, 1, 0, 2.12))
  expect_equal(out$zone_dist, c(0, 0, 1.83 - ZONE_HALF_WIDTH, 1))
  expect_equal(out$abs_plate_x, c(0, 0.5, 1.83, 0))
  expect_false(any(c("zone_mid", "zone_half") %in% names(out)))
})

test_that("time_from_y50 solves y(t) = y under constant acceleration", {
  t <- time_from_y50(c(54, PLATE_FRONT_Y), vy0 = -130, ay = 27)
  expect_equal(STATCAST_Y0 - 130 * t + 27 * t^2 / 2, c(54, PLATE_FRONT_Y))
  expect_lt(t[1], 0)
  expect_gt(t[2], 0)
})

test_that("add_trajectory_features recovers a known trajectory from Statcast's y = 50 fit", {
  # Known pitch, anchored at release (t = 0, y = 54 ft).
  pos_r <- c(x = -2, y = 54, z = 6); vel_r <- c(x = 6, y = -135, z = -5); acc <- c(x = -12, y = 28, z = -18)
  pos <- function(t) pos_r + vel_r * t + acc * t^2 / 2
  t50 <- uniroot(function(t) pos(t)[["y"]] - STATCAST_Y0, c(0, 1), tol = 1e-12)$root
  tp <- uniroot(function(t) pos(t)[["y"]] - PLATE_FRONT_Y, c(0, 1), tol = 1e-12)$root
  v50 <- vel_r + acc * t50
  df <- data.frame(vx0 = v50[["x"]], vy0 = v50[["y"]], vz0 = v50[["z"]],
                   ax = acc[["x"]], ay = acc[["y"]], az = acc[["z"]], release_pos_y = 54,
                   plate_x = pos(tp)[["x"]], plate_z = pos(tp)[["z"]])
  out <- add_trajectory_features(df)
  expect_equal(out$plate_time, tp, tolerance = 1e-8)
  expect_equal(c(out$vx0, out$vy0, out$vz0), unname(vel_r), tolerance = 1e-8)
  expect_equal(c(out$x0, out$z0), unname(pos_r[c("x", "z")]), tolerance = 1e-8)
  expect_equal(out$horiz_break, acc[["x"]] * tp^2 / 2, tolerance = 1e-8)
  expect_equal(out$ind_vert_break, (acc[["z"]] + GRAVITY_FT_S2) * tp^2 / 2, tolerance = 1e-8)
  v_plate <- vel_r + acc * tp
  expect_equal(out$vaa, atan2(v_plate[["z"]], -v_plate[["y"]]) * 180 / pi, tolerance = 1e-8)
  expect_equal(out$abs_haa, abs(atan2(v_plate[["x"]], -v_plate[["y"]]) * 180 / pi), tolerance = 1e-8)
  expect_equal(out$abs_horiz_break, abs(out$horiz_break))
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
                    "season", CALLED_PITCH_FEATURES) %in% names(out)))
  numeric_features <- setdiff(CALLED_PITCH_FEATURES, "bat_side")
  expect_true(all(is.finite(as.matrix(out[numeric_features]))))
  expect_s3_class(out$bat_side, "factor")
  expect_equal(levels(out$bat_side), c("L", "R"))
  expect_type(out$season, "integer")
})

test_that("clean_pitches drops pitches whose features are not finite", {
  df <- make_pitches(3)
  df$ay[2] <- 1e4  # trajectory turns around before reaching the plate: sqrt of a negative
  expect_equal(nrow(suppressWarnings(clean_pitches(df))), 2)
})

test_that("standardize_features centers and scales numeric features and leaves factors", {
  num <- setdiff(CALLED_PITCH_FEATURES, "bat_side")
  df <- as.data.frame(setNames(lapply(seq_along(num), function(i) rnorm(20, i, i)), num))
  df$bat_side <- factor(rep(c("L", "R"), 10))
  out <- standardize_features(df)
  expect_equal(unname(colMeans(out[num])), rep(0, length(num)))
  expect_equal(unname(apply(out[num], 2, sd)), rep(1, length(num)))
  expect_identical(out$bat_side, df$bat_side)
})

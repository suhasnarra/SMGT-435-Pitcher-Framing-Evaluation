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
  df$pitch_hand <- "R"
  df$pitch_type <- "FF"
  df$year <- 2024
  df$game_id <- 1L
  df$at_bat_number <- seq_len(n)
  df$pitch_number <- 1L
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

test_that("filter_called_pitches drops pitches with an unknown pitcher hand", {
  df <- make_pitches(3)
  df$pitch_hand <- c("L", NA, "R")
  out <- filter_called_pitches(df)
  expect_equal(as.character(out$pitch_hand), c("L", "R"))
  expect_s3_class(out$pitch_hand, "factor")
})

test_that("add_arm_side mirrors release side and break so arm side is positive for both hands", {
  df <- data.frame(pitch_hand = factor(c("R", "L"), levels = c("L", "R")),
                   x0 = c(-2, 2), horiz_break = c(-0.8, 0.8))
  out <- add_arm_side(df)
  expect_equal(out$x0_arm, c(2, 2))
  expect_equal(out$horiz_break_arm, c(0.8, 0.8))
})

test_that("filter_called_pitches drops missing or inverted strike zones", {
  df <- make_pitches(3)
  df$strike_zone_top[1] <- NA
  df$strike_zone_top[2] <- 1.0  # below strike_zone_bottom
  expect_equal(nrow(filter_called_pitches(df)), 1)
})

test_that("add_initial_call flips overturned calls back", {
  df <- data.frame(game_id = 1L, at_bat_number = 1:4, pitch_number = 2L, is_strike = c(1L, 0L, 1L, 0L))
  challenges <- data.frame(game_id = 1L, at_bat_number = c(1L, 2L, 3L), pitch_number = c(2L, 2L, 1L),
                           is_overturned = c(TRUE, FALSE, TRUE))
  out <- add_initial_call(df, challenges)
  expect_equal(out$is_strike, c(0L, 0L, 1L, 0L))  # row 3's challenge is a different pitch
  expect_equal(add_initial_call(df)$is_strike, df$is_strike)
})

test_that("clean_pitches uses the initial call when given challenges", {
  df <- make_pitches(2)
  df$description <- c("called_strike", "ball")
  ch <- data.frame(game_id = 1L, at_bat_number = 1L, pitch_number = 1L, is_overturned = TRUE)
  out <- clean_pitches(df, challenges = ch)
  expect_equal(out$is_strike, c(0L, 0L))
})

test_that("restate_plate_depth moves ABS-season locations from mid-plate to the front", {
  # Constant-acceleration pitch; Statcast-style y = 50 ft velocity.
  df <- data.frame(year = c(2025, 2026), vx0 = 5, vy0 = -130, vz0 = -4, ax = -10, ay = 27, az = -20)
  pos <- function(y) { t <- time_from_y50(y, -130, 27); c(x = 5 * t - 10 * t^2 / 2, z = -4 * t - 20 * t^2 / 2) }
  df$plate_x <- c(pos(PLATE_FRONT_Y)[["x"]], pos(PLATE_MID_Y)[["x"]])
  df$plate_z <- c(pos(PLATE_FRONT_Y)[["z"]], pos(PLATE_MID_Y)[["z"]])
  out <- restate_plate_depth(df)
  expect_equal(out$plate_x, rep(pos(PLATE_FRONT_Y)[["x"]], 2))
  expect_equal(out$plate_z, rep(pos(PLATE_FRONT_Y)[["z"]], 2))
})

test_that("stance_zone_reference uses the latest prior season, else a height map", {
  prior <- data.frame(batter_id = c(rep(1, 3), rep(2, 2), 3, 3),
                      season = c(2024, 2025, 2025, 2025, 2025, 2024, 2025),
                      strike_zone_top = c(3.0, 3.4, 3.6, 3.2, 3.2, 3.3, 3.3),
                      strike_zone_bottom = c(1.4, 1.6, 1.6, 1.5, 1.5, 1.6, 1.6))
  current <- data.frame(batter_id = c(1, 2, 3, 4), strike_zone_top = c(3.2, 3.0, 3.1, 3.05),
                        strike_zone_bottom = c(1.6, 1.5, 1.55, 1.52))
  out <- stance_zone_reference(prior, current, min_pitches = 2)
  out <- out[order(out$batter_id), ]
  expect_equal(out$top[1], 3.5)                 # 2025 mean, not 2024
  expect_equal(out$source, c("prior_season", "prior_season", "height_map", "height_map"))
  # batter 3 has one pitch per season (< min_pitches): mapped from the ABS zone, on the
  # line through batters 1 and 2: top = 3.2 + (3.5 - 3.2) / (3.2 - 3.0) * (3.1 - 3.0)
  expect_equal(out$top[3], 3.35)
})

test_that("restate_abs_zone swaps in the reference zone only for ABS seasons", {
  df <- data.frame(year = c(2025, 2026, 2026), batter_id = c(1, 1, 9),
                   strike_zone_top = c(3.4, 3.2, 3.1), strike_zone_bottom = c(1.6, 1.6, 1.5))
  ref <- data.frame(batter_id = 1, top = 3.5, bottom = 1.55)
  out <- restate_abs_zone(df, ref)
  expect_equal(out$strike_zone_top, c(3.4, 3.5, 3.1))  # batter 9 not in the reference
  expect_equal(out$strike_zone_bottom, c(1.6, 1.55, 1.5))
  expect_equal(restate_abs_zone(df)$strike_zone_top, df$strike_zone_top)
})

test_that("add_zone_location measures height in half-zones and distance outside the zone", {
  df <- data.frame(plate_x = c(0, -0.5, 1.83, 0), plate_z = c(2.5, 3.5, 2.5, 4.62),
                   strike_zone_bottom = 1.5, strike_zone_top = 3.5)
  out <- add_zone_location(df)
  expect_equal(out$zone_z, c(0, 1, 0, 2.12))
  expect_equal(out$zone_dist, c(0, 0, 1.83 - ZONE_HALF_WIDTH, 1))
  # Inside: minus the distance to the nearest edge (side edge for the center pitch, top edge
  # plus the ball's radius for the pitch at the top of the zone); outside: zone_dist.
  expect_equal(out$zone_edge_dist, c(-ZONE_HALF_WIDTH, -BALL_RADIUS_FT, 1.83 - ZONE_HALF_WIDTH, 1))
  expect_false(any(c("zone_mid", "zone_half") %in% names(out)))
})

test_that("filter_border_pitches keeps pitches within the band on either side of the edge", {
  df <- data.frame(zone_edge_dist = c(-0.5, -0.2, 0, 0.25, 0.3))
  expect_equal(filter_border_pitches(df, band = 0.25)$zone_edge_dist, c(-0.2, 0, 0.25))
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
  expect_equal(out$drag, 1000 * acc[["y"]] / vel_r[["y"]]^2, tolerance = 1e-8)
})

test_that("add_count builds a 12-level count factor and drops impossible counts", {
  df <- data.frame(balls = c(0, 3, 2, 4), strikes = c(0, 2, 1, 1))
  out <- add_count(df)
  expect_equal(nrow(out), 3)
  expect_equal(as.character(out$count), c("0-0", "3-2", "2-1"))
  expect_equal(add_count(data.frame(balls = c(3, 3, 0), strikes = c(0, 1, 0)))$is_30, c(1L, 0L, 0L))
  expect_equal(levels(out$count), COUNT_LEVELS)
  expect_length(COUNT_LEVELS, 12)
})

test_that("add_pitch_type groups rare codes into families and drops unmapped ones", {
  df <- data.frame(pitch_type = c("FF", "FT", "KC", "SV", "FO", "SC", "KN", "EP", NA, "ST"))
  out <- add_pitch_type(df)
  expect_equal(as.character(out$pitch_type), c("FF", "SI", "CU", "CU", "FS", "CH", "ST"))
  expect_setequal(levels(out$pitch_type), c("FF", "SI", "FC", "SL", "ST", "CU", "CH", "FS"))
  expect_equal(as.character(out$pitch_group),
               c("fastball", "fastball", "breaking", "breaking", "offspeed", "offspeed", "breaking"))
  expect_setequal(names(PITCH_GROUPS), unique(PITCH_TYPE_FAMILIES))
})

test_that("clean_pitches composes every step and adds season", {
  df <- make_pitches(4)
  df$description[4] <- "foul"
  df$pitch_type[3] <- "KN"
  out <- clean_pitches(df)
  expect_equal(nrow(out), 2)
  expect_true(all(c("is_strike", "count", "is_30", "pitch_type", "pitch_group", "zone_edge_dist",
                    "season", GAM_CHARACTERISTICS) %in% names(out)))
  expect_true(all(is.finite(as.matrix(out[GAM_CHARACTERISTICS]))))
  expect_s3_class(out$bat_side, "factor")
  expect_equal(levels(out$bat_side), c("L", "R"))
  expect_type(out$season, "integer")
})

test_that("clean_pitches drops pitches whose features are not finite", {
  df <- make_pitches(3)
  df$ay[2] <- 1e4  # trajectory turns around before reaching the plate: sqrt of a negative
  expect_equal(nrow(suppressWarnings(clean_pitches(df))), 2)
})


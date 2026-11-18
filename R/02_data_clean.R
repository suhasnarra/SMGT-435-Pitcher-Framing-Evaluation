# Cleaning and filtering pitches into framing opportunities.
# Column names follow sabRmetrics::download_baseballsavant() (see R/01_data_acquire.R).

#' Keep called pitches with complete tracking, zone, and count data; add a strike indicator.
filter_called_pitches <- function(pitches, cols = TRAJECTORY_INPUTS) {
  required <- unique(c(cols, "strike_zone_top", "strike_zone_bottom", "balls", "strikes",
                       "bat_side", "pitch_hand", "pitcher_id", "fielder_2_id"))
  pitches |>
    dplyr::filter(description %in% CALLED_PITCH_DESCRIPTIONS) |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(required), ~ !is.na(.x))) |>
    dplyr::filter(strike_zone_top > strike_zone_bottom) |>
    dplyr::mutate(
      is_strike = as.integer(description == "called_strike"),
      pitcher = factor(pitcher_id),
      catcher = factor(fielder_2_id),
      bat_side = factor(bat_side, levels = c("L", "R")),
      pitch_hand = factor(pitch_hand, levels = c("L", "R"))
    ) |>
    dplyr::filter(!is.na(bat_side), !is.na(pitch_hand))
}

#' Restore the umpire's initial call on pitches overturned by an ABS challenge. Statcast's
#' description is the final call; framing is about the umpire's call, so is_strike is
#' flipped back where the call was overturned. `challenges` is fetch_abs_challenges() output
#' (NULL for seasons without challenges).
add_initial_call <- function(pitches, challenges = NULL) {
  keys <- c("game_id", "at_bat_number", "pitch_number")
  if (is.null(challenges)) challenges <- data.frame(game_id = integer(), at_bat_number = integer(),
                                                    pitch_number = integer(), is_overturned = logical())
  idx <- match(do.call(paste, lapply(keys, function(k) as.integer(pitches[[k]]))),
               do.call(paste, lapply(keys, function(k) as.integer(challenges[[k]]))))
  overturned <- challenges$is_overturned[idx] %in% TRUE
  pitches$is_strike <- ifelse(overturned, 1L - pitches$is_strike, pitches$is_strike)
  pitches
}

#' Move plate_x / plate_z from the depth Statcast measured them at (`from_y`) to the front
#' of the plate along each pitch's trajectory, for pitches in seasons >= ABS_FIRST_SEASON
#' (Statcast measures them at the middle of the plate from then on). Uses the raw y = 50 ft
#' trajectory (vx0, vy0, vz0, ax, ay, az), so run it before add_trajectory_features().
restate_plate_depth <- function(pitches, from_y = PLATE_MID_Y, to_y = PLATE_FRONT_Y,
                                first_season = ABS_FIRST_SEASON) {
  move <- pitches$year >= first_season
  t_from <- time_from_y50(from_y, pitches$vy0, pitches$ay)
  t_to <- time_from_y50(to_y, pitches$vy0, pitches$ay)
  dx <- pitches$vx0 * (t_to - t_from) + pitches$ax * (t_to^2 - t_from^2) / 2
  dz <- pitches$vz0 * (t_to - t_from) + pitches$az * (t_to^2 - t_from^2) / 2
  pitches$plate_x <- ifelse(move, pitches$plate_x + dx, pitches$plate_x)
  pitches$plate_z <- ifelse(move, pitches$plate_z + dz, pitches$plate_z)
  pitches
}

#' Per-batter stance-based zone for an ABS season: each batter's mean strike_zone_top /
#' bottom in his most recent earlier season with at least `min_pitches` pitches; batters
#' without one get a linear map from the ABS (height-based) zone, fit on batters who have
#' both. `prior` has batter_id, season, strike_zone_top, strike_zone_bottom (pre-ABS seasons);
#' `current` has batter_id, strike_zone_top, strike_zone_bottom (the ABS season).
stance_zone_reference <- function(prior, current, min_pitches = MIN_STANCE_ZONE_PITCHES) {
  hist <- prior |>
    dplyr::group_by(batter_id, season) |>
    dplyr::summarise(top = mean(strike_zone_top), bottom = mean(strike_zone_bottom),
                     n = dplyr::n(), .groups = "drop") |>
    dplyr::filter(n >= min_pitches) |>
    dplyr::group_by(batter_id) |>
    dplyr::slice_max(season, n = 1) |>
    dplyr::ungroup()
  abs_zone <- current |>
    dplyr::group_by(batter_id) |>
    dplyr::summarise(abs_top = mean(strike_zone_top), abs_bottom = mean(strike_zone_bottom))
  both <- merge(abs_zone, hist, by = "batter_id")
  fit_top <- stats::lm(top ~ abs_top, both)
  fit_bottom <- stats::lm(bottom ~ abs_bottom, both)
  out <- merge(abs_zone, hist[c("batter_id", "top", "bottom")], by = "batter_id", all.x = TRUE)
  out$source <- ifelse(is.na(out$top), "height_map", "prior_season")
  out$top[is.na(out$top)] <- stats::predict(fit_top, out[is.na(out$top), ])
  out$bottom[is.na(out$bottom)] <- stats::predict(fit_bottom, out[is.na(out$bottom), ])
  out[c("batter_id", "top", "bottom", "source")]
}

#' Replace the ABS rulebook zone with the stance-based one from `reference`
#' (stance_zone_reference()) for pitches in seasons >= ABS_FIRST_SEASON. Without a
#' reference, pitches are left as they are.
restate_abs_zone <- function(pitches, reference = NULL, first_season = ABS_FIRST_SEASON) {
  if (is.null(reference)) return(pitches)
  idx <- match(pitches$batter_id, reference$batter_id)
  move <- pitches$year >= first_season & !is.na(idx)
  pitches$strike_zone_top[move] <- reference$top[idx[move]]
  pitches$strike_zone_bottom[move] <- reference$bottom[idx[move]]
  pitches
}

#' Location relative to the zone:
#'   zone_z      height from the zone's center in half-zones (0 = center, +/-1 = top/bottom edge)
#'   zone_dist   feet outside the zone, counting the ball's radius (0 = touches the zone)
#'   zone_edge_dist  signed distance to the zone's edge (ft): zone_dist outside the zone,
#'               minus the distance to the nearest edge inside it
add_zone_location <- function(pitches) {
  pitches |>
    dplyr::mutate(
      zone_mid = (strike_zone_top + strike_zone_bottom) / 2,
      zone_half = (strike_zone_top - strike_zone_bottom) / 2,
      zone_z = (plate_z - zone_mid) / zone_half,
      zone_dist = sqrt(pmax(abs(plate_x) - ZONE_HALF_WIDTH, 0)^2 +
                         pmax(abs(plate_z - zone_mid) - (zone_half + BALL_RADIUS_FT), 0)^2),
      zone_edge_dist = ifelse(zone_dist > 0, zone_dist,
                              -pmax(pmin(ZONE_HALF_WIDTH - abs(plate_x),
                                         zone_half + BALL_RADIUS_FT - abs(plate_z - zone_mid)), 0))
    ) |>
    dplyr::select(-zone_mid, -zone_half)
}

#' Keep framing opportunities: pitches within `band` ft of the zone's edge, inside or out.
filter_border_pitches <- function(pitches, band = BORDER_BAND_FT) {
  dplyr::filter(pitches, abs(zone_edge_dist) <= band)
}

#' Time (s) for a pitch to travel from y = 50 ft to depth y, under Statcast's constant-
#' acceleration fit (negative when y is behind y = 50, e.g. the release point).
time_from_y50 <- function(y, vy0, ay) {
  (-vy0 - sqrt(vy0^2 - 2 * ay * (STATCAST_Y0 - y))) / ay
}

#' Trajectory features. Statcast fits a constant-acceleration trajectory with velocity
#' measured at y = 50 ft; this re-anchors it at the release point (y = release_pos_y), so
#' vx0/vy0/vz0 become release velocity and x0/z0 the release position, then derives:
#'   plate_time      flight time, release to front of plate (s)
#'   horiz_break     horizontal movement from acceleration over the flight (ft)
#'   ind_vert_break  vertical movement net of gravity, i.e. induced break (ft)
#'   drag            drag coefficient ay / vy0^2 at release (1/ft, x 1000): drag net of speed
#' Statcast's release_speed (mph, at release) is kept as the velocity feature.
add_trajectory_features <- function(pitches) {
  pitches |>
    dplyr::mutate(
      t_release = time_from_y50(release_pos_y, vy0, ay),
      plate_time = time_from_y50(PLATE_FRONT_Y, vy0, ay) - t_release,
      vx0 = vx0 + ax * t_release,
      vy0 = vy0 + ay * t_release,
      vz0 = vz0 + az * t_release,
      horiz_break = ax * plate_time^2 / 2,
      ind_vert_break = (az + GRAVITY_FT_S2) * plate_time^2 / 2,
      drag = 1000 * ay / vy0^2,
      x0 = plate_x - vx0 * plate_time - horiz_break,
      z0 = plate_z - vz0 * plate_time - az * plate_time^2 / 2
    ) |>
    dplyr::select(-t_release)
}

#' Release side and horizontal break toward the pitcher's arm side (positive = arm side for
#' either hand). On the catcher's-view scale a right-hander releases at x0 < 0 and his
#' fastball runs to x < 0; a left-hander's mirror image is positive.
#'   x0_arm           release distance from the middle of the rubber, toward the arm side (ft)
#'   horiz_break_arm  horizontal break toward the arm side (ft): run (> 0) or sweep (< 0)
add_arm_side <- function(pitches) {
  hand_sign <- ifelse(pitches$pitch_hand == "R", -1, 1)
  dplyr::mutate(pitches, x0_arm = hand_sign * x0, horiz_break_arm = hand_sign * horiz_break)
}

#' Add the pre-pitch count as a factor ("balls-strikes"), dropping impossible counts, and
#' is_30, a 3-0 count indicator (the zone grows most at 3-0, beyond what balls and strikes
#' explain separately).
add_count <- function(pitches) {
  pitches |>
    dplyr::filter(balls %in% 0:3, strikes %in% 0:2) |>
    dplyr::mutate(count = factor(paste(balls, strikes, sep = "-"), levels = COUNT_LEVELS),
                  is_30 = as.integer(balls == 3 & strikes == 0))
}

#' Replace pitch_type with its pitch family (a factor) and add pitch_group (fastball /
#' breaking / offspeed). Drops pitches whose code is missing or unmapped.
add_pitch_type <- function(pitches, families = PITCH_TYPE_FAMILIES, groups = PITCH_GROUPS) {
  pitches |>
    dplyr::mutate(pitch_type = unname(families[pitch_type])) |>
    dplyr::filter(!is.na(pitch_type)) |>
    dplyr::mutate(pitch_group = factor(unname(groups[pitch_type]), levels = unique(groups)),
                  pitch_type = factor(pitch_type, levels = unique(families)))
}

#' Full cleaning step: called pitches -> umpire's initial call -> pre-ABS plate depth and zone
#' -> zone location -> trajectory features -> count -> pitch type, with season. Drops pitches
#' whose features are not finite (e.g. a trajectory fit that never reaches the plate).
#' `challenges`: see add_initial_call(); `zone_reference`: see restate_abs_zone().
clean_pitches <- function(pitches, features = GAM_CHARACTERISTICS, challenges = NULL,
                          zone_reference = NULL) {
  pitches |>
    filter_called_pitches() |>
    add_initial_call(challenges) |>
    restate_plate_depth() |>
    restate_abs_zone(zone_reference) |>
    add_zone_location() |>
    add_trajectory_features() |>
    add_arm_side() |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(features), is.finite)) |>
    add_count() |>
    add_pitch_type() |>
    dplyr::mutate(season = as.integer(year))
}

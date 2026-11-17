# Cleaning and filtering pitches into framing opportunities.
# Column names follow sabRmetrics::download_baseballsavant() (see R/01_data_acquire.R).

#' Keep called pitches with complete tracking, zone, and count data; add a strike indicator.
filter_called_pitches <- function(pitches, cols = TRAJECTORY_INPUTS) {
  required <- unique(c(cols, "strike_zone_top", "strike_zone_bottom", "balls", "strikes",
                       "bat_side", "pitcher_id", "fielder_2_id"))
  pitches |>
    dplyr::filter(description %in% CALLED_PITCH_DESCRIPTIONS) |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(required), ~ !is.na(.x))) |>
    dplyr::filter(strike_zone_top > strike_zone_bottom) |>
    dplyr::mutate(
      is_strike = as.integer(description == "called_strike"),
      pitcher = factor(pitcher_id),
      catcher = factor(fielder_2_id),
      bat_side = factor(bat_side, levels = c("L", "R"))
    ) |>
    dplyr::filter(!is.na(bat_side))
}

#' Express vertical location relative to the batter's zone: 0 = bottom, 1 = top.
#' Raw plate_z ignores batter height, so the same plate_z is a strike for one batter
#' and a ball for another; plate_z_norm puts every batter's zone on one scale.
normalize_zone_height <- function(pitches) {
  dplyr::mutate(pitches, plate_z_norm = (plate_z - strike_zone_bottom) / (strike_zone_top - strike_zone_bottom))
}

#' Location relative to the zone (HW2 features):
#'   zone_z      height from the zone's center in half-zones (0 = center, +/-1 = top/bottom edge)
#'   zone_dist   feet outside the zone, counting the ball's radius (0 = touches the zone)
#'   abs_plate_x distance from the middle of the plate (no handedness)
add_zone_location <- function(pitches) {
  pitches |>
    dplyr::mutate(
      zone_mid = (strike_zone_top + strike_zone_bottom) / 2,
      zone_half = (strike_zone_top - strike_zone_bottom) / 2,
      zone_z = (plate_z - zone_mid) / zone_half,
      zone_dist = sqrt(pmax(abs(plate_x) - ZONE_HALF_WIDTH, 0)^2 +
                         pmax(abs(plate_z - zone_mid) - (zone_half + BALL_RADIUS_FT), 0)^2),
      abs_plate_x = abs(plate_x)
    ) |>
    dplyr::select(-zone_mid, -zone_half)
}

#' Time (s) for a pitch to travel from y = 50 ft to depth y, under Statcast's constant-
#' acceleration fit (negative when y is behind y = 50, e.g. the release point).
time_from_y50 <- function(y, vy0, ay) {
  (-vy0 - sqrt(vy0^2 - 2 * ay * (STATCAST_Y0 - y))) / ay
}

#' Trajectory features (HW2's xgb_features; CALLED_PITCH_FEATURES uses a subset). Statcast fits a constant-acceleration
#' trajectory with velocity measured at y = 50 ft; this re-anchors it at the release point
#' (y = release_pos_y), so vx0/vy0/vz0 become release velocity and x0/z0 the release
#' position, then derives flight time, movement, and approach angles at the plate.
#'   plate_time      flight time, release to front of plate (s)
#'   horiz_break     horizontal movement from acceleration over the flight (ft)
#'   ind_vert_break  vertical movement net of gravity, i.e. induced break (ft)
#'   vaa, haa        vertical / horizontal approach angle at the plate (deg)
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
      x0 = plate_x - vx0 * plate_time - horiz_break,
      z0 = plate_z - vz0 * plate_time - az * plate_time^2 / 2,
      vx_plate = vx0 + ax * plate_time,
      vy_plate = vy0 + ay * plate_time,
      vz_plate = vz0 + az * plate_time,
      vaa = atan2(vz_plate, -vy_plate) * 180 / pi,
      haa = atan2(vx_plate, -vy_plate) * 180 / pi,
      abs_horiz_break = abs(horiz_break),
      abs_haa = abs(haa)
    ) |>
    dplyr::select(-t_release, -vx_plate, -vy_plate, -vz_plate)
}

#' Add the pre-pitch count as a factor ("balls-strikes"), dropping impossible counts.
add_count <- function(pitches) {
  pitches |>
    dplyr::filter(balls %in% 0:3, strikes %in% 0:2) |>
    dplyr::mutate(count = factor(paste(balls, strikes, sep = "-"), levels = COUNT_LEVELS))
}

#' Replace pitch_type with its pitch family (a factor), keeping the Statcast code as
#' pitch_type_code. Drops pitches whose code is missing or unmapped.
add_pitch_type <- function(pitches, families = PITCH_TYPE_FAMILIES) {
  pitches |>
    dplyr::mutate(pitch_type_code = pitch_type,
                  pitch_type = unname(families[pitch_type])) |>
    dplyr::filter(!is.na(pitch_type)) |>
    dplyr::mutate(pitch_type = factor(pitch_type, levels = unique(families)))
}

#' Full cleaning step: called pitches -> zone location -> trajectory features -> count ->
#' pitch type, with season. Drops pitches whose features are not finite (e.g. a trajectory
#' fit that never reaches the plate).
clean_pitches <- function(pitches, features = CALLED_PITCH_FEATURES) {
  pitches |>
    filter_called_pitches() |>
    normalize_zone_height() |>
    add_zone_location() |>
    add_trajectory_features() |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(features) & dplyr::where(is.numeric), is.finite)) |>
    add_count() |>
    add_pitch_type() |>
    dplyr::mutate(season = as.integer(year))
}

#' Center and scale the numeric model features so coefficients are comparable
#' (factors such as bat_side are left as they are).
standardize_features <- function(pitches, cols = CALLED_PITCH_FEATURES) {
  dplyr::mutate(pitches, dplyr::across(dplyr::all_of(cols) & dplyr::where(is.numeric),
                                       ~ as.numeric(scale(.x))))
}

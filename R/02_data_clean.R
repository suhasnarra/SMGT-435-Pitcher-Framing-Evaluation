# Cleaning and filtering pitches into framing opportunities.
# Column names follow sabRmetrics::download_baseballsavant() (see R/01_data_acquire.R).

#' Keep called pitches with complete tracking, zone, and count data; add a strike indicator.
filter_called_pitches <- function(pitches, cols = PITCH_CHARACTERISTICS) {
  required <- unique(c(cols, "strike_zone_top", "strike_zone_bottom", "balls", "strikes",
                       "bat_side", "pitcher_id", "fielder_2_id"))
  pitches |>
    dplyr::filter(description %in% CALLED_PITCH_DESCRIPTIONS) |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(required), ~ !is.na(.x))) |>
    dplyr::filter(strike_zone_top > strike_zone_bottom) |>
    dplyr::mutate(
      is_strike = as.integer(description == "called_strike"),
      pitcher = factor(pitcher_id),
      catcher = factor(fielder_2_id)
    )
}

#' Express vertical location relative to the batter's zone: 0 = bottom, 1 = top.
#' Raw plate_z ignores batter height, so the same plate_z is a strike for one batter
#' and a ball for another; plate_z_norm puts every batter's zone on one scale.
normalize_zone_height <- function(pitches) {
  dplyr::mutate(pitches, plate_z_norm = (plate_z - strike_zone_bottom) / (strike_zone_top - strike_zone_bottom))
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

#' Full cleaning step: called pitches -> zone height -> count -> pitch type, with season.
clean_pitches <- function(pitches) {
  pitches |>
    filter_called_pitches() |>
    normalize_zone_height() |>
    add_count() |>
    add_pitch_type() |>
    dplyr::mutate(season = as.integer(year))
}

#' Center and scale pitch characteristics so model coefficients are comparable.
standardize_characteristics <- function(pitches, cols = PITCH_CHARACTERISTICS) {
  dplyr::mutate(pitches, dplyr::across(dplyr::all_of(cols), ~ as.numeric(scale(.x))))
}

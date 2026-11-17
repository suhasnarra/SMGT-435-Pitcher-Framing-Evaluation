# Cleaning and filtering pitches into framing opportunities.

#' Keep called pitches with complete tracking data and add a strike indicator.
filter_called_pitches <- function(pitches) {
  pitches |>
    dplyr::filter(description %in% CALLED_PITCH_DESCRIPTIONS) |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(PITCH_CHARACTERISTICS), ~ !is.na(.x))) |>
    dplyr::mutate(
      is_strike = as.integer(description == "called_strike"),
      pitcher = factor(pitcher),
      catcher = factor(fielder_2)
    )
}

#' Center and scale pitch characteristics so model coefficients are comparable.
standardize_characteristics <- function(pitches, cols = PITCH_CHARACTERISTICS) {
  dplyr::mutate(pitches, dplyr::across(dplyr::all_of(cols), ~ as.numeric(scale(.x))))
}

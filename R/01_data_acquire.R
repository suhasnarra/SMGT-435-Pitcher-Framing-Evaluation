# Data acquisition from Baseball Savant via baseballr.

#' Split a season into date windows small enough for Savant's row limit.
season_date_windows <- function(season, days = 6,
                                start = sprintf("%d-03-20", season),
                                end = sprintf("%d-10-05", season)) {
  starts <- seq(as.Date(start), as.Date(end), by = days)
  ends <- pmin(starts + days - 1, as.Date(end))
  data.frame(start = starts, end = ends)
}

#' Download all Statcast pitches for one season, caching to data/raw.
fetch_statcast_season <- function(season, overwrite = FALSE) {
  path <- file.path(DIR_RAW, sprintf("statcast_%d.rds", season))
  if (file.exists(path) && !overwrite) return(readRDS(path))

  windows <- season_date_windows(season)
  pitches <- purrr::map2_dfr(windows$start, windows$end, function(s, e) {
    baseballr::statcast_search(start_date = s, end_date = e, player_type = "batter")
  })
  saveRDS(pitches, path)
  pitches
}

# Data acquisition from Baseball Savant via sabRmetrics (pattern from HW3).
#
# sabRmetrics::download_baseballsavant() splits the date range into 5-day payloads and
# downloads them in parallel on a `parallel` cluster, retrying timeouts. It renames
# Savant's columns (e.g. pitcher -> pitcher_id, fielder_2 -> fielder_2_id,
# sz_top -> strike_zone_top, stand -> bat_side, game_year -> year).

#' Start a cluster for parallel downloads, using every core but one (as in HW3).
make_download_cluster <- function(workers = DOWNLOAD_WORKERS) {
  parallel::makeCluster(workers)
}

#' Download one calendar year of regular-season pitches (HW3's download_year()).
download_year <- function(year, cl = NULL) {
  start_dt <- paste0(year, "-01-01")
  end_dt <- paste0(year, "-12-31")
  sabRmetrics::download_baseballsavant(
    start_date = start_dt,
    end_date = end_dt,
    game_type = "R",
    cl = cl
  )
}

#' Download one season, caching to data/raw. Pass `cl` to reuse a cluster across seasons.
fetch_statcast_season <- function(season, overwrite = FALSE, cl = NULL) {
  path <- file.path(DIR_RAW, sprintf("statcast_%d.rds", season))
  if (file.exists(path) && !overwrite) return(readRDS(path))

  if (is.null(cl)) {
    cl <- make_download_cluster()
    on.exit(parallel::stopCluster(cl), add = TRUE)
  }
  pitches <- download_year(season, cl = cl)
  if (!is.data.frame(pitches)) stop("sabRmetrics could not combine payloads for ", season)
  saveRDS(pitches, path)
  pitches
}

#' Download (or load cached) seasons on one shared cluster and stack them.
fetch_statcast_seasons <- function(seasons = SEASONS, overwrite = FALSE) {
  cached <- file.exists(file.path(DIR_RAW, sprintf("statcast_%d.rds", seasons)))
  cl <- NULL
  if (overwrite || !all(cached)) {
    cl <- make_download_cluster()
    on.exit(parallel::stopCluster(cl), add = TRUE)
  }
  purrr::map(seasons, fetch_statcast_season, overwrite = overwrite, cl = cl) |>
    dplyr::bind_rows()
}

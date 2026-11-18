# Data acquisition from Baseball Savant via sabRmetrics (pattern from HW3).
#
# sabRmetrics::download_baseballsavant() splits the date range into 5-day payloads and
# downloads them in parallel on a `parallel` cluster, retrying timeouts. It renames
# Savant's columns (e.g. pitcher -> pitcher_id, fielder_2 -> fielder_2_id,
# sz_top -> strike_zone_top, stand -> bat_side, game_year -> year).

`%||%` <- function(x, y) if (is.null(x)) y else x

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

# ---- ABS challenges (MLB Stats API play-by-play) ---------------------------------------
#
# Statcast has no challenge column. The feed (statsapi.mlb.com/api/v1/game/<id>/playByPlay)
# records a challenge in one of two places, never both:
#   - on the pitch: playEvents[i]$reviewDetails (any pitch in the plate appearance)
#   - on the play only: allPlays[j]$reviewDetails, for a challenge of the plate appearance's
#     last pitch (a called third strike or ball four)
# The pitch's call in the feed, like Statcast's description, is the call after the review.

#' ABS challenges in one game's play-by-play feed (parsed JSON as nested lists). One row per
#' challenged pitch: Statcast keys (game_id, at_bat_number = atBatIndex + 1, pitch_number),
#' the challenging team and player, whether the call was overturned, and the final call code
#' (B ball, C called strike).
parse_abs_challenges <- function(feed, game_id, review_type = ABS_REVIEW_TYPE) {
  rows <- list()
  for (play in feed$allPlays) {
    pitches <- Filter(function(e) isTRUE(e$isPitch), play$playEvents)
    if (!length(pitches)) next
    for (i in seq_along(pitches)) {
      review <- pitches[[i]]$reviewDetails
      if (i == length(pitches) && is.null(review)) review <- play$reviewDetails
      if (is.null(review) || !identical(review$reviewType, review_type)) next
      rows[[length(rows) + 1]] <- data.frame(
        game_id = as.integer(game_id),
        at_bat_number = as.integer(play$about$atBatIndex) + 1L,
        pitch_number = as.integer(pitches[[i]]$pitchNumber),
        challenge_team_id = as.integer(review$challengeTeamId %||% NA),
        challenger_id = as.integer(review$player$id %||% NA),
        is_overturned = isTRUE(review$isOverturned),
        final_call_code = as.character(pitches[[i]]$details$code %||% NA))
    }
  }
  if (length(rows)) do.call(rbind, rows) else data.frame(
    game_id = integer(), at_bat_number = integer(), pitch_number = integer(),
    challenge_team_id = integer(), challenger_id = integer(), is_overturned = logical(),
    final_call_code = character())
}

#' Download one game's play-by-play feed and parse its ABS challenges.
fetch_game_challenges <- function(game_id) {
  url <- sprintf("https://statsapi.mlb.com/api/v1/game/%s/playByPlay", game_id)
  feed <- jsonlite::fromJSON(url, simplifyVector = FALSE)
  parse_abs_challenges(feed, game_id)
}

#' ABS challenges for a season's games (game_ids from Statcast), downloaded in parallel and
#' cached to data/raw. Seasons before ABS_FIRST_SEASON have none.
fetch_abs_challenges <- function(season, game_ids, overwrite = FALSE) {
  path <- file.path(DIR_RAW, sprintf("abs_challenges_%d.rds", season))
  if (file.exists(path) && !overwrite) return(readRDS(path))
  if (season < ABS_FIRST_SEASON) return(parse_abs_challenges(list(), NA))
  cl <- make_download_cluster()
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl, c("parse_abs_challenges", "fetch_game_challenges", "ABS_REVIEW_TYPE"))
  parallel::clusterEvalQ(cl, `%||%` <- function(x, y) if (is.null(x)) y else x)
  challenges <- do.call(rbind, parallel::parLapply(cl, sort(unique(game_ids)), function(g) {
    for (attempt in 1:3) {
      out <- tryCatch(fetch_game_challenges(g), error = function(e) NULL)
      if (!is.null(out)) return(out)
      Sys.sleep(2)
    }
    stop("could not download the play-by-play feed for game ", g)
  }))
  saveRDS(challenges, path)
  challenges
}

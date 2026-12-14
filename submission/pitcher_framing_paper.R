# SMGT 435 final paper: Can pitchers frame? Separating pitch characteristics from latent
# framing talent on borderline called pitches. Reproduces every number, table and chart in the
# paper from the raw data, as one standalone script.

# Setup

local({
  cran <- c("dplyr", "purrr", "readr", "tidyr", "lme4", "mgcv", "ggplot2", "jsonlite", "remotes")
  missing <- setdiff(cran, rownames(installed.packages()))
  if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
  if (!requireNamespace("sabRmetrics", quietly = TRUE)) {
    remotes::install_github("saberpowers/sabRmetrics@536ea5859a9665eb65b7289e18b1a72cd90c133b")
  }
})

OUTPUT_DIR  <- normalizePath(Sys.getenv("FRAMING_OUTPUT_DIR", "pitcher_framing_paper_output"), mustWork = FALSE)
DIR_DATA    <- file.path(OUTPUT_DIR, "data")
DIR_SAVANT  <- file.path(DIR_DATA, "savant")
DIR_TABLES  <- file.path(OUTPUT_DIR, "tables")
DIR_FIGURES <- file.path(OUTPUT_DIR, "figures")
for (d in c(DIR_DATA, DIR_SAVANT, DIR_TABLES, DIR_FIGURES)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
PLAYER_NAMES_PATH <- file.path(DIR_DATA, "player_names.csv")

# Constants

# Models are fit on 2021-2025; 2026 is held out.
SEASONS <- 2021:2026
HOLDOUT_SEASON <- 2026L
TRAIN_SEASONS <- setdiff(SEASONS, HOLDOUT_SEASON)

DOWNLOAD_WORKERS <- max(1L, parallel::detectCores() - 1L)
MODEL_THREADS <- max(1L, parallel::detectCores() - 1L)

CALLED_PITCH_DESCRIPTIONS <- c("ball", "called_strike", "blocked_ball")
COUNT_LEVELS <- as.vector(t(outer(0:3, 0:2, paste, sep = "-")))

# Statcast pitch codes -> pitch family; unlisted codes (knuckleball, eephus, pitchouts)
# are dropped as too rare
PITCH_TYPE_FAMILIES <- c(
  FF = "FF", SI = "SI", FT = "SI", FC = "FC", SL = "SL", ST = "ST",
  CU = "CU", KC = "CU", CS = "CU", SV = "CU", CH = "CH", SC = "CH", FS = "FS", FO = "FS"
)
# The pitch model is fit separately per group, so characteristics are compared among similar pitches.
PITCH_GROUPS <- c(FF = "fastball", SI = "fastball", FC = "fastball",
                  SL = "breaking", ST = "breaking", CU = "breaking",
                  CH = "offspeed", FS = "offspeed")

# Framing opportunities: called pitches within 3 in of the zone edge, inside or out.
BORDER_BAND_FT <- 0.25

TRAJECTORY_INPUTS <- c("vx0", "vy0", "vz0", "ax", "ay", "az", "release_pos_y", "extension",
                       "release_speed", "plate_x", "plate_z", "outs")

# Pitch characteristics in the pitch model: release point, speed, drag, movement, location.
# Release side and horizontal break are signed toward the pitcher's arm side.
GAM_CHARACTERISTICS <- c("x0_arm", "z0", "extension", "release_speed", "drag",
                         "ind_vert_break", "horiz_break_arm", "plate_x", "zone_z")

# Physical constants (feet, seconds).
GRAVITY_FT_S2 <- 32.174
STATCAST_Y0 <- 50          # depth of Statcast's vx0/vy0/vz0
PLATE_FRONT_Y <- 17 / 12   # plate_x / plate_z depth through 2025
PLATE_MID_Y <- 17 / 24     # plate_x / plate_z depth from 2026
ZONE_HALF_WIDTH <- 17 / 24 + 0.12
BALL_RADIUS_FT <- 0.12

# Leaderboard minimums (framing opportunities per player-season / player-season-pitch type).
MIN_FRAMING_OPPS <- 150
MIN_FRAMING_OPPS_TYPE <- 50

# From 2026, ABS challenges can overturn a call and Statcast records the final call; the
# umpire's initial call is restored from the MLB Stats API feed. 2026 also moves plate_x /
# plate_z to the middle of the plate and uses a fixed height-based zone; both are put back
# on the 2021-2025 basis.
ABS_FIRST_SEASON <- 2026L
ABS_REVIEW_TYPE <- "MJ"
MIN_STANCE_ZONE_PITCHES <- 50

# Count values are computed from the 2026 season (run_count_values()).
COUNT_VALUE_SEASONS <- HOLDOUT_SEASON
NON_PITCH_OUTCOMES <- c("intent_walk", "truncated_pa")
COUNT_VALUES <- NULL

# Paper: pitch characteristic runs set these seven to their pitch type's 2021-2025 mean,
# grouped into the families reported; Framber Valdez is the case study.
STUFF_TRAITS <- setdiff(GAM_CHARACTERISTICS, c("plate_x", "zone_z"))
TRAIT_FAMILIES <- c(x0_arm = "Release point", z0 = "Release point", extension = "Extension",
                    release_speed = "Velocity and drag", drag = "Velocity and drag",
                    ind_vert_break = "Movement", horiz_break_arm = "Movement")
TRAIT_LABELS <- c(x0_arm = "Release side", extension = "Extension", z0 = "Release height",
                  ind_vert_break = "Sink (low IVB)", horiz_break_arm = "Arm-side run",
                  drag = "Drag", release_speed = "Velocity")
EFFECT_LABELS <- c(x0_arm = "Release side (arm)", z0 = "Release height", extension = "Extension",
                   release_speed = "Velocity", drag = "Drag", ind_vert_break = "Induced vertical break",
                   horiz_break_arm = "Arm-side break", plate_x = "Horizontal location",
                   zone_z = "Height in zone")
PITCH_TYPE_LABELS <- c(FF = "Four-seam", SI = "Sinker", FC = "Cutter", SL = "Slider", ST = "Sweeper",
                       CU = "Curveball", CH = "Changeup", FS = "Splitter")
EDGE_LABELS <- c(arm = "Arm", glove = "Glove", top = "Top", bottom = "Bottom")
VALDEZ_ID <- "664285"
VALDEZ_MAIN_TYPES <- c("SI", "CU", "CH")
TERM_PC <- "Pitch characteristics"
TERM_LT <- "Latent framing talent"
DECOMP_LEVELS <- c(unique(TRAIT_FAMILIES), "2026 baseline", TERM_LT)
COL <- c(blue = "#4F7CAC", red = "#F44A53", teal = "#5FB9B3", orange = "#FF8800", grey = "#999999")
DECOMP_COLORS <- c("Release point" = "#2A7F75", "Extension" = "#5DB9B0", "Velocity and drag" = "#F28E2B",
                   "Movement" = "#9FD8D1", "2026 baseline" = "#BDBDBD", "Latent framing talent" = "#F04B55")
# Strike-probability surface: average right-handed four-seamer to a right-handed batter, drawn
# on an average zone (center and half-height in feet).
SURFACE_COUNTS <- c("3-0", "0-0", "0-2")
DISPLAY_ZONE_MID <- 2.5
DISPLAY_ZONE_HALF <- 0.9

timed <- function(label, expr) {
  start <- Sys.time()
  value <- force(expr)
  message(sprintf("[%s] %s: %.1f min", format(Sys.time(), "%H:%M:%S"), label,
                  as.numeric(difftime(Sys.time(), start, units = "mins"))))
  invisible(value)
}

# Data acquisition

make_download_cluster <- function(workers = DOWNLOAD_WORKERS) parallel::makeCluster(workers)

download_year <- function(year, cl = NULL) {
  sabRmetrics::download_baseballsavant(start_date = paste0(year, "-01-01"),
                                       end_date = paste0(year, "-12-31"),
                                       game_type = "R", cl = cl)
}

# One regular season of Statcast pitches, downloaded once and cached.
fetch_statcast_season <- function(season, overwrite = FALSE, cl = NULL) {
  path <- file.path(DIR_DATA, sprintf("statcast_%d.rds", season))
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

fetch_statcast_seasons <- function(seasons = SEASONS, overwrite = FALSE) {
  cached <- file.exists(file.path(DIR_DATA, sprintf("statcast_%d.rds", seasons)))
  cl <- NULL
  if (overwrite || !all(cached)) {
    cl <- make_download_cluster()
    on.exit(parallel::stopCluster(cl), add = TRUE)
  }
  purrr::map(seasons, fetch_statcast_season, overwrite = overwrite, cl = cl) |> dplyr::bind_rows()
}

# ABS challenges in one game's play-by-play feed, one row per challenged pitch. A challenge is
# recorded on the pitch, or on the play when the plate appearance's last pitch was challenged.
no_challenges <- function() {
  data.frame(game_id = integer(), at_bat_number = integer(), pitch_number = integer(),
             is_overturned = logical())
}

parse_abs_challenges <- function(feed, game_id, review_type = ABS_REVIEW_TYPE) {
  rows <- list()
  for (play in feed$allPlays) {
    pitches <- Filter(function(e) isTRUE(e$isPitch), play$playEvents)
    for (i in seq_along(pitches)) {
      review <- pitches[[i]]$reviewDetails
      if (i == length(pitches) && is.null(review)) review <- play$reviewDetails
      if (is.null(review) || !identical(review$reviewType, review_type)) next
      rows[[length(rows) + 1]] <- data.frame(
        game_id = as.integer(game_id),
        at_bat_number = as.integer(play$about$atBatIndex) + 1L,
        pitch_number = as.integer(pitches[[i]]$pitchNumber),
        is_overturned = isTRUE(review$isOverturned))
    }
  }
  if (length(rows)) do.call(rbind, rows) else no_challenges()
}

fetch_game_challenges <- function(game_id) {
  url <- sprintf("https://statsapi.mlb.com/api/v1/game/%s/playByPlay", game_id)
  parse_abs_challenges(jsonlite::fromJSON(url, simplifyVector = FALSE), game_id)
}

# ABS challenges for a season's games, downloaded in parallel and cached.
fetch_abs_challenges <- function(season, game_ids, overwrite = FALSE) {
  path <- file.path(DIR_DATA, sprintf("abs_challenges_%d.rds", season))
  if (file.exists(path) && !overwrite) return(readRDS(path))
  if (season < ABS_FIRST_SEASON) return(no_challenges())
  cl <- make_download_cluster()
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterExport(cl, c("no_challenges", "parse_abs_challenges", "fetch_game_challenges",
                                "ABS_REVIEW_TYPE"))
  # Retry each game's feed a few times: a dropped request would silently lose its challenges.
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

# Baseball Savant's catcher and pitcher framing leaderboards, one CSV per type and season.
download_savant_framing <- function(seasons = SEASONS, overwrite = FALSE) {
  for (type in c("catcher", "pitcher")) for (season in seasons) {
    path <- file.path(DIR_SAVANT, sprintf("%s_%d.csv", type, season))
    if (file.exists(path) && !overwrite) next
    url <- sprintf(paste0("https://baseballsavant.mlb.com/leaderboard/catcher-framing?type=%s",
                          "&seasonStart=%d&seasonEnd=%d&team=&min=1&csv=true"), type, season, season)
    utils::download.file(url, path, quiet = TRUE)
  }
}

# Player names by MLBAM id from the MLB Stats API, cached.
fetch_player_names <- function(ids, path = PLAYER_NAMES_PATH) {
  ids <- unique(as.character(ids))
  cache <- if (file.exists(path)) {
    as.data.frame(readr::read_csv(path, col_types = "cc", progress = FALSE))
  } else data.frame(player_id = character(), name = character())
  missing <- setdiff(ids, cache$player_id)
  for (batch in split(missing, ceiling(seq_along(missing) / 150))) {
    url <- paste0("https://statsapi.mlb.com/api/v1/people?personIds=", paste(batch, collapse = ","))
    people <- jsonlite::fromJSON(url)$people
    if (length(people)) {
      cache <- rbind(cache, data.frame(player_id = as.character(people$id), name = people$fullName))
    }
  }
  if (length(missing)) readr::write_csv(cache, path)
  cache[cache$player_id %in% ids, ]
}

# Cleaning

# Called pitches with complete tracking, zone, and count data, with a strike indicator.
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

# Flip is_strike back to the umpire's initial call where an ABS challenge overturned it.
add_initial_call <- function(pitches, challenges) {
  keys <- c("game_id", "at_bat_number", "pitch_number")
  idx <- match(do.call(paste, lapply(keys, function(k) as.integer(pitches[[k]]))),
               do.call(paste, lapply(keys, function(k) as.integer(challenges[[k]]))))
  overturned <- challenges$is_overturned[idx] %in% TRUE
  pitches$is_strike <- ifelse(overturned, 1L - pitches$is_strike, pitches$is_strike)
  pitches
}

#' Move 2026 plate_x / plate_z from the middle to the front of the plate along each trajectory.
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

# Stance-based zone for each 2026 batter: their mean zone in their latest earlier season with
# enough pitches, or, for new batters, a linear map from the height-based ABS zone.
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

restate_abs_zone <- function(pitches, reference = NULL, first_season = ABS_FIRST_SEASON) {
  if (is.null(reference)) return(pitches)
  idx <- match(pitches$batter_id, reference$batter_id)
  move <- pitches$year >= first_season & !is.na(idx)
  pitches$strike_zone_top[move] <- reference$top[idx[move]]
  pitches$strike_zone_bottom[move] <- reference$bottom[idx[move]]
  pitches
}

# zone_z: height in half-zones from the zone's center; zone_edge_dist: signed distance (ft)
# to the zone edge, positive outside.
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

filter_border_pitches <- function(pitches, band = BORDER_BAND_FT) {
  dplyr::filter(pitches, abs(zone_edge_dist) <= band)
}

# Time (s) from y = 50 ft to depth y under Statcast's constant-acceleration fit.
time_from_y50 <- function(y, vy0, ay) {
  (-vy0 - sqrt(vy0^2 - 2 * ay * (STATCAST_Y0 - y))) / ay
}

# Re-anchor the trajectory at release and derive release point, break, and drag.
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

add_arm_side <- function(pitches) {
  hand_sign <- ifelse(pitches$pitch_hand == "R", -1, 1)
  dplyr::mutate(pitches, x0_arm = hand_sign * x0, horiz_break_arm = hand_sign * horiz_break)
}

add_count <- function(pitches) {
  pitches |>
    dplyr::filter(balls %in% 0:3, strikes %in% 0:2) |>
    dplyr::mutate(count = factor(paste(balls, strikes, sep = "-"), levels = COUNT_LEVELS),
                is_30 = as.integer(balls == 3 & strikes == 0))
}

add_pitch_type <- function(pitches, families = PITCH_TYPE_FAMILIES, groups = PITCH_GROUPS) {
  pitches |>
    dplyr::mutate(pitch_type = unname(families[pitch_type])) |>
    dplyr::filter(!is.na(pitch_type)) |>
    dplyr::mutate(pitch_group = factor(unname(groups[pitch_type]), levels = unique(groups)),
                  pitch_type = factor(pitch_type, levels = unique(families)))
}

clean_pitches <- function(pitches, challenges, zone_reference = NULL) {
  pitches |>
    filter_called_pitches() |>
    add_initial_call(challenges) |>
    restate_plate_depth() |>
    restate_abs_zone(zone_reference) |>
    add_zone_location() |>
    add_trajectory_features() |>
    add_arm_side() |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(GAM_CHARACTERISTICS), is.finite)) |>
    add_count() |>
    add_pitch_type() |>
    dplyr::mutate(season = as.integer(year))
}

# Clean every season in order (2026's zone needs the earlier seasons), keeping model columns only.
clean_all_seasons <- function(seasons = SEASONS) {
  keep <- c("season", "pitcher", "catcher", "batter_id", "is_strike", "count", "balls",
            "strikes", "is_30", "outs", "bat_side", "pitch_hand", "pitch_type", "pitch_group",
            "zone_edge_dist", "strike_zone_top", "strike_zone_bottom", GAM_CHARACTERISTICS)
  called <- list()
  for (season in sort(seasons)) {
    raw <- fetch_statcast_season(season)
    zone_reference <- NULL
    if (season >= ABS_FIRST_SEASON) {
      prior <- dplyr::bind_rows(called)
      zone_reference <- stance_zone_reference(prior[prior$season < ABS_FIRST_SEASON, ],
                                              raw[!is.na(raw$strike_zone_top), ])
      readr::write_csv(zone_reference,
                       file.path(DIR_TABLES, sprintf("stance_zone_reference_%d.csv", season)))
    }
    called[[as.character(season)]] <- clean_pitches(
      raw, challenges = fetch_abs_challenges(season, raw$game_id),
      zone_reference = zone_reference)[keep]
    rm(raw)
  }
  dplyr::bind_rows(called)
}

# Model
# a. mgcv::bam per pitch group: zone surfaces, pitch characteristics, pitcher and catcher
#    random intercepts. Fit on 2021-2025 framing opportunities.
# b. lme4::glmer with (a)'s log-odds (player terms excluded) as an offset: pitcher,
#    pitcher x pitch type, catcher, and catcher x pitch type random effects.

# lapply() over forked worker processes (serial on Windows). Stops if a worker errors or is
# killed (e.g. out of memory), which mclapply() otherwise only warns about.
par_lapply <- function(X, FUN, workers = MODEL_THREADS) {
  if (.Platform$OS.type == "windows" || workers <= 1 || length(X) <= 1) return(lapply(X, FUN))
  out <- suppressWarnings(
    parallel::mclapply(X, FUN, mc.cores = min(workers, length(X)), mc.preschedule = FALSE))
  failed <- vapply(out, function(o) is.null(o) || inherits(o, "try-error"), logical(1))
  if (any(failed)) {
    o <- out[[which(failed)[1]]]
    stop("parallel worker failed: ",
         if (is.null(o)) "no result (killed?)" else conditionMessage(attr(o, "condition")))
  }
  out
}

# Grouping factors and ordered contrast factors (by= smooths on an ordered factor fit one
# difference surface per level against the first).
prepare_gam_data <- function(pitches, pitch_types = levels(droplevels(pitches$pitch_type))) {
  pitches |>
    dplyr::mutate(
      pitcher = droplevels(pitcher),
      catcher = droplevels(catcher),
      pitch_type = factor(as.character(pitch_type), levels = pitch_types),
      pitcher_type = droplevels(interaction(pitcher, pitch_type, sep = ":")),
      catcher_type = droplevels(interaction(catcher, pitch_type, sep = ":")),
      hand_side = interaction(pitch_hand, bat_side, sep = ""),
      pitch_type_diff = factor(pitch_type, levels = pitch_types, ordered = TRUE),
      balls_diff = factor(balls, levels = 0:3, ordered = TRUE),
      strikes_diff = factor(strikes, levels = 0:2, ordered = TRUE),
      is_30_diff = factor(is_30, levels = 0:1, ordered = TRUE)
    )
}

# Zone surface per batter side with differences by balls, strikes, 3-0, and pitch type;
# smooth main effects of each characteristic; height x induced vertical break, height x
# speed, and plate_x x arm-side break by hand and side; pitcher and catcher intercepts.
framing_gam_formula <- function() {
  is_strike ~ bat_side + pitch_hand + count + pitch_type + outs +
    te(plate_x, zone_z, by = bat_side, k = c(10, 8)) +
    te(plate_x, zone_z, by = balls_diff, k = c(5, 5)) +
    te(plate_x, zone_z, by = strikes_diff, k = c(5, 5)) +
    te(plate_x, zone_z, by = is_30_diff, k = c(3, 3)) +
    te(plate_x, zone_z, by = pitch_type_diff, k = c(5, 5)) +
    s(x0_arm) + s(z0) + s(extension) + s(release_speed) + s(drag) +
    s(ind_vert_break) + s(horiz_break_arm) +
    ti(zone_z, ind_vert_break) + ti(zone_z, release_speed) +
    ti(plate_x, horiz_break_arm, by = hand_side) +
    s(pitcher, bs = "re") + s(catcher, bs = "re")
}

fit_framing_gam <- function(pitches, formula = framing_gam_formula(), threads = MODEL_THREADS) {
  mgcv::bam(formula, data = prepare_gam_data(pitches), family = stats::binomial(),
            method = "fREML", discrete = TRUE, nthreads = threads)
}

fit_framing_gams <- function(pitches, ...) {
  groups <- levels(droplevels(pitches$pitch_group))
  par_lapply(stats::setNames(groups, groups), function(g) {
    fit_framing_gam(pitches[pitches$pitch_group == g, ], ...)
  })
}

gam_pitch_types <- function(model) levels(model$model$pitch_type)

# Each pitch's strike log-odds from its group's pitch model without the player terms.
predict_pitch_log_odds <- function(gams, pitches) {
  by_group <- par_lapply(names(gams), function(g) {
    rows <- which(pitches$pitch_group == g)
    if (!length(rows)) return(list(rows = rows, eta = numeric()))
    m <- gams[[g]]
    data <- prepare_gam_data(pitches[rows, ], gam_pitch_types(m))
    # Player terms are excluded, but predict() still needs a valid level.
    data$pitcher <- factor(levels(m$model$pitcher)[1], levels = levels(m$model$pitcher))
    data$catcher <- factor(levels(m$model$catcher)[1], levels = levels(m$model$catcher))
    list(rows = rows, eta = as.numeric(stats::predict(m, newdata = data, type = "link",
                                                      exclude = c("s(pitcher)", "s(catcher)"))))
  })
  out <- rep(NA_real_, nrow(pitches))
  for (g in by_group) out[g$rows] <- g$eta
  out
}

fit_player_type_effects <- function(pitches, pitch_log_odds) {
  data <- prepare_gam_data(pitches)
  data$pitch_log_odds <- pitch_log_odds
  lme4::glmer(is_strike ~ 1 + offset(pitch_log_odds) + (1 | pitcher) + (1 | pitcher_type) +
                (1 | catcher) + (1 | catcher_type),
              data = data, family = stats::binomial(), nAGQ = 0,
              control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5)))
}

player_variance_components <- function(model) {
  vc <- as.data.frame(lme4::VarCorr(model))
  data.frame(term = vc$grp, sd = vc$sdcor, share_of_variance = vc$vcov / sum(vc$vcov))
}

# Change in log-odds and strike probability when `feature` is set to its group mean.
mean_substitution_effect <- function(model, pitches, feature, data = prepare_gam_data(pitches),
                                     eta = stats::predict(model, newdata = data, type = "link")) {
  counterfactual <- data
  counterfactual[[feature]] <- mean(data[[feature]])
  eta_cf <- stats::predict(model, newdata = counterfactual, type = "link")
  data.frame(feature = feature,
             delta_log_odds = unname(eta - eta_cf),
             delta_prob = unname(stats::plogis(eta) - stats::plogis(eta_cf)))
}

classification_metrics <- function(y, p) {
  r <- rank(p)
  n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))
  data.frame(n = length(y),
             log_loss = -mean(y * log(p) + (1 - y) * log(1 - p)),
             brier = mean((y - p)^2),
             auc = (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0))
}

# Add a player-effects model's intercept and random effects (0 for unseen players).
add_player_effects <- function(model, pitches, pitch_log_odds) {
  data <- prepare_gam_data(pitches)
  re <- lme4::ranef(model)
  total <- pitch_log_odds + unname(lme4::fixef(model)[1])
  for (group in c("pitcher", "pitcher_type", "catcher", "catcher_type")) {
    effect <- re[[group]][["(Intercept)"]][match(as.character(data[[group]]), rownames(re[[group]]))]
    total <- total + ifelse(is.na(effect), 0, effect)
  }
  total
}

# Count values and framing runs
# v(c): mean linear weight of plate-appearance outcomes over PAs passing through count c
# (batter's runs). Framing runs are from the defense's side (positive = runs saved).

plate_appearances <- function(pitches) {
  pitches |>
    dplyr::arrange(game_id, event_index, pitch_number) |>
    dplyr::summarise(
      outcome = dplyr::last(events), inning = inning[1], half = half_inning[1],
      state = paste0(outs[1], ":", +!is.na(pre_runner_1b_id[1]), +!is.na(pre_runner_2b_id[1]),
                     +!is.na(pre_runner_3b_id[1])),
      score = bat_score[1], runs_on_play = dplyr::last(post_bat_score) - bat_score[1],
      .by = c(game_id, event_index)
    ) |>
    dplyr::mutate(runs_to_end = max(score + runs_on_play) - score,
                  next_state = dplyr::lead(state), .by = c(game_id, inning, half))
}

# Linear weights: mean change in run expectancy (innings 1-8) plus runs scored.
linear_weights <- function(pas) {
  re <- with(dplyr::filter(pas, inning <= 8), tapply(runs_to_end, state, mean))
  lw <- pas |>
    dplyr::filter(!is.na(outcome)) |>
    dplyr::mutate(lw = dplyr::coalesce(re[next_state], 0) - re[state] + runs_on_play) |>
    dplyr::summarise(lw = mean(lw), .by = outcome)
  setNames(lw$lw, lw$outcome)
}

# Count values for every count, with 4-ball counts as a walk and 3-strike counts as a strikeout.
count_values <- function(pitches) {
  pas <- plate_appearances(pitches)
  lw <- linear_weights(pas)
  live <- pitches |>
    dplyr::distinct(game_id, event_index, balls, strikes) |>
    dplyr::inner_join(dplyr::select(pas, game_id, event_index, outcome), by = c("game_id", "event_index")) |>
    dplyr::filter(outcome %in% setdiff(names(lw), NON_PITCH_OUTCOMES)) |>
    dplyr::summarise(value = mean(lw[outcome]), n = dplyr::n(), .by = c(balls, strikes)) |>
    dplyr::transmute(count = paste(balls, strikes, sep = "-"), value, n)
  ending <- data.frame(count = c(paste(4, 0:2, sep = "-"), paste(0:3, 3, sep = "-")),
                       value = unname(lw[c(rep("walk", 3), rep("strikeout", 4))]))
  dplyr::bind_rows(live, ending) |> dplyr::arrange(count)
}

# Run value of a strike over a ball: v(c + ball) - v(c + strike).
strike_run_value <- function(count, values = COUNT_VALUES) {
  bs <- matrix(as.integer(unlist(strsplit(as.character(count), "-"))), ncol = 2, byrow = TRUE)
  unname(values[paste(bs[, 1] + 1, bs[, 2], sep = "-")] - values[paste(bs[, 1], bs[, 2] + 1, sep = "-")])
}

strike_prob_to_runs <- function(delta_prob, count, values = COUNT_VALUES) {
  delta_prob * strike_run_value(count, values)
}

# Runs each pitch's pitcher or catcher adds: the change in strike probability from removing
# that player's overall and pitch-type effects, valued at the pitch's count.
player_framing_runs <- function(model, pitches, player) {
  data <- prepare_gam_data(pitches)
  re <- lme4::ranef(model)
  own <- 0
  for (group in c(player, paste0(player, "_type"))) {
    effect <- re[[group]][["(Intercept)"]][match(as.character(data[[group]]), rownames(re[[group]]))]
    own <- own + ifelse(is.na(effect), 0, effect)
  }
  eta <- stats::predict(model, type = "link")
  strike_prob_to_runs(stats::plogis(eta) - stats::plogis(eta - own), data$count)
}

# Framing runs summed by `by`, with opportunities and runs per 1,000, for groups with at
# least `min_pitches`.
framing_leaderboard <- function(pitches, runs, by, min_pitches) {
  player <- intersect(c("pitcher", "catcher"), by)
  pitches$framing_runs <- runs
  out <- pitches |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(n_pitches = dplyr::n(), framing_runs = sum(framing_runs), .groups = "drop") |>
    dplyr::mutate(runs_per_1000 = 1000 * framing_runs / n_pitches) |>
    dplyr::filter(n_pitches >= min_pitches) |>
    dplyr::rename(player_id = dplyr::all_of(player)) |>
    dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.character))
  if ("season" %in% by) out <- dplyr::arrange(out, dplyr::desc(season), dplyr::desc(framing_runs))
  else out <- dplyr::arrange(out, dplyr::desc(framing_runs))
  as.data.frame(out)
}

# Correlation of each player's runs per 1,000 in consecutive seasons.
leaderboard_stability <- function(board) {
  seasons <- sort(unique(board$season))
  do.call(rbind, lapply(seasons[-1], function(s) {
    pair <- merge(board[board$season == s - 1, c("player_id", "runs_per_1000")],
                  board[board$season == s, c("player_id", "runs_per_1000")], by = "player_id")
    data.frame(season = s, n_players = nrow(pair),
               cor = if (nrow(pair) > 2) stats::cor(pair[[2]], pair[[3]]) else NA_real_)
  }))
}

add_player_names <- function(board, names = fetch_player_names(board$player_id)) {
  board$name <- names$name[match(board$player_id, names$player_id)]
  board[c("player_id", "name", setdiff(names(board), c("player_id", "name")))]
}

# Comparison with Baseball Savant to validate

# Savant framing leaderboards as player_id, season, savant_pitches, savant_runs (runs saved).
read_savant_framing <- function(type, dir = DIR_SAVANT) {
  files <- list.files(dir, pattern = sprintf("^%s_[0-9]{4}[.]csv$", type), full.names = TRUE)
  do.call(rbind, lapply(files, function(f) {
    x <- readr::read_csv(f, show_col_types = FALSE, progress = FALSE)
    data.frame(player_id = as.character(x$id),
               season = as.integer(sub(".*_([0-9]{4})[.]csv$", "\\1", f)),
               savant_pitches = x$pitches, savant_runs = x$rv_tot)
  }))
}

join_reference <- function(board, reference) merge(board, reference, by = c("player_id", "season"))

# Pearson and Spearman correlation with Savant, and overlap of the top `top_n`, by season and overall.
reference_agreement <- function(joined, top_n = 10) {
  summarize <- function(x, season) {
    k <- min(top_n, nrow(x))
    top_ours <- x$player_id[order(-x$framing_runs)][seq_len(k)]
    top_ref <- x$player_id[order(-x$savant_runs)][seq_len(k)]
    data.frame(season = season, n_players = nrow(x),
               pearson = stats::cor(x$framing_runs, x$savant_runs),
               spearman = stats::cor(x$framing_runs, x$savant_runs, method = "spearman"),
               top_overlap = length(intersect(top_ours, top_ref)) / k)
  }
  rbind(do.call(rbind, lapply(split(joined, joined$season), function(x) summarize(x, as.character(x$season[1])))),
        summarize(joined, "all"))
}

# Figures

FIG_COLORS <- c(series = "#2a78d6", saved = "#2a78d6", cost = "#e34948",
                text = "#0b0b0b", muted = "#52514e", grid = "#e7e6e2", surface = "#fcfcfb")

theme_framing <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = FIG_COLORS[["surface"]], color = NA),
      panel.grid.major = ggplot2::element_line(color = FIG_COLORS[["grid"]], linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      text = ggplot2::element_text(color = FIG_COLORS[["text"]]),
      axis.text = ggplot2::element_text(color = FIG_COLORS[["muted"]]),
      plot.subtitle = ggplot2::element_text(color = FIG_COLORS[["muted"]]),
      plot.caption = ggplot2::element_text(color = FIG_COLORS[["muted"]], hjust = 0),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      legend.position = "top", legend.justification = "left",
      plot.title.position = "plot", plot.caption.position = "plot")
}

plot_variance_components <- function(components) {
  labels <- c(catcher = "Catcher (overall)", pitcher = "Pitcher (overall)",
              pitcher_type = "Pitcher x pitch type", catcher_type = "Catcher x pitch type")
  components$label <- factor(labels[components$term], levels = rev(labels[components$term[order(-components$share_of_variance)]]))
  ggplot2::ggplot(components, ggplot2::aes(share_of_variance, label)) +
    ggplot2::geom_col(width = 0.6, fill = FIG_COLORS[["series"]]) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", 100 * share_of_variance)),
                       hjust = -0.2, size = 3.5, color = FIG_COLORS[["text"]]) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"),
                                expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(title = "Player-effect variance by term",
                  subtitle = "Share of player-effect variance (log-odds), 2021-2025",
                  x = NULL, y = NULL) +
    theme_framing() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

save_figure <- function(plot, name, width = 7, height = 5) {
  ggplot2::ggsave(file.path(DIR_FIGURES, name), plot, width = width, height = height, dpi = 200)
}

# Pitch characteristic runs and the Valdez case study

# Zone edge each border pitch is nearest: arm or glove side, top or bottom.
add_edge <- function(pitches) {
  arm_sign <- ifelse(pitches$pitch_hand == "R", -1, 1)
  half <- (pitches$strike_zone_top - pitches$strike_zone_bottom) / 2
  side <- abs(ZONE_HALF_WIDTH - abs(pitches$plate_x)) < abs(half + BALL_RADIUS_FT - abs(pitches$zone_z) * half)
  pitches$edge <- ifelse(side, ifelse(pitches$plate_x * arm_sign > 0, "arm", "glove"),
                         ifelse(pitches$zone_z > 0, "top", "bottom"))
  pitches
}

stuff_trait_means <- function(train) {
  dplyr::summarise(train, dplyr::across(dplyr::all_of(STUFF_TRAITS), mean), .by = pitch_type)
}

# Runs from setting all seven characteristics to the pitch type's mean (`all`), split exactly by
# characteristic. No model term involves two characteristics, so the log-odds changes add up;
# each characteristic gets its share of the joint probability change.
stuff_split <- function(gams, pitches, means, eta = predict_pitch_log_odds(gams, pitches)) {
  idx <- match(as.character(pitches$pitch_type), as.character(means$pitch_type))
  predict_cf <- function(vars) {
    for (v in vars) pitches[[v]] <- means[[v]][idx]
    predict_pitch_log_odds(gams, pitches)
  }
  p <- stats::plogis(eta)
  deta <- eta - predict_cf(STUFF_TRAITS)
  dp <- p - stats::plogis(eta - deta)
  slope <- ifelse(abs(deta) < 1e-8, p * (1 - p), dp / deta)
  out <- data.frame(all = strike_prob_to_runs(dp, pitches$count))
  for (v in STUFF_TRAITS) out[[v]] <- strike_prob_to_runs((eta - predict_cf(v)) * slope, pitches$count)
  out
}

# Pitch characteristic runs summed by `by`; `stuff_runs` is centered so the average 2026 pitch of
# each type scores zero, `stuff_runs_raw` keeps the 2021-2025 baseline.
summarise_stuff <- function(pitches, by) {
  pitches |>
    dplyr::summarise(n = dplyr::n(), stuff_runs = sum(stuff_runs), stuff_runs_raw = sum(stuff_runs_raw),
                     .by = dplyr::all_of(by)) |>
    dplyr::rename(player_id = pitcher) |>
    dplyr::mutate(dplyr::across(dplyr::where(is.factor), as.character)) |>
    as.data.frame()
}

# 2026 pitcher leaderboard with both sources, ranked by latent framing talent.
two_source_board <- function(board, stuff) {
  out <- merge(board[board$season == HOLDOUT_SEASON, ], stuff[c("player_id", "stuff_runs")], by = "player_id")
  out$rank <- as.integer(rank(-out$framing_runs))
  out$stuff_rank <- as.integer(rank(-out$stuff_runs))
  out[order(out$rank), ]
}

# Stage-1 strike probability over a location grid for an average right-handed four-seamer to a
# right-handed batter, by count.
strike_surface <- function(gam, train, counts = SURFACE_COUNTS) {
  ff <- train[train$pitch_type == "FF" & train$pitch_hand == "R", ]
  grid <- expand.grid(plate_x = seq(-1.4, 1.4, length.out = 113), zone_z = seq(-1.9, 1.9, length.out = 153),
                      count_label = counts, stringsAsFactors = FALSE)
  for (v in STUFF_TRAITS) grid[[v]] <- mean(ff[[v]])
  grid <- dplyr::mutate(grid, balls = as.integer(substr(count_label, 1, 1)),
                        strikes = as.integer(substr(count_label, 3, 3)), is_30 = as.integer(count_label == "3-0"),
                        count = factor(count_label, levels = COUNT_LEVELS), outs = 0L,
                        bat_side = factor("R", levels = c("L", "R")), pitch_hand = bat_side,
                        pitch_type = "FF", pitch_group = "fastball", pitcher = ff$pitcher[1], catcher = ff$catcher[1])
  grid$p <- stats::plogis(predict_pitch_log_odds(list(fastball = gam), grid))
  grid[c("plate_x", "zone_z", "count_label", "p")]
}

# One pitcher-season's framing runs by pitch type, split into pitch characteristics (by family,
# plus the 2026 re-centering) and latent framing talent. Types under `min_n` pitches pool into
# "Other", whose talent is the season total minus the listed types. Long: pitch_type, n, component, runs.
pitch_type_decomposition <- function(pitch_parts, stuff_type, talent_type, talent_total,
                                     player_id, season, min_n = MIN_FRAMING_OPPS_TYPE) {
  n <- dplyr::count(pitch_parts, pitch_type)
  group <- function(pt) ifelse(pt %in% n$pitch_type[n$n >= min_n], pt, "Other")
  traits <- pitch_parts |>
    tidyr::pivot_longer(dplyr::all_of(names(TRAIT_FAMILIES)), names_to = "trait", values_to = "runs") |>
    dplyr::transmute(pitch_type, component = TRAIT_FAMILIES[trait], runs)
  stuff <- stuff_type[stuff_type$player_id == player_id, ]
  centering <- data.frame(pitch_type = stuff$pitch_type, component = "2026 baseline",
                          runs = stuff$stuff_runs - stuff$stuff_runs_raw)
  talent <- talent_type[talent_type$player_id == player_id & talent_type$season == season &
                          talent_type$pitch_type %in% n$pitch_type, ]
  talent <- data.frame(pitch_type = c(talent$pitch_type, "Other"), component = TERM_LT,
                       runs = c(talent$framing_runs, talent_total - sum(talent$framing_runs)))
  n$pitch_type <- group(n$pitch_type)
  dplyr::bind_rows(traits, centering, talent) |>
    dplyr::mutate(pitch_type = group(pitch_type)) |>
    dplyr::summarise(runs = sum(runs), .by = c(pitch_type, component)) |>
    dplyr::left_join(dplyr::summarise(n, n = sum(n), .by = pitch_type), by = "pitch_type") |>
    dplyr::mutate(component = factor(component, DECOMP_LEVELS)) |>
    dplyr::arrange(pitch_type == "Other", dplyr::desc(n), component)
}

# One row per pitch type plus "All": pitch characteristic, talent and total runs.
decomposition_summary <- function(dec) {
  wide <- dec |>
    dplyr::mutate(part = ifelse(component == TERM_LT, "talent", "stuff")) |>
    dplyr::summarise(runs = sum(runs), .by = c(pitch_type, n, part)) |>
    tidyr::pivot_wider(names_from = part, values_from = runs) |>
    dplyr::mutate(total = stuff + talent)
  dplyr::bind_rows(wide, dplyr::summarise(wide, pitch_type = "All", dplyr::across(c(n, stuff, talent, total), sum)))
}

# Called-strike rate minus the stage-1 expectation by pitch type and edge, net of the league's
# gap on that edge, in percentage points.
edge_gap_by_type <- function(pitch_parts, league) {
  league_gap <- with(league, stats::setNames(strike - expected, edge))
  pitch_parts |>
    dplyr::summarise(n = dplyr::n(), gap = mean(is_strike - expected), .by = c(pitch_type, edge)) |>
    dplyr::mutate(pts = 100 * (gap - unname(league_gap[edge])))
}

# A pitcher's latent framing talent runs by pitch type (columns) and season (rows).
talent_by_season <- function(talent_type, player_id) {
  talent_type[talent_type$player_id == player_id, ] |>
    dplyr::select(season, pitch_type, framing_runs) |>
    tidyr::pivot_wider(names_from = pitch_type, values_from = framing_runs) |>
    dplyr::arrange(season)
}

# Spearman-Brown: the reliability r observed at n0 pitches, projected to n.
spearman_brown <- function(r, n0, n) (n / n0) * r / (1 + (n / n0 - 1) * r)

# Paper charts

theme_paper <- function(base_size = 9) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom",
                   plot.title = ggplot2::element_text(face = "bold", size = base_size + 1))
}

# Stage-1 strike probability by count, with the 50% contour, the rulebook zone and the framing band.
plot_strike_surface <- function(surface) {
  surface$z <- DISPLAY_ZONE_MID + surface$zone_z * DISPLAY_ZONE_HALF
  surface$panel <- factor(paste(surface$count_label, "count"), paste(SURFACE_COUNTS, "count"))
  zones <- do.call(rbind, lapply(c(0, BORDER_BAND_FT, -BORDER_BAND_FT), function(d) {
    data.frame(xmin = -ZONE_HALF_WIDTH - d, xmax = ZONE_HALF_WIDTH + d, band = d != 0,
               ymin = DISPLAY_ZONE_MID - DISPLAY_ZONE_HALF - BALL_RADIUS_FT - d,
               ymax = DISPLAY_ZONE_MID + DISPLAY_ZONE_HALF + BALL_RADIUS_FT + d)
  }))
  ggplot2::ggplot(surface, ggplot2::aes(plate_x, z)) +
    ggplot2::geom_raster(ggplot2::aes(fill = p)) +
    ggplot2::geom_contour(ggplot2::aes(z = p), breaks = 0.5, colour = COL[["red"]], linewidth = 0.9) +
    ggplot2::geom_rect(data = zones, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, linetype = band),
                       inherit.aes = FALSE, fill = NA, colour = "black") +
    ggplot2::scale_fill_gradientn(colours = c("#FFFFFF", "#CFE0F1", COL[["blue"]], "#0B5394"), limits = c(0, 1),
                                  name = "P(called strike)") +
    ggplot2::scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dashed"), guide = "none") +
    ggplot2::facet_wrap(~panel) +
    ggplot2::coord_equal(xlim = c(-1.4, 1.4), ylim = DISPLAY_ZONE_MID + c(-1.65, 1.65), expand = FALSE) +
    ggplot2::labs(x = "Horizontal location (ft, catcher's view)", y = "Height (ft)") +
    theme_paper(11) + ggplot2::theme(legend.position = "right")
}

# Facet label with each panel's correlation: "Catchers (r = 0.90, n = 56)".
facet_r_labels <- function(d, x, y) {
  r <- vapply(split(d, d$player), function(g) stats::cor(g[[x]], g[[y]]), numeric(1))
  n <- table(d$player)
  stats::setNames(sprintf("%ss (r = %.2f, n = %d)", tools::toTitleCase(names(r)), r, as.integer(n[names(r)])), names(r))
}

# Savant comparison for `season` with pitcher runs as total framing: latent talent + pitch characteristic runs.
savant_with_total <- function(comparison, lb, season = HOLDOUT_SEASON) {
  p <- merge(comparison$pitcher[comparison$pitcher$season == season, ], lb[c("player_id", "stuff_runs")], by = "player_id")
  p$framing_runs <- p$framing_runs + p$stuff_runs
  list(catcher = comparison$catcher[comparison$catcher$season == season, ], pitcher = p)
}

# Our season framing runs against Baseball Savant's, catchers and pitchers (pitchers as total framing).
plot_savant <- function(comparison, season) {
  d <- dplyr::bind_rows(lapply(comparison, function(x) x[x$season == season, c("framing_runs", "savant_runs")]),
                        .id = "player")
  ggplot2::ggplot(d, ggplot2::aes(savant_runs, framing_runs)) +
    ggplot2::geom_abline(linetype = "dashed", colour = "grey60") +
    ggplot2::geom_point(colour = COL[["blue"]], alpha = 0.6, size = 1) +
    ggplot2::facet_wrap(~player, scales = "free",
                        labeller = ggplot2::as_labeller(facet_r_labels(d, "savant_runs", "framing_runs"))) +
    ggplot2::labs(x = sprintf("Savant framing runs, %d", season), y = sprintf("Our framing runs, %d", season)) +
    theme_paper()
}

# Runs per 1,000 opportunities in season `to - 1` against `to`, for players in both seasons.
plot_season_pairs <- function(boards, to) {
  d <- dplyr::bind_rows(lapply(boards[c("catcher", "pitcher")], function(lb) {
    merge(lb[lb$season == to - 1, c("player_id", "runs_per_1000")], lb[lb$season == to, c("player_id", "runs_per_1000")],
          by = "player_id", suffixes = c("_prev", "_now"))
  }), .id = "player")
  ggplot2::ggplot(d, ggplot2::aes(runs_per_1000_prev, runs_per_1000_now)) +
    ggplot2::geom_point(colour = COL[["blue"]], alpha = 0.5, size = 0.9) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "black", linewidth = 0.5) +
    ggplot2::facet_wrap(~player, scales = "free",
                        labeller = ggplot2::as_labeller(facet_r_labels(d, "runs_per_1000_prev", "runs_per_1000_now"))) +
    ggplot2::labs(x = sprintf("Runs per 1,000, %d", to - 1), y = sprintf("Runs per 1,000, %d", to)) +
    theme_paper()
}

# Spearman-Brown curves from each group's year-to-year r at its median season sample, with the
# pitcher read off at the catcher's sample.
plot_reliability <- function(r, n, max_n = 2000) {
  grid <- seq(25, max_n, by = 25)
  d <- rbind(data.frame(player = "Pitcher", n = grid, r = spearman_brown(r[["pitcher"]], n[["pitcher"]], grid)),
             data.frame(player = "Catcher", n = grid, r = spearman_brown(r[["catcher"]], n[["catcher"]], grid)))
  pts <- data.frame(player = c("Pitcher", "Catcher", "Pitcher"), n = c(n[["pitcher"]], n[["catcher"]], n[["catcher"]]),
                    r = c(r[["pitcher"]], r[["catcher"]], spearman_brown(r[["pitcher"]], n[["pitcher"]], n[["catcher"]])))
  ggplot2::ggplot(d, ggplot2::aes(n, r, colour = player, linetype = player)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(data = pts, size = 2) +
    ggplot2::annotate("text", x = pts$n[3], y = pts$r[3] + 0.13, label = sprintf("Pitcher at a catcher's\nsample: r = %.2f", pts$r[3]),
                      colour = COL[["red"]], size = 2.6, hjust = 0.6) +
    ggplot2::scale_colour_manual(values = c(Pitcher = COL[["blue"]], Catcher = "grey55")) +
    ggplot2::scale_linetype_manual(values = c(Pitcher = "solid", Catcher = "dashed")) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(x = "Framing opportunities per season", y = "Year-to-year correlation", colour = NULL, linetype = NULL) +
    theme_paper() + ggplot2::theme(legend.position = c(0.75, 0.15))
}

# Top and bottom `n` pitchers by latent framing talent, pitch characteristic runs stacked on
# talent and a dot at the total.
plot_two_sources <- function(lb, n = 8) {
  d <- rbind(utils::head(lb, n), utils::tail(lb, n))
  d$label <- factor(sprintf("%s (#%d)", d$name, d$rank), rev(sprintf("%s (#%d)", d$name, d$rank)))
  base <- ifelse(sign(d$stuff_runs) == sign(d$framing_runs), d$framing_runs, 0)
  bars <- rbind(
    data.frame(label = d$label, part = ifelse(d$framing_runs >= 0, "talent_pos", "talent_neg"),
               xmin = pmin(0, d$framing_runs), xmax = pmax(0, d$framing_runs)),
    data.frame(label = d$label, part = "pc", xmin = pmin(base, base + d$stuff_runs), xmax = pmax(base, base + d$stuff_runs)))
  bars$y <- as.numeric(bars$label)
  ggplot2::ggplot(bars) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - 0.32, ymax = y + 0.32, fill = part)) +
    ggplot2::geom_point(data = d, ggplot2::aes(framing_runs + stuff_runs, as.numeric(label), shape = "Total"), size = 1.6) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40") +
    ggplot2::geom_hline(yintercept = n + 0.5, linetype = "dashed", colour = "grey75") +
    ggplot2::scale_y_continuous(breaks = seq_along(levels(d$label)), labels = levels(d$label), expand = c(0.01, 0)) +
    ggplot2::scale_fill_manual(values = c(talent_pos = COL[["blue"]], talent_neg = COL[["red"]], pc = COL[["teal"]]),
                               breaks = c("talent_pos", "talent_neg", "pc"),
                               labels = c(paste(TERM_LT, "(+)"), paste(TERM_LT, "(-)"), TERM_PC)) +
    ggplot2::scale_shape_manual(values = c(Total = 16)) +
    ggplot2::labs(x = "2026 runs (+ = runs saved)", y = NULL, fill = NULL, shape = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, order = 1), shape = ggplot2::guide_legend(order = 2)) +
    theme_paper() + ggplot2::theme(legend.text = ggplot2::element_text(size = 7), legend.box = "horizontal",
                                   legend.key.size = ggplot2::unit(8, "pt"))
}

# Pitch characteristic runs against latent framing talent runs, one point per pitcher.
plot_sources_scatter <- function(lb, highlight = VALDEZ_ID) {
  h <- lb[lb$player_id == highlight, ]
  ggplot2::ggplot(lb, ggplot2::aes(stuff_runs, framing_runs)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey85") + ggplot2::geom_vline(xintercept = 0, colour = "grey85") +
    ggplot2::geom_point(colour = COL[["blue"]], alpha = 0.55, size = 1) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey50", linetype = "dashed", linewidth = 0.5) +
    ggplot2::geom_point(data = h, colour = COL[["red"]], size = 2.4) +
    ggplot2::annotate("text", x = h$stuff_runs, y = h$framing_runs + 0.3, label = h$name, colour = COL[["red"]],
                      hjust = 1, size = 2.8, fontface = "bold") +
    ggplot2::annotate("text", x = min(lb$stuff_runs), y = max(lb$framing_runs), hjust = 0, size = 2.8,
                      label = sprintf("r = %.2f (n = %d)", stats::cor(lb$stuff_runs, lb$framing_runs), nrow(lb))) +
    ggplot2::labs(x = "2026 pitch characteristic runs", y = paste("2026", tolower(TERM_LT), "runs")) +
    theme_paper()
}

# Waterfall steps of one pitcher-season: pitch characteristic runs by trait and the 2026 re-centering.
waterfall_steps <- function(pitch_parts, stuff_type, player_id = VALDEZ_ID) {
  traits <- sort(colSums(pitch_parts[names(TRAIT_LABELS)]), decreasing = TRUE)
  st <- stuff_type[stuff_type$player_id == player_id, ]
  c(stats::setNames(traits, TRAIT_LABELS[names(traits)]), "2026 baseline" = sum(st$stuff_runs - st$stuff_runs_raw))
}

# Waterfall of the steps, their total, latent framing talent, and net framing.
plot_waterfall <- function(steps, talent) {
  pc <- sum(steps)
  end <- cumsum(steps)
  d <- data.frame(label = c(names(steps), paste(TERM_PC, "total"), TERM_LT, "Total framing"),
                  start = c(end - steps, 0, pc, 0), end = c(end, pc, pc + talent, pc + talent),
                  value = c(steps, pc, talent, pc + talent))
  d$fill <- ifelse(d$label == TERM_LT, "red", ifelse(d$label == "Total framing", "grey", ifelse(d$value >= 0, "teal", "orange")))
  d$x <- seq_len(nrow(d))
  ggplot2::ggplot(d) +
    ggplot2::geom_rect(ggplot2::aes(xmin = x - 0.32, xmax = x + 0.32, ymin = pmin(start, end), ymax = pmax(start, end), fill = fill)) +
    ggplot2::geom_text(ggplot2::aes(x, pmax(start, end) + 0.12, label = sprintf("%+.2f", value), colour = value < 0),
                       size = 2.6, fontface = "bold") +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_vline(xintercept = length(steps) + 0.5, linetype = "dashed", colour = "grey75") +
    ggplot2::scale_fill_manual(values = COL, guide = "none") +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "black", `TRUE` = COL[["red"]]), guide = "none") +
    ggplot2::scale_x_continuous(breaks = d$x, labels = d$label) +
    ggplot2::labs(x = NULL, y = "2026 framing runs") +
    theme_paper() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1),
                                   panel.grid.major.x = ggplot2::element_blank())
}

# One pitcher's pitch characteristic runs by edge (left) and strikes vs expected, net of the
# league, by edge (right).
plot_edges <- function(pitch_parts, league) {
  g <- edge_gap_by_type(transform(pitch_parts, pitch_type = "All"), league)
  pc <- dplyr::summarise(pitch_parts, value = sum(all), .by = edge)
  d <- rbind(data.frame(edge = pc$edge, value = pc$value, panel = "Pitch characteristic runs"),
             data.frame(edge = g$edge, value = g$pts, panel = "Strikes vs expected (pts)"))
  d$edge <- factor(EDGE_LABELS[d$edge], EDGE_LABELS)
  d$fill <- ifelse(d$panel == "Pitch characteristic runs", "teal", ifelse(d$value >= 0, "blue", "red"))
  ggplot2::ggplot(d, ggplot2::aes(edge, value, fill = fill)) +
    ggplot2::geom_col(width = 0.6) + ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(panel == "Pitch characteristic runs", sprintf("%+.2f", value), sprintf("%+.0f", value)),
                                    vjust = ifelse(value >= 0, -0.3, 1.2)), size = 2.6) +
    ggplot2::facet_wrap(~panel, scales = "free_y") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.15)) +
    ggplot2::scale_fill_manual(values = COL, guide = "none") +
    ggplot2::labs(x = NULL, y = NULL) + theme_paper()
}

# Stacked bars of a decomposition by pitch type, with a dot at each type's net total.
plot_type_decomposition <- function(dec) {
  name <- ifelse(dec$pitch_type %in% names(PITCH_TYPE_LABELS), PITCH_TYPE_LABELS[dec$pitch_type], dec$pitch_type)
  dec$label <- sprintf("%s\n(n = %d)", name, dec$n)
  dec$label <- factor(dec$label, unique(dec$label))
  totals <- dplyr::summarise(dec, runs = sum(runs), .by = label)
  ggplot2::ggplot(dec, ggplot2::aes(label, runs)) +
    ggplot2::geom_col(ggplot2::aes(fill = component), width = 0.6) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_point(data = totals, size = 2.6) +
    ggplot2::geom_label(data = totals, ggplot2::aes(label = sprintf("%+.2f", runs)),
                        nudge_x = 0.42, size = 3, linewidth = 0, fill = "white") +
    ggplot2::scale_fill_manual(values = DECOMP_COLORS, drop = FALSE) +
    ggplot2::labs(x = NULL, y = "2026 framing runs (+ = runs saved)", fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "right", panel.grid.major.x = ggplot2::element_blank())
}

# Paper tables and numbers

# Table 1: AUC and log loss of the pitch model with and without player effects, and 2026
# correlation with Savant (pitchers as total framing).
validation_table <- function(metrics, agreement, r_pitcher_total) {
  m <- function(stat, key) metrics[[stat]][paste(metrics$sample, metrics$predictors) == key]
  r26 <- with(agreement[agreement$season == as.character(HOLDOUT_SEASON), ], stats::setNames(pearson, player))
  data.frame(check = c("AUC, 2021-25 (training)", "AUC, 2026 holdout", "Log loss, 2026 holdout",
                       "Catcher runs vs Savant, r", "Pitcher total runs vs Savant, r"),
             pitch_model = c(m("auc", "train pitch"), m("auc", "holdout pitch"), m("log_loss", "holdout pitch"), NA, NA),
             pitch_players = c(m("auc", "train pitch + players"), m("auc", "holdout pitch + players"),
                               m("log_loss", "holdout pitch + players"), r26[["catcher"]], r_pitcher_total))
}

# Table 2: runs per 1,000 pitches moved by each characteristic, by pitch group.
effects_table <- function(effects) {
  effects |>
    dplyr::transmute(characteristic = EFFECT_LABELS[feature], pitch_group, runs = 1000 * mean_abs_delta_runs) |>
    tidyr::pivot_wider(names_from = pitch_group, values_from = runs)
}

# Table 3: Valdez 2026 runs by source and pitch type, and strikes vs expected by edge (pts).
valdez_table <- function(dec_sum, gaps) {
  t <- dec_sum[dec_sum$pitch_type %in% c(VALDEZ_MAIN_TYPES, "Other", "All"), ]
  edges <- tidyr::pivot_wider(gaps[c("pitch_type", "edge", "pts")], names_from = edge, values_from = pts)
  t <- dplyr::left_join(t, edges, by = "pitch_type")
  t$pitch_type <- ifelse(t$pitch_type %in% names(PITCH_TYPE_LABELS), PITCH_TYPE_LABELS[t$pitch_type], t$pitch_type)
  as.data.frame(t[c("pitch_type", "n", "stuff", "talent", "total", names(EDGE_LABELS))])
}

# Every number quoted in the paper's text, by name.
paper_numbers <- function(fit, savant, paper) {
  v <- fit$variance; opps <- fit$opps; eff <- fit$effects; lb <- paper$lb2026; boards <- fit$boards
  sd_of <- function(term) v$sd[v$term == term]
  share <- function(terms) 100 * sum(v$share_of_variance[v$term %in% terms])
  agree <- savant$agreement
  r26 <- with(agree[agree$season == as.character(HOLDOUT_SEASON), ], stats::setNames(pearson, player))
  r_train_c <- range(agree$pearson[agree$player == "catcher" & agree$season %in% as.character(TRAIN_SEASONS)])
  m26 <- merge(savant$comparison$pitcher[savant$comparison$pitcher$season == HOLDOUT_SEASON, ],
               lb[c("player_id", "stuff_runs")], by = "player_id")
  yoy <- with(fit$stability[fit$stability$season == HOLDOUT_SEASON, ], stats::setNames(cor, player))
  n26 <- sapply(boards[c("pitcher", "catcher")], function(b) stats::median(b$n_pitches[b$season == HOLDOUT_SEASON]))
  sd26 <- sapply(boards[c("pitcher", "catcher")], function(b) stats::sd(b$framing_runs[b$season == HOLDOUT_SEASON]))
  is_loc <- eff$feature %in% c("plate_x", "zone_z")
  total <- lb$framing_runs + lb$stuff_runs
  move <- abs(rank(-total) - lb$rank)
  valdez <- lb[lb$player_id == VALDEZ_ID, ]
  si <- paper$si_seasons
  out <- c(
    opportunities_train = sum(opps$n_pitches[opps$season %in% TRAIN_SEASONS]),
    opportunities_2026 = sum(opps$n_pitches[opps$season == HOLDOUT_SEASON]),
    variance_share_pitcher_pct = share(c("pitcher", "pitcher_type")),
    variance_share_catcher_pct = share(c("catcher", "catcher_type")),
    per_pitch_sd_pitcher = sqrt(sd_of("pitcher")^2 + sd_of("pitcher_type")^2),
    per_pitch_sd_catcher = sqrt(sd_of("catcher")^2 + sd_of("catcher_type")^2),
    savant_r_catcher_2026 = r26[["catcher"]], savant_r_pitcher_2026 = r26[["pitcher"]],
    savant_r_catcher_train_min = r_train_c[1], savant_r_catcher_train_max = r_train_c[2],
    savant_r_pitcher_both_sources_2026 = stats::cor(m26$framing_runs + m26$stuff_runs, m26$savant_runs),
    median_opps_catcher_2026 = n26[["catcher"]], median_opps_pitcher_2026 = n26[["pitcher"]],
    sd_runs_pitcher_2026 = sd26[["pitcher"]], sd_runs_catcher_2026 = sd26[["catcher"]],
    yoy_r_catcher_2026 = yoy[["catcher"]], yoy_r_pitcher_2026 = yoy[["pitcher"]],
    spearman_brown_pitcher_at_catcher_n = spearman_brown(yoy[["pitcher"]], n26[["pitcher"]], n26[["catcher"]]),
    characteristic_runs_per_1000_min = 1000 * min(eff$mean_abs_delta_runs[!is_loc]),
    characteristic_runs_per_1000_max = 1000 * max(eff$mean_abs_delta_runs[!is_loc]),
    location_runs_per_1000_min = 1000 * min(eff$mean_abs_delta_runs[is_loc]),
    location_runs_per_1000_max = 1000 * max(eff$mean_abs_delta_runs[is_loc]),
    qualified_pitchers_2026 = nrow(lb),
    sd_pitch_characteristic_runs_2026 = stats::sd(lb$stuff_runs), sd_talent_runs_2026 = stats::sd(lb$framing_runs),
    r_sources_2026 = stats::cor(lb$stuff_runs, lb$framing_runs),
    r_sources_2026_without_valdez = with(lb[lb$player_id != VALDEZ_ID, ], stats::cor(stuff_runs, framing_runs)),
    share_opposite_signs = mean(sign(lb$stuff_runs) != sign(lb$framing_runs)),
    share_total_sign_flipped = mean(sign(total) != sign(lb$framing_runs)),
    median_rank_move = stats::median(move), share_rank_move_over_50 = mean(move > 50),
    top30_talent_in_top30_total = sum(rank(-total)[lb$rank <= 30] <= 30),
    variance_share_total_pitch_characteristics = stats::var(lb$stuff_runs) / stats::var(total),
    variance_share_total_talent = stats::var(lb$framing_runs) / stats::var(total),
    valdez_pitch_characteristic_runs = valdez$stuff_runs, valdez_talent_runs = valdez$framing_runs,
    valdez_talent_rank = valdez$rank, valdez_pitch_characteristic_rank = valdez$stuff_rank,
    stats::setNames(paper$waterfall, paste("valdez_waterfall", names(paper$waterfall))),
    valdez_sinker_pitch_characteristic_runs = paper$dec_sum$stuff[paper$dec_sum$pitch_type == "SI"],
    valdez_sinker_talent_runs = paper$dec_sum$talent[paper$dec_sum$pitch_type == "SI"],
    stats::setNames(si$SI, paste("valdez_sinker_talent_runs", si$season)))
  data.frame(name = names(out), value = unname(out))
}

# Pipeline

run_count_values <- function(seasons = COUNT_VALUE_SEASONS) {
  cv <- count_values(fetch_statcast_seasons(seasons))
  readr::write_csv(cv, file.path(DIR_TABLES, "count_values.csv"))
  COUNT_VALUES <<- stats::setNames(cv$value, cv$count)
  invisible(cv)
}

write_table <- function(x, name) readr::write_csv(x, file.path(DIR_TABLES, paste0(name, ".csv")))

# Clean, fit both stages, and build the leaderboards, holdout check and characteristic effects.
run_framing_model <- function() {
  called <- timed("clean", clean_all_seasons())
  border <- filter_border_pitches(called)
  opps <- dplyr::count(border, season, pitch_group, name = "n_pitches") |>
    dplyr::mutate(n_called = as.integer(table(called$season, called$pitch_group)[
      cbind(as.character(season), as.character(pitch_group))]))
  write_table(opps, "framing_opportunities")
  rm(called)

  # Stage 1 on 2021-2025; pitch log-odds for every season.
  gams <- timed("fit pitch models", fit_framing_gams(border[border$season %in% TRAIN_SEASONS, ]))
  border$pitch_log_odds <- timed("predict pitch log-odds", predict_pitch_log_odds(gams, border))
  train <- border[border$season %in% TRAIN_SEASONS, ]
  holdout <- border[border$season == HOLDOUT_SEASON, ]

  # Stage 2 pooled over 2021-2025, and refit per season for the leaderboards.
  fits <- timed("fit player effects", par_lapply(c("pooled", as.character(SEASONS)), function(s) {
    if (s == "pooled") return(fit_player_type_effects(train, train$pitch_log_odds))
    pitches <- border[border$season == as.integer(s), ]
    model <- fit_player_type_effects(pitches, pitches$pitch_log_odds)
    dplyr::mutate(pitches[c("season", "pitcher", "catcher", "pitch_type")],
                  pitcher_runs = player_framing_runs(model, pitches, "pitcher"),
                  catcher_runs = player_framing_runs(model, pitches, "catcher"))
  }))
  type_model <- fits[[1]]
  season_runs <- dplyr::bind_rows(fits[-1])
  variance <- player_variance_components(type_model)
  write_table(variance, "player_variance_components")

  metrics <- function(sample, pitches, eta) {
    rbind(cbind(sample = sample, predictors = "pitch", classification_metrics(pitches$is_strike, plogis(pitches$pitch_log_odds))),
          cbind(sample = sample, predictors = "pitch + players", classification_metrics(pitches$is_strike, plogis(eta))))
  }
  holdout_metrics <- rbind(
    metrics("train", train, add_player_effects(type_model, train, train$pitch_log_odds)),
    metrics("holdout", holdout, add_player_effects(type_model, holdout, holdout$pitch_log_odds)))
  write_table(holdout_metrics, "holdout_metrics")
  rm(fits, type_model, holdout)

  boards <- list(
    catcher = framing_leaderboard(season_runs, season_runs$catcher_runs, c("season", "catcher"), MIN_FRAMING_OPPS),
    pitcher = framing_leaderboard(season_runs, season_runs$pitcher_runs, c("season", "pitcher"), MIN_FRAMING_OPPS),
    pitcher_type = framing_leaderboard(season_runs, season_runs$pitcher_runs,
                                       c("season", "pitcher", "pitch_type"), MIN_FRAMING_OPPS_TYPE))
  player_names <- fetch_player_names(unlist(lapply(boards, `[[`, "player_id")))
  for (name in names(boards)) {
    boards[[name]] <- add_player_names(boards[[name]], player_names)
    write_table(boards[[name]], paste0("leaderboard_", name))
  }
  stability <- dplyr::bind_rows(catcher = leaderboard_stability(boards$catcher),
                                pitcher = leaderboard_stability(boards$pitcher), .id = "player")
  write_table(stability, "leaderboard_stability")

  # Effect of each characteristic, set to its pitch group's mean.
  effects <- timed("characteristic effects", par_lapply(names(gams), function(group) {
    gam <- gams[[group]]
    pitches <- train[train$pitch_group == group, ]
    data <- prepare_gam_data(pitches, gam_pitch_types(gam))
    eta <- stats::predict(gam, newdata = data, type = "link")
    dplyr::bind_rows(lapply(GAM_CHARACTERISTICS, function(feature) {
      eff <- mean_substitution_effect(gam, pitches, feature, data = data, eta = eta)
      data.frame(pitch_group = group, feature = feature,
                 mean_abs_delta_prob = mean(abs(eff$delta_prob)),
                 mean_abs_delta_runs = mean(abs(strike_prob_to_runs(eff$delta_prob, pitches$count))))
    }))
  })) |> dplyr::bind_rows()
  write_table(effects, "characteristic_effects")

  list(border = border, gams = gams, opps = opps, variance = variance, metrics = holdout_metrics,
       boards = boards, stability = stability, effects = effects)
}

run_savant_comparison <- function(boards) {
  download_savant_framing()
  comparison <- lapply(c(catcher = "catcher", pitcher = "pitcher"), function(type) {
    joined <- join_reference(boards[[type]], read_savant_framing(type)) |>
      dplyr::arrange(dplyr::desc(season), dplyr::desc(framing_runs))
    write_table(joined, paste0("savant_comparison_", type))
    joined
  })
  agreement <- dplyr::bind_rows(lapply(comparison, reference_agreement), .id = "player")
  write_table(agreement, "savant_agreement")
  list(comparison = comparison, agreement = agreement)
}

# 2026 pitch characteristic runs, the two-source leaderboard, Valdez's split, and the surface.
run_pitch_characteristics <- function(fit) {
  train <- fit$border[fit$border$season %in% TRAIN_SEASONS, ]
  h26 <- add_edge(fit$border[fit$border$season == HOLDOUT_SEASON, ])
  split <- timed("pitch characteristic runs", stuff_split(fit$gams, h26, stuff_trait_means(train)))
  h26$stuff_runs_raw <- split$all
  h26$stuff_runs <- split$all - stats::ave(split$all, h26$pitch_type)
  stuff <- summarise_stuff(h26, "pitcher")
  stuff_type <- summarise_stuff(h26, c("pitcher", "pitch_type"))
  lb2026 <- two_source_board(fit$boards$pitcher, stuff)
  is_valdez <- h26$pitcher == VALDEZ_ID
  parts <- data.frame(pitch_type = as.character(h26$pitch_type[is_valdez]), edge = h26$edge[is_valdez],
                      is_strike = h26$is_strike[is_valdez], expected = stats::plogis(h26$pitch_log_odds[is_valdez]),
                      split[is_valdez, c("all", STUFF_TRAITS)])
  league <- dplyr::summarise(h26, n = dplyr::n(), strike = mean(is_strike),
                             expected = mean(stats::plogis(pitch_log_odds)), .by = edge)
  surface <- strike_surface(fit$gams$fastball, train)
  valdez <- lb2026[lb2026$player_id == VALDEZ_ID, ]
  dec <- pitch_type_decomposition(parts, stuff_type, fit$boards$pitcher_type, valdez$framing_runs,
                                  VALDEZ_ID, HOLDOUT_SEASON)
  out <- list(lb2026 = lb2026, stuff_type = stuff_type, parts = parts, league = league, surface = surface,
              dec = dec, dec_sum = decomposition_summary(dec), gaps = edge_gap_by_type(parts, league),
              waterfall = waterfall_steps(parts, stuff_type),
              si_seasons = talent_by_season(fit$boards$pitcher_type, VALDEZ_ID))
  for (name in c("lb2026", "stuff_type", "league", "dec_sum", "gaps", "si_seasons")) {
    write_table(out[[name]], paste0("paper_", name))
  }
  out
}

run_paper_outputs <- function(fit, savant, paper) {
  cmp26 <- savant_with_total(savant$comparison, paper$lb2026)
  write_table(validation_table(fit$metrics, savant$agreement, with(cmp26$pitcher, stats::cor(framing_runs, savant_runs))),
              "paper_table1_validation")
  write_table(effects_table(fit$effects), "paper_table2_characteristic_effects")
  write_table(valdez_table(paper$dec_sum, paper$gaps), "paper_table3_valdez_pitch_types")
  numbers <- paper_numbers(fit, savant, paper)
  write_table(numbers, "paper_numbers")
  yoy <- with(fit$stability[fit$stability$season == HOLDOUT_SEASON, ], stats::setNames(cor, player))
  n26 <- sapply(fit$boards[c("pitcher", "catcher")], function(b) stats::median(b$n_pitches[b$season == HOLDOUT_SEASON]))
  save_figure(plot_strike_surface(paper$surface), "fig1_strike_surface_by_count.png", width = 10, height = 4.3)
  save_figure(plot_savant(cmp26, HOLDOUT_SEASON), "fig2_savant_2026.png", width = 6.5, height = 2.3)
  save_figure(plot_variance_components(fit$variance), "fig3_variance_components.png", height = 3)
  save_figure(plot_season_pairs(fit$boards, HOLDOUT_SEASON), "fig4a_stability_2025_2026.png", width = 3.8, height = 2.8)
  save_figure(plot_reliability(yoy, n26), "fig4b_reliability.png", width = 3.8, height = 2.8)
  save_figure(plot_two_sources(paper$lb2026), "fig5a_two_sources.png", width = 3.6, height = 3)
  save_figure(plot_sources_scatter(paper$lb2026), "fig5b_sources_scatter.png", width = 3.6, height = 3)
  save_figure(plot_waterfall(paper$waterfall, paper$lb2026$framing_runs[paper$lb2026$player_id == VALDEZ_ID]),
              "fig6a_valdez_waterfall.png", width = 4, height = 2.5)
  save_figure(plot_edges(paper$parts, paper$league), "fig6b_valdez_edges.png", width = 4, height = 2.5)
  save_figure(plot_type_decomposition(paper$dec), "fig7_valdez_pitch_types.png", width = 6.6, height = 2.3)
  invisible(numbers)
}

# Run

timed("count values", run_count_values())
fit <- timed("framing model", run_framing_model())
savant <- run_savant_comparison(fit$boards)
paper <- timed("pitch characteristics", run_pitch_characteristics(fit))
print(run_paper_outputs(fit, savant, paper), digits = 3)
message("Outputs written to ", OUTPUT_DIR)

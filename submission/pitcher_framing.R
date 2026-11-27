# SMGT 435: Can pitchers frame? Pitcher and catcher framing on borderline called pitches.

# Setup

local({
  cran <- c("dplyr", "purrr", "readr", "lme4", "mgcv", "ggplot2", "jsonlite", "remotes")
  missing <- setdiff(cran, rownames(installed.packages()))
  if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
  if (!requireNamespace("sabRmetrics", quietly = TRUE)) {
    remotes::install_github("saberpowers/sabRmetrics@536ea5859a9665eb65b7289e18b1a72cd90c133b")
  }
})

OUTPUT_DIR  <- normalizePath(Sys.getenv("FRAMING_OUTPUT_DIR", "pitcher_framing_output"), mustWork = FALSE)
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

# R^2 of each characteristic on the others; high values mean its mean substitution extrapolates.
characteristic_collinearity <- function(pitches, features = GAM_CHARACTERISTICS) {
  x <- as.data.frame(pitches[features])
  data.frame(feature = features, r2_on_others = vapply(features, function(f) {
    summary(stats::lm(stats::reformulate(setdiff(features, f), f), data = x))$r.squared
  }, numeric(1)), row.names = NULL)
}

classification_metrics <- function(y, p) {
  r <- rank(p)
  n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))
  data.frame(n = length(y),
             log_loss = -mean(y * log(p) + (1 - y) * log(1 - p)),
             brier = mean((y - p)^2),
             auc = (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0))
}

# Intercept shift that matches mean predicted strike probability to the observed rate.
recalibrate_intercept <- function(y, eta) {
  unname(stats::coef(stats::glm(y ~ 1 + offset(eta), family = stats::binomial()))[1])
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
    dplyr::mutate(player_id = as.character(player_id))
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

plot_runs_distribution <- function(board, title) {
  ggplot2::ggplot(board, ggplot2::aes(x = runs_per_1000)) +
    ggplot2::geom_histogram(bins = 40, fill = FIG_COLORS[["series"]], color = FIG_COLORS[["surface"]],
                            linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = 0, color = FIG_COLORS[["muted"]], linewidth = 0.4) +
    ggplot2::labs(title = title, x = "Framing runs per 1,000 border pitches", y = "Player-seasons") +
    theme_framing()
}

plot_leaderboard_extremes <- function(board, title, n = 10) {
  board <- board[order(-board$framing_runs), ]
  top <- utils::head(board, n); bottom <- utils::tail(board, n)
  d <- rbind(top, bottom[!bottom$player_id %in% top$player_id, ])
  d$label <- ifelse(is.na(d$name), d$player_id, d$name)
  d$label <- factor(d$label, levels = rev(unique(d$label)))
  d$side <- ifelse(d$framing_runs >= 0, "Runs saved", "Runs cost")
  ggplot2::ggplot(d, ggplot2::aes(x = framing_runs, y = label, fill = side)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_vline(xintercept = 0, color = FIG_COLORS[["muted"]], linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = c("Runs saved" = FIG_COLORS[["saved"]],
                                          "Runs cost" = FIG_COLORS[["cost"]]),
                               breaks = c("Runs saved", "Runs cost"), name = NULL) +
    ggplot2::labs(title = title, subtitle = sprintf("Top and bottom %d", n),
                  x = "Framing runs (positive = runs saved)", y = NULL) +
    theme_framing() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

season_pairs <- function(board) {
  do.call(rbind, lapply(sort(unique(board$season))[-1], function(s) {
    merge(stats::setNames(board[board$season == s - 1, c("player_id", "runs_per_1000")],
                          c("player_id", "previous")),
          stats::setNames(board[board$season == s, c("player_id", "runs_per_1000")],
                          c("player_id", "current")), by = "player_id")
  }))
}

plot_stability <- function(catcher_board, pitcher_board) {
  d <- rbind(cbind(player = "Catchers", season_pairs(catcher_board)),
             cbind(player = "Pitchers", season_pairs(pitcher_board)))
  r <- do.call(rbind, lapply(split(d, d$player), function(x) {
    data.frame(player = x$player[1], label = sprintf("r = %.2f (n = %d)", stats::cor(x$previous, x$current), nrow(x)))
  }))
  ggplot2::ggplot(d, ggplot2::aes(previous, current)) +
    ggplot2::geom_hline(yintercept = 0, color = FIG_COLORS[["grid"]]) +
    ggplot2::geom_vline(xintercept = 0, color = FIG_COLORS[["grid"]]) +
    ggplot2::geom_point(color = FIG_COLORS[["series"]], alpha = 0.45, size = 1.6) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = FIG_COLORS[["text"]],
                         linewidth = 0.7) +
    ggplot2::geom_text(data = r, ggplot2::aes(x = -Inf, y = Inf, label = label), inherit.aes = FALSE,
                       hjust = -0.1, vjust = 1.5, size = 3.5, color = FIG_COLORS[["text"]]) +
    ggplot2::facet_wrap(~player, scales = "free") +
    ggplot2::labs(title = "Year-to-year stability of framing",
                  subtitle = "Framing runs per 1,000 border pitches, consecutive seasons (2021-2026)",
                  x = "Season t", y = "Season t + 1") +
    theme_framing()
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

# Runs per 1,000 pitches moved by each non-location characteristic, by pitch group.
plot_characteristic_effects <- function(effects) {
  labels <- c(x0_arm = "Release side (arm)", z0 = "Release height", extension = "Extension",
              release_speed = "Velocity", drag = "Drag coefficient",
              ind_vert_break = "Induced vertical break", horiz_break_arm = "Horizontal break (arm)")
  d <- effects[effects$feature %in% names(labels), ]
  location <- 1000 * effects$mean_abs_delta_runs[effects$feature %in% c("plate_x", "zone_z")]
  d$label <- factor(labels[d$feature], levels = rev(labels))
  d$pitch_group <- factor(tools::toTitleCase(as.character(d$pitch_group)),
                          levels = c("Fastball", "Breaking", "Offspeed"))
  ggplot2::ggplot(d, ggplot2::aes(1000 * mean_abs_delta_runs, label)) +
    ggplot2::geom_col(width = 0.6, fill = FIG_COLORS[["series"]]) +
    ggplot2::facet_wrap(~pitch_group) +
    ggplot2::labs(title = "Effect of each pitch characteristic on called strikes",
                  subtitle = "Mean absolute change in runs per 1,000 border pitches when one characteristic is set to its group mean",
                  caption = sprintf("Location (plate_x, zone_z) not shown: %.0f-%.0f runs per 1,000 pitches.",
                                    min(location), max(location)),
                  x = "Runs per 1,000 pitches", y = NULL) +
    theme_framing() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

plot_savant_agreement <- function(comparisons) {
  r <- do.call(rbind, lapply(split(comparisons, comparisons$player), function(x) {
    data.frame(player = x$player[1],
               label = sprintf("r = %.2f (n = %d)", stats::cor(x$framing_runs, x$savant_runs), nrow(x)))
  }))
  ggplot2::ggplot(comparisons, ggplot2::aes(savant_runs, framing_runs)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, color = FIG_COLORS[["muted"]], linetype = "dashed",
                         linewidth = 0.4) +
    ggplot2::geom_point(color = FIG_COLORS[["series"]], alpha = 0.5, size = 1.6) +
    ggplot2::geom_text(data = r, ggplot2::aes(x = -Inf, y = Inf, label = label), inherit.aes = FALSE,
                       hjust = -0.1, vjust = 1.5, size = 3.5, color = FIG_COLORS[["text"]]) +
    ggplot2::facet_wrap(~player, scales = "free") +
    ggplot2::labs(title = "Framing runs vs. Baseball Savant",
                  subtitle = "Player-seasons, 2021-2026; dashed line = equal",
                  x = "Savant framing runs", y = "Our framing runs") +
    theme_framing()
}

save_figure <- function(plot, name, width = 7, height = 5) {
  ggplot2::ggsave(file.path(DIR_FIGURES, name), plot, width = width, height = height, dpi = 200)
}

# Pipeline

run_count_values <- function(seasons = COUNT_VALUE_SEASONS) {
  cv <- count_values(fetch_statcast_seasons(seasons))
  readr::write_csv(cv, file.path(DIR_TABLES, "count_values.csv"))
  COUNT_VALUES <<- stats::setNames(cv$value, cv$count)
  invisible(cv)
}

run_pipeline <- function() {
  called <- timed("clean", clean_all_seasons())
  border <- filter_border_pitches(called)
  readr::write_csv(
    dplyr::count(border, season, pitch_group, name = "n_pitches") |>
      dplyr::mutate(n_called = as.integer(table(called$season, called$pitch_group)[
        cbind(as.character(season), as.character(pitch_group))])),
    file.path(DIR_TABLES, "framing_opportunities.csv"))
  rm(called)

  # (a) Pitch model on 2021-2025; pitch log-odds for every season.
  gams <- timed("fit pitch models", fit_framing_gams(border[border$season %in% TRAIN_SEASONS, ]))
  border$pitch_log_odds <- timed("predict pitch log-odds", predict_pitch_log_odds(gams, border))
  train <- border[border$season %in% TRAIN_SEASONS, ]
  holdout <- border[border$season == HOLDOUT_SEASON, ]

  # (b) Player effects pooled over 2021-2025, and refit per season for the leaderboards.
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
  readr::write_csv(player_variance_components(type_model),
                   file.path(DIR_TABLES, "player_variance_components.csv"))

  # Holdout check: 2026 predicted from 2021-2025 models, raw and with the intercept
  # recalibrated to 2026's overall strike rate.
  holdout_eta <- add_player_effects(type_model, holdout, holdout$pitch_log_odds)
  holdout_metrics <- dplyr::bind_rows(
    cbind(sample = "train", predictors = "pitch",
          classification_metrics(train$is_strike, plogis(train$pitch_log_odds))),
    cbind(sample = "train", predictors = "pitch + players",
          classification_metrics(train$is_strike,
                                 plogis(add_player_effects(type_model, train, train$pitch_log_odds)))),
    cbind(sample = "holdout", predictors = "pitch",
          classification_metrics(holdout$is_strike, plogis(holdout$pitch_log_odds))),
    cbind(sample = "holdout", predictors = "pitch + players",
          classification_metrics(holdout$is_strike, plogis(holdout_eta))),
    cbind(sample = "holdout", predictors = "pitch, recalibrated",
          classification_metrics(holdout$is_strike, plogis(holdout$pitch_log_odds +
            recalibrate_intercept(holdout$is_strike, holdout$pitch_log_odds)))),
    cbind(sample = "holdout", predictors = "pitch + players, recalibrated",
          classification_metrics(holdout$is_strike, plogis(holdout_eta +
            recalibrate_intercept(holdout$is_strike, holdout_eta))))
  )
  readr::write_csv(holdout_metrics, file.path(DIR_TABLES, "holdout_metrics.csv"))

  boards <- list(
    catcher = framing_leaderboard(season_runs, season_runs$catcher_runs, c("season", "catcher"), MIN_FRAMING_OPPS),
    pitcher = framing_leaderboard(season_runs, season_runs$pitcher_runs, c("season", "pitcher"), MIN_FRAMING_OPPS),
    catcher_type = framing_leaderboard(season_runs, season_runs$catcher_runs,
                                       c("season", "catcher", "pitch_type"), MIN_FRAMING_OPPS_TYPE),
    pitcher_type = framing_leaderboard(season_runs, season_runs$pitcher_runs,
                                       c("season", "pitcher", "pitch_type"), MIN_FRAMING_OPPS_TYPE),
    catcher_career = framing_leaderboard(season_runs, season_runs$catcher_runs, "catcher", MIN_FRAMING_OPPS),
    pitcher_career = framing_leaderboard(season_runs, season_runs$pitcher_runs, "pitcher", MIN_FRAMING_OPPS)
  )
  player_names <- fetch_player_names(unlist(lapply(boards, `[[`, "player_id")))
  for (name in names(boards)) {
    boards[[name]] <- add_player_names(boards[[name]], player_names)
    readr::write_csv(boards[[name]], file.path(DIR_TABLES, sprintf("leaderboard_%s.csv", name)))
  }
  readr::write_csv(
    dplyr::bind_rows(catcher = leaderboard_stability(boards$catcher),
                     pitcher = leaderboard_stability(boards$pitcher), .id = "player"),
    file.path(DIR_TABLES, "leaderboard_stability.csv"))

  # Effect of each pitch characteristic, set to its pitch group's mean.
  characteristic_effects <- timed("characteristic effects", par_lapply(names(gams), function(group) {
    gam <- gams[[group]]
    pitches <- train[train$pitch_group == group, ]
    data <- prepare_gam_data(pitches, gam_pitch_types(gam))
    eta <- stats::predict(gam, newdata = data, type = "link")
    collinearity <- characteristic_collinearity(pitches)
    dplyr::bind_rows(lapply(GAM_CHARACTERISTICS, function(feature) {
      eff <- mean_substitution_effect(gam, pitches, feature, data = data, eta = eta)
      data.frame(pitch_group = group, feature = feature,
                 mean_abs_delta_prob = mean(abs(eff$delta_prob)),
                 mean_abs_delta_runs = mean(abs(strike_prob_to_runs(eff$delta_prob, pitches$count))),
                 r2_on_others = collinearity$r2_on_others[collinearity$feature == feature])
    }))
  })) |> dplyr::bind_rows()
  readr::write_csv(characteristic_effects, file.path(DIR_TABLES, "characteristic_effects.csv"))

  save_figure(plot_runs_distribution(boards$pitcher,
                                     sprintf("Pitcher framing runs per 1,000 opportunities (%d+ per season)",
                                             MIN_FRAMING_OPPS)),
              "pitcher_framing_runs.png")
  save_figure(plot_leaderboard_extremes(boards$catcher_career, "Catcher framing runs, 2021-2026"),
              "catcher_leaderboard.png", height = 6)
  save_figure(plot_leaderboard_extremes(boards$pitcher_career, "Pitcher framing runs, 2021-2026"),
              "pitcher_leaderboard.png", height = 6)
  save_figure(plot_stability(boards$catcher, boards$pitcher), "stability.png", width = 9, height = 4.5)
  save_figure(plot_variance_components(player_variance_components(type_model)),
              "variance_components.png", height = 3)
  save_figure(plot_characteristic_effects(characteristic_effects), "characteristic_effects.png",
              width = 10, height = 4.5)
  invisible(boards)
}

run_savant_comparison <- function() {
  download_savant_framing()
  agreement <- list()
  comparisons <- list()
  for (type in c("catcher", "pitcher")) {
    board <- as.data.frame(readr::read_csv(file.path(DIR_TABLES, sprintf("leaderboard_%s.csv", type)),
                                           col_types = readr::cols(player_id = "c"), progress = FALSE))
    joined <- join_reference(board, read_savant_framing(type))
    joined <- dplyr::arrange(joined, dplyr::desc(season), dplyr::desc(framing_runs))
    readr::write_csv(joined, file.path(DIR_TABLES, sprintf("savant_comparison_%s.csv", type)))
    agreement[[type]] <- reference_agreement(joined)
    comparisons[[if (type == "catcher") "Catchers" else "Pitchers"]] <- joined
  }
  agreement <- dplyr::bind_rows(agreement, .id = "player")
  readr::write_csv(agreement, file.path(DIR_TABLES, "savant_agreement.csv"))
  comparisons <- dplyr::bind_rows(comparisons, .id = "player")
  save_figure(plot_savant_agreement(comparisons), "savant_agreement.png", width = 9, height = 4.5)
  agreement
}

# Run

timed("count values", run_count_values())
timed("framing model", run_pipeline())
print(run_savant_comparison(), digits = 2)
message("Outputs written to ", OUTPUT_DIR)

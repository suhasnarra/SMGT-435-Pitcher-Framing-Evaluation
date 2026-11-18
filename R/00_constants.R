# Global constants for the pitcher framing project.

PROJECT_ROOT <- normalizePath(
  if (file.exists("SMGT-435-Pitcher-Framing-Evaluation.Rproj")) "." else "../..",
  mustWork = FALSE
)

DIR_RAW       <- file.path(PROJECT_ROOT, "data", "raw")
DIR_PROCESSED <- file.path(PROJECT_ROOT, "data", "processed")
DIR_FIGURES   <- file.path(PROJECT_ROOT, "output", "figures")
DIR_TABLES    <- file.path(PROJECT_ROOT, "output", "tables")
DIR_MODELS    <- file.path(PROJECT_ROOT, "output", "models")

# Seasons downloaded. Models are fit on TRAIN_SEASONS; HOLDOUT_SEASON is kept out of the
# called-pitch model and used to check it out of sample.
SEASONS <- 2021:2026
HOLDOUT_SEASON <- 2026L
TRAIN_SEASONS <- setdiff(SEASONS, HOLDOUT_SEASON)

# Parallel download workers: every core but one (as in HW3).
DOWNLOAD_WORKERS <- max(1L, parallel::detectCores() - 1L)

REQUIRED_PACKAGES <- c("sabRmetrics", "dplyr", "purrr", "readr", "lme4", "mgcv", "ggplot2",
                       "jsonlite", "testthat")

# Only called pitches (ball or called strike) are framing opportunities.
CALLED_PITCH_DESCRIPTIONS <- c("ball", "called_strike", "blocked_ball")

# Valid ball-strike counts, in order; count factor levels are "balls-strikes".
COUNT_LEVELS <- as.vector(t(outer(0:3, 0:2, paste, sep = "-")))

# Statcast pitch_type code -> pitch family. Rare codes fold into the nearest common family
# so no pitch-type group is too thin. Codes not listed (KN knuckleball, EP eephus,
# FA position-player fastball, PO pitchout, IN intentional ball, UN unknown) are dropped:
# too rare to estimate per-pitch-type effects and not representative framing opportunities.
PITCH_TYPE_FAMILIES <- c(
  FF = "FF",                       # four-seam fastball
  SI = "SI", FT = "SI",            # sinker / two-seam
  FC = "FC",                       # cutter
  SL = "SL",                       # slider
  ST = "ST",                       # sweeper (common since 2023; distinct shape from SL)
  CU = "CU", KC = "CU", CS = "CU", SV = "CU",  # curveball, knuckle-curve, slow curve, slurve
  CH = "CH", SC = "CH",            # changeup, screwball
  FS = "FS", FO = "FS"             # splitter, forkball
)

# Pitch family -> pitch group. The smooth model is fit separately per group, so pitch
# characteristics are compared (and set to their mean) only among similar pitches: a
# fastball's speed is not substituted with the speed of an average curveball.
PITCH_GROUPS <- c(FF = "fastball", SI = "fastball", FC = "fastball",
                  SL = "breaking", ST = "breaking", CU = "breaking",
                  CH = "offspeed", FS = "offspeed")

# Framing opportunities: called pitches within this distance (ft) of the rulebook zone edge,
# inside or outside (zone_edge_dist). Pitches far from the edge are called the same way
# whoever pitches or catches them, so they carry no framing signal. 0.25 ft = 3 in keeps
# about a third of called pitches, with a strike rate near 50% (2024).
BORDER_BAND_FT <- 0.25

# Statcast columns the trajectory and zone features are derived from. Statcast reports
# the quadratic trajectory (vx0, vy0, vz0, ax, ay, az) at y = 50 ft from home plate.
TRAJECTORY_INPUTS <- c(
  "vx0", "vy0", "vz0", "ax", "ay", "az", "release_pos_y", "extension",
  "release_speed", "plate_x", "plate_z", "outs"
)

# Continuous pitch characteristics in the smooth model (R/03_model.R), which
# mean_substitution_effect() sets to their pitch group's mean. One per degree of freedom of
# the pitch's flight (release point, speed, drag, movement, location), so setting one to its
# mean while the rest stay fixed still describes a realistic pitch (R^2 on the others <= 0.44).
#   - Location is signed from the catcher's view (plate_x > 0 is the first-base side), since
#     the called zone depends on bat_side; zone_z is height in half-zones.
#   - Release side and horizontal break are measured toward the pitcher's arm side, with
#     pitch_hand in the model: on the catcher's-view scale they flip sign with handedness.
#   - drag is ay / vy0^2, not ay, which grows with speed squared (r = 0.82 with release_speed).
# Built by add_trajectory_features(), add_arm_side(), and add_zone_location().
GAM_CHARACTERISTICS <- c("x0_arm", "z0", "extension", "release_speed", "drag",
                         "ind_vert_break", "horiz_break_arm", "plate_x", "zone_z")

# Worker processes for parallel model fits (par_lapply()) and threads for mgcv::bam.
MODEL_THREADS <- max(1L, parallel::detectCores() - 1L)

# Physical constants (feet, seconds).
GRAVITY_FT_S2 <- 32.174
STATCAST_Y0 <- 50          # depth where Statcast's vx0/vy0/vz0 are measured
PLATE_FRONT_Y <- 17 / 12   # depth of plate_x / plate_z through 2025 (front of home plate)
PLATE_MID_Y <- 17 / 24     # depth of plate_x / plate_z from 2026 (middle of the plate, as ABS)
# Half the plate width plus a ball radius: a pitch with |plate_x| below this touches the plate.
ZONE_HALF_WIDTH <- 17 / 24 + 0.12
BALL_RADIUS_FT <- 0.12

# Season leaderboards (framing runs): minimum framing opportunities (border pitches) for a
# player-season, and for a player's pitches of one type in a season. A full-time starting
# pitcher sees roughly 300 a season, a starting catcher roughly 1,500.
MIN_FRAMING_OPPS <- 150
MIN_FRAMING_OPPS_TYPE <- 50

# Baseball Savant framing leaderboards (catcher_<season>.csv, pitcher_<season>.csv), the
# reference the season leaderboards are checked against (R/06_validate.R).
DIR_SAVANT <- file.path(PROJECT_ROOT, "data", "external", "savant")

# ABS challenge system: from 2026, a batter, pitcher, or catcher can challenge a ball/strike
# call and the Automated Ball-Strike system reviews it. Statcast's description (and the MLB
# feed's call) is the FINAL call, after any overturn, so framing would be credited with the
# robot's call. fetch_abs_challenges() reads every challenge from the MLB Stats API
# play-by-play feed so add_initial_call() can restore the umpire's initial call.
ABS_FIRST_SEASON <- 2026L
# Feed review type for an ABS ball/strike challenge (other types are replay reviews of plays).
ABS_REVIEW_TYPE <- "MJ"
# Statcast also changed two definitions in ABS_FIRST_SEASON (found on 2021-2026 data):
#   - plate_x / plate_z are measured at the middle of the plate (PLATE_MID_Y), not the front:
#     the trajectory from the release point reaches plate_z at y = 0.706 ft in 2026, 1.414 ft
#     in 2021-2025. restate_plate_depth() moves them back to the front.
#   - strike_zone_top / bottom are the ABS rulebook zone, fixed per batter at 53.5% / 27% of
#     height (2.4 in shorter on average), not estimated from the batter's stance pitch by
#     pitch. restate_abs_zone() puts back a stance-based zone (stance_zone_reference()).
# Minimum pitches for a batter's pre-ABS season mean zone to stand in for his 2026 zone.
MIN_STANCE_ZONE_PITCHES <- 50

# Player-name cache (MLBAM id -> name), filled from the MLB Stats API by fetch_player_names().
PLAYER_NAMES_PATH <- file.path(PROJECT_ROOT, "data", "player_names.csv")

# Count value v(c) by "balls-strikes" count (batter's runs), incl. PA-ending counts
# ("4-x" = walk, "x-3" = strikeout). Built by scripts/compute_count_values.R from
# COUNT_VALUE_SEASONS: the held-out season, the run environment the leaderboards are read in.
COUNT_VALUE_SEASONS <- HOLDOUT_SEASON
# PA outcomes that are not the result of pitches thrown in the PA (left out of count values).
NON_PITCH_OUTCOMES <- c("intent_walk", "truncated_pa")
COUNT_VALUES_PATH <- file.path(PROJECT_ROOT, "data", "count_values.csv")
COUNT_VALUES <- if (file.exists(COUNT_VALUES_PATH)) {
  with(read.csv(COUNT_VALUES_PATH), setNames(value, count))
}

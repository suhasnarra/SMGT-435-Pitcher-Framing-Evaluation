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

# Whitepaper roadmap: get one season working end to end, then scale to 2021:2024.
SEASONS <- 2024

# Parallel download workers: every core but one (as in HW3).
DOWNLOAD_WORKERS <- max(1L, parallel::detectCores() - 1L)

REQUIRED_PACKAGES <- c("sabRmetrics", "dplyr", "purrr", "readr", "lme4", "ggplot2", "testthat")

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

# Statcast columns the trajectory and zone features are derived from. Statcast reports
# the quadratic trajectory (vx0, vy0, vz0, ax, ay, az) at y = 50 ft from home plate and
# plate_x / plate_z at the front of the plate (y = 17/12 ft).
TRAJECTORY_INPUTS <- c(
  "vx0", "vy0", "vz0", "ax", "ay", "az", "release_pos_y", "extension",
  "release_speed", "plate_x", "plate_z", "outs"
)

# Feature space of the called-pitch (strike probability) model: the HW2 contact-model
# features (xgb_features), minus three that duplicate a kept feature on Statcast data:
#   vy0      ~ release_speed  (release speed toward the plate; 99.8% of total speed, r = -0.9997)
#   plate_z  ~ zone_z         (zone_z also adjusts for the batter's zone)
#   az       ~ ind_vert_break (same vertical acceleration, scaled by flight time)
# Horizontal quantities are absolute values, so the model does not use handedness.
# Built by add_trajectory_features() and add_zone_location().
CALLED_PITCH_FEATURES <- c(
  # quadratic trajectory, re-anchored at the release point (x0, z0 = release position)
  "ax", "vx0", "x0", "ay", "extension", "vz0", "z0",
  # location relative to the plate and the batter's zone
  "abs_plate_x", "zone_z", "zone_dist",
  # velocity, approach angles, and movement
  "release_speed", "vaa", "abs_haa", "ind_vert_break", "abs_horiz_break",
  # game context
  "balls", "strikes", "outs"
)

# Physical constants (feet, seconds).
GRAVITY_FT_S2 <- 32.174
STATCAST_Y0 <- 50          # depth where Statcast's vx0/vy0/vz0 are measured
PLATE_FRONT_Y <- 17 / 12   # depth of plate_x / plate_z (front of home plate)
# Half the plate width plus a ball radius: a pitch with |plate_x| below this touches the plate.
ZONE_HALF_WIDTH <- 17 / 24 + 0.12
BALL_RADIUS_FT <- 0.12

# Minimum called pitches for a player to appear in reported tables.
# Models fit on all pitches; this only filters output, so changing it needs no refit.
MIN_CALLED_PITCHES <- 500

# Count value v(c) by "balls-strikes" count (batter's runs), incl. PA-ending counts
# ("4-x" = walk, "x-3" = strikeout). Built by scripts/compute_count_values.R.
COUNT_VALUES_PATH <- file.path(PROJECT_ROOT, "data", "count_values.csv")
COUNT_VALUES <- if (file.exists(COUNT_VALUES_PATH)) {
  with(read.csv(COUNT_VALUES_PATH), setNames(value, count))
}

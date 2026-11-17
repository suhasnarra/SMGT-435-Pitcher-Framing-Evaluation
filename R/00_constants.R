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

# Pitch characteristics decomposed in the framing model.
PITCH_CHARACTERISTICS <- c(
  "release_speed", "release_spin_rate", "pfx_x", "pfx_z",
  "release_pos_x", "release_pos_z", "plate_x", "plate_z"
)

# Minimum called pitches for a player to appear in reported tables.
# Models fit on all pitches; this only filters output, so changing it needs no refit.
MIN_CALLED_PITCHES <- 500

# Count value v(c) by "balls-strikes" count (batter's runs), incl. PA-ending counts
# ("4-x" = walk, "x-3" = strikeout). Built by scripts/compute_count_values.R.
COUNT_VALUES_PATH <- file.path(PROJECT_ROOT, "data", "count_values.csv")
COUNT_VALUES <- if (file.exists(COUNT_VALUES_PATH)) {
  with(read.csv(COUNT_VALUES_PATH), setNames(value, count))
}

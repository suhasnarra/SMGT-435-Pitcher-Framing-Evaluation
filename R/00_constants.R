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

SEASONS <- 2021:2024

REQUIRED_PACKAGES <- c("baseballr", "dplyr", "purrr", "readr", "lme4", "ggplot2", "testthat")

# Only called pitches (ball or called strike) are framing opportunities.
CALLED_PITCH_DESCRIPTIONS <- c("ball", "called_strike", "blocked_ball")

# Pitch characteristics decomposed in the framing model.
PITCH_CHARACTERISTICS <- c(
  "release_speed", "release_spin_rate", "pfx_x", "pfx_z",
  "release_pos_x", "release_pos_z", "plate_x", "plate_z"
)

# Approximate run value of converting a ball into a called strike.
RUNS_PER_STRIKE <- 0.125

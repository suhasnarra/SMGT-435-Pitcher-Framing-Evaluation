# 2026 stuff runs vs framing runs per pitcher (and per pitch type).
# Stuff runs: change in called-strike probability on a pitcher's 2026 border pitches when his
# seven stuff traits are replaced by the average for that pitch type (2021-25), with location,
# count and handedness kept as pitched; converted to runs at the count. Positive = runs saved.
OUT <- {a <- commandArgs(trailingOnly = TRUE); if (length(a)) a[1] else "output/deck"}
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
for (f in c("R/00_constants.R", "R/02_data_clean.R", "R/03_model.R", "R/04_decompose.R")) source(f)
suppressMessages(library(dplyr))
border <- filter_border_pitches(readRDS(file.path(DIR_PROCESSED, "called_pitches.rds")))
gams <- readRDS(file.path(DIR_MODELS, "framing_gams.rds"))
stuff <- c("x0_arm", "z0", "extension", "release_speed", "drag", "ind_vert_break", "horiz_break_arm")
means <- border |> filter(season %in% TRAIN_SEASONS) |>
  group_by(pitch_type) |> summarise(across(all_of(stuff), mean), .groups = "drop")
d <- border[border$season == HOLDOUT_SEASON, ]
eta <- predict_pitch_log_odds(gams, d)
cf <- d
idx <- match(as.character(cf$pitch_type), as.character(means$pitch_type))
for (v in stuff) cf[[v]] <- means[[v]][idx]
eta_cf <- predict_pitch_log_odds(gams, cf)
d$stuff_runs <- strike_prob_to_runs(plogis(eta) - plogis(eta_cf), d$count)
# Center on the 2026 league: subtract the mean stuff runs per pitch of the same pitch type, so 0 is
# the average 2026 pitch of that type (the uncentered values sum to about -76 runs league-wide,
# because the 2021-25 trait means differ from 2026's and mean substitution in a nonlinear model is
# not zero-sum). stuff_runs_raw keeps the 2021-25 baseline.
d$stuff_runs_raw <- d$stuff_runs
d$stuff_runs <- d$stuff_runs_raw - ave(d$stuff_runs_raw, d$pitch_type)
by_p <- d |> summarise(n = n(), stuff_runs = sum(stuff_runs), stuff_runs_raw = sum(stuff_runs_raw), .by = pitcher) |>
  mutate(player_id = as.character(pitcher))
by_pt <- d |> summarise(n = n(), stuff_runs = sum(stuff_runs), stuff_runs_raw = sum(stuff_runs_raw), .by = c(pitcher, pitch_type)) |>
  mutate(player_id = as.character(pitcher))
write.csv(by_p, file.path(OUT, "stuff_runs_2026.csv"), row.names = FALSE)
write.csv(by_pt, file.path(OUT, "stuff_runs_type_2026.csv"), row.names = FALSE)
message("done")

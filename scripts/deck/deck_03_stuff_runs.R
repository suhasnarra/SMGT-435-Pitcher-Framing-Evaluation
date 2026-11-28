# 2026 stuff runs vs framing runs per pitcher (and per pitch type), with the exact by-trait
# split in stuff_split.R and a check of the simple one-at-a-time sum against the joint net.
# Stuff runs: change in called-strike probability on a pitcher's 2026 border pitches when his
# seven stuff traits are replaced by the average for that pitch type (2021-25), with location,
# count and handedness kept as pitched; converted to runs at the count. Positive = runs saved.
OUT <- {a <- commandArgs(trailingOnly = TRUE); if (length(a)) a[1] else "output/deck"}
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
for (f in c("R/00_constants.R", "R/02_data_clean.R", "R/03_model.R", "R/04_decompose.R")) source(f)
suppressMessages(library(dplyr))
border <- filter_border_pitches(readRDS(file.path(DIR_PROCESSED, "called_pitches.rds")))
gams <- readRDS(file.path(DIR_MODELS, "framing_gams.rds"))
source("scripts/deck/stuff_split.R")
means <- border |> filter(season %in% TRAIN_SEASONS) |>
  group_by(pitch_type) |> summarise(across(all_of(STUFF_TRAITS), mean), .groups = "drop")
d <- border[border$season == HOLDOUT_SEASON, ]
sp <- stuff_split(gams, d, means)
message("max |sum of trait log-odds changes - joint log-odds change| = ", signif(attr(sp, "max_additivity_error"), 3))
d$stuff_runs <- sp$all
# Simple one-at-a-time sum vs the joint net (both on the 2021-25 baseline): how much the
# nonlinearity of the logistic curve makes the one-at-a-time parts fail to add up.
d$simple_sum <- sp$simple_sum
# Center on the 2026 league: subtract the mean stuff runs per pitch of the same pitch type, so 0 is
# the average 2026 pitch of that type (the uncentered values sum to about -76 runs league-wide,
# because the 2021-25 trait means differ from 2026's and mean substitution in a nonlinear model is
# not zero-sum). stuff_runs_raw keeps the 2021-25 baseline.
d$stuff_runs_raw <- d$stuff_runs
d$stuff_runs <- d$stuff_runs_raw - ave(d$stuff_runs_raw, d$pitch_type)
by_p <- d |> summarise(n = n(), stuff_runs = sum(stuff_runs), stuff_runs_raw = sum(stuff_runs_raw),
                          simple_sum_raw = sum(simple_sum), .by = pitcher) |>
  mutate(player_id = as.character(pitcher))
by_pt <- d |> summarise(n = n(), stuff_runs = sum(stuff_runs), stuff_runs_raw = sum(stuff_runs_raw), .by = c(pitcher, pitch_type)) |>
  mutate(player_id = as.character(pitcher))
gap <- by_p$simple_sum_raw - by_p$stuff_runs_raw
message(sprintf("Simple sum - joint net, per pitcher (n = %d): mean %+.4f, median |gap| %.4f, 95th pct |gap| %.4f, max |gap| %.4f runs; league total %+.3f",
                nrow(by_p), mean(gap), median(abs(gap)), quantile(abs(gap), 0.95), max(abs(gap)), sum(gap)))
message(sprintf("Relative to |joint net|: median %.2f%%, pitchers with |gap| > 0.05 runs: %d",
                100 * median(abs(gap) / pmax(abs(by_p$stuff_runs_raw), 0.01)), sum(abs(gap) > 0.05)))
write.csv(by_p, file.path(OUT, "stuff_runs_2026.csv"), row.names = FALSE)
write.csv(by_pt, file.path(OUT, "stuff_runs_type_2026.csv"), row.names = FALSE)
message("done")

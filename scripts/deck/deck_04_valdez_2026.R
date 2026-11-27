# Valdez 2026: stuff framing runs by trait (one trait at a time set to the pitch type's 2021-25
# average, others as pitched) and all traits jointly; by pitch type and by zone edge.
# Also: residual strikes vs the pitch model by edge. Writes CSVs to OUT.
OUT <- {a <- commandArgs(trailingOnly = TRUE); if (length(a)) a[1] else "output/deck"}
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
for (f in c("R/00_constants.R", "R/02_data_clean.R", "R/03_model.R", "R/04_decompose.R")) source(f)
suppressMessages(library(dplyr))
border <- filter_border_pitches(readRDS(file.path(DIR_PROCESSED, "called_pitches.rds")))
gams <- readRDS(file.path(DIR_MODELS, "framing_gams.rds"))
stuff <- c("release_speed", "ind_vert_break", "horiz_break_arm", "z0", "x0_arm", "extension", "drag")
means <- border |> filter(season %in% TRAIN_SEASONS) |>
  group_by(pitch_type) |> summarise(across(all_of(stuff), mean), .groups = "drop")
d <- border[border$season == HOLDOUT_SEASON & as.character(border$pitcher) == "664285", ]
eta <- predict_pitch_log_odds(gams, d)
idx <- match(as.character(d$pitch_type), as.character(means$pitch_type))
runs_cf <- function(vars) {
  cf <- d
  for (v in vars) cf[[v]] <- means[[v]][idx]
  strike_prob_to_runs(plogis(eta) - plogis(predict_pitch_log_odds(gams, cf)), d$count)
}
hand_sign <- ifelse(d$pitch_hand == "R", -1, 1)
zh <- (d$strike_zone_top - d$strike_zone_bottom) / 2
dv <- zh + BALL_RADIUS_FT - abs(d$zone_z) * zh
dh <- ZONE_HALF_WIDTH - abs(d$plate_x)
side <- abs(dh) < abs(dv)
d$edge <- ifelse(side, ifelse(d$plate_x * hand_sign > 0, "arm", "glove"), ifelse(d$zone_z > 0, "top", "bottom"))
res <- data.frame(pitch_type = d$pitch_type, edge = d$edge, all = runs_cf(stuff))
for (v in stuff) res[[v]] <- runs_cf(v)
res$resid_runs <- strike_prob_to_runs(d$is_strike - plogis(eta), d$count)
res$is_strike <- d$is_strike; res$expected <- plogis(eta)
write.csv(res, file.path(OUT, "valdez_2026_pitches.csv"), row.names = FALSE)
# Trait means for Valdez 2026 SI vs league SI average
si <- d[d$pitch_type == "SI", ]
print(rbind(valdez = colMeans(si[stuff]), league = unlist(means[means$pitch_type == "SI", stuff])))
message("done")

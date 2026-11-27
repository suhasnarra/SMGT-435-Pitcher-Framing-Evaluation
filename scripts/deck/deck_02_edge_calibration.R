# Deck analysis: called-strike rate vs the stage-1 expectation by zone edge (calibration, by pitcher,
# by pitcher x pitch type). Run from the project root.
OUT <- {a <- commandArgs(trailingOnly = TRUE); if (length(a)) a[1] else "output/deck"}
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
for (f in c("R/00_constants.R", "R/02_data_clean.R", "R/03_model.R", "R/04_decompose.R")) source(f)
suppressMessages(library(dplyr))
border <- filter_border_pitches(readRDS(file.path(DIR_PROCESSED, "called_pitches.rds")))
gams <- readRDS(file.path(DIR_MODELS, "framing_gams.rds"))
border$expected <- plogis(predict_pitch_log_odds(gams, border))
hand_sign <- ifelse(border$pitch_hand == "R", -1, 1)
zh <- (border$strike_zone_top - border$strike_zone_bottom) / 2
dv <- zh + BALL_RADIUS_FT - abs(border$zone_z) * zh
dh <- ZONE_HALF_WIDTH - abs(border$plate_x)
side <- abs(dh) < abs(dv)
border$edge <- ifelse(side, ifelse(border$plate_x * hand_sign > 0, "arm", "glove"), ifelse(border$zone_z > 0, "top", "bottom"))
cal <- border |> summarise(n = n(), strike = mean(is_strike), expected = mean(expected), .by = c(season, edge))
write.csv(cal, file.path(OUT, "calibration_edge.csv"), row.names = FALSE)
# Per pitcher x pitch type, career: traits of that pitch and strikes above expected.
pt <- border |> summarise(n = n(), sae = mean(is_strike - expected), velo = mean(release_speed),
                          ivb_in = 12 * mean(ind_vert_break), hb_in = 12 * mean(horiz_break_arm),
                          z0 = mean(z0), ext = mean(extension), top = mean(edge == "top"), bottom = mean(edge == "bottom"),
                          arm = mean(edge == "arm"), glove = mean(edge == "glove"), outside = mean(zone_edge_dist > 0),
                          lhp = mean(pitch_hand == "L"),
                          .by = c(pitcher, pitch_type))
write.csv(pt, file.path(OUT, "pitcher_type_traits.csv"), row.names = FALSE)
# Valdez / Gallen by edge and pitch type
foc <- border |> filter(as.character(pitcher) %in% c("664285", "668678")) |>
  summarise(n = n(), strike = mean(is_strike), expected = mean(expected), .by = c(pitcher, pitch_type, edge))
write.csv(foc, file.path(OUT, "focus_edge.csv"), row.names = FALSE)
# Pitcher-level SAE by edge, every pitcher with 1000+ border pitches
pe <- border |> summarise(n = n(), sae = mean(is_strike - expected), .by = c(pitcher, edge))
write.csv(pe, file.path(OUT, "pitcher_edge_sae.csv"), row.names = FALSE)
message("done")

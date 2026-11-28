# Deck analysis: strike-probability heat maps and pitcher traits behind framing spread.
# Run from the project root. Writes CSVs to output/deck/ (or the folder given as the first argument).
OUT <- {a <- commandArgs(trailingOnly = TRUE); if (length(a)) a[1] else "output/deck"}
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
for (f in c("R/00_constants.R", "R/02_data_clean.R", "R/03_model.R", "R/04_decompose.R")) source(f)
suppressMessages(library(dplyr))

called <- readRDS(file.path(DIR_PROCESSED, "called_pitches.rds"))
border <- filter_border_pitches(called)
career <- read.csv(file.path(DIR_TABLES, "leaderboard_pitcher_career.csv"), colClasses = c(player_id = "character"))

# ---- Pitcher traits -----------------------------------------------------------------
hand_sign <- ifelse(border$pitch_hand == "R", -1, 1)
zh <- (border$strike_zone_top - border$strike_zone_bottom) / 2
dv <- zh + BALL_RADIUS_FT - abs(border$zone_z) * zh   # signed vertical distance to edge (ft)
dh <- ZONE_HALF_WIDTH - abs(border$plate_x)           # signed horizontal distance to edge (ft)
side <- abs(dh) < abs(dv)
border$edge <- ifelse(side, ifelse(border$plate_x * hand_sign > 0, "arm", "glove"),
                      ifelse(border$zone_z > 0, "top", "bottom"))
# Horizontal break toward the outside of the edge the pitch is on (side edges only):
# positive = the pitch is still moving away from the zone as it crosses the edge.
border$break_away <- ifelse(side, border$horiz_break_arm * sign(border$plate_x * hand_sign), NA)

all_called <- called |>
  mutate(wild = zone_edge_dist > 1) |>
  summarise(wild_share = mean(wild), sd_x = sd(plate_x), sd_z = sd(zone_z), .by = pitcher)

traits <- border |>
  summarise(
    n = n(),
    outside_share = mean(zone_edge_dist > 0),
    top = mean(edge == "top"), bottom = mean(edge == "bottom"),
    arm = mean(edge == "arm"), glove = mean(edge == "glove"),
    break_away_in = 12 * mean(break_away, na.rm = TRUE),
    velo = mean(release_speed), ivb_in = 12 * mean(ind_vert_break),
    hb_arm_in = 12 * mean(horiz_break_arm),
    ff = mean(pitch_type == "FF"), si = mean(pitch_type == "SI"), fc = mean(pitch_type == "FC"),
    breaking = mean(pitch_group == "breaking"), offspeed = mean(pitch_group == "offspeed"),
    lhp = mean(pitch_hand == "L"),
    .by = pitcher) |>
  mutate(player_id = as.character(pitcher)) |>
  inner_join(career, by = "player_id") |>
  left_join(mutate(all_called, player_id = as.character(pitcher)) |> select(-pitcher), by = "player_id") |>
  filter(n >= 1000)
write.csv(traits, file.path(OUT, "pitcher_traits.csv"), row.names = FALSE)

# ---- Model expectation for each border pitch -----------------------------------------
gams <- readRDS(file.path(DIR_MODELS, "framing_gams.rds"))
top_ids <- head(traits$player_id[order(-traits$runs_per_1000)], 20)
bot_ids <- head(traits$player_id[order(traits$runs_per_1000)], 20)
focus_ids <- c(top_ids, bot_ids, "664285", "668678")
sub <- border[as.character(border$pitcher) %in% focus_ids, ]
sub$expected <- plogis(predict_pitch_log_odds(gams, sub))
sub$group <- ifelse(as.character(sub$pitcher) %in% top_ids, "top20", "bottom20")
# Catcher's-view location mirrored so the pitcher's arm side is always negative x (as a RHP).
sub$x_arm <- sub$plate_x * ifelse(sub$pitch_hand == "R", 1, -1)
write.csv(sub[c("pitcher", "group", "season", "pitch_type", "bat_side", "pitch_hand", "edge",
                "is_strike", "expected", "plate_x", "x_arm", "zone_z", "zone_edge_dist",
                "release_speed", "ind_vert_break", "horiz_break_arm", "count")],
          file.path(OUT, "focus_pitches.csv"), row.names = FALSE)

# Edge-level strikes above expected for top vs bottom groups.
edge_gap <- sub |> filter(group %in% c("top20", "bottom20"),
                          !(as.character(pitcher) %in% c("664285", "668678") & !(as.character(pitcher) %in% c(top_ids, bot_ids)))) |>
  summarise(n = n(), strike = mean(is_strike), expected = mean(expected), .by = c(group, edge)) |>
  mutate(above = strike - expected)
write.csv(edge_gap, file.path(OUT, "edge_gap.csv"), row.names = FALSE)

# ---- Predicted strike-probability surface (fastball model, RHP vs RHB, FF) -----------
m <- gams[["fastball"]]
train_fb <- border[border$pitch_group == "fastball" & border$season %in% TRAIN_SEASONS &
                     border$pitch_type == "FF" & border$pitch_hand == "R", ]
means <- sapply(c("x0_arm", "z0", "extension", "release_speed", "drag", "ind_vert_break", "horiz_break_arm"),
                function(v) mean(train_fb[[v]]))
grid <- expand.grid(plate_x = seq(-1.4, 1.4, length.out = 113), zone_z = seq(-1.9, 1.9, length.out = 153),
                    count = c("0-0", "3-0", "0-2"), stringsAsFactors = FALSE)
for (v in names(means)) grid[[v]] <- means[[v]]
grid$balls <- as.integer(substr(grid$count, 1, 1)); grid$strikes <- as.integer(substr(grid$count, 3, 3))
grid$is_30 <- as.integer(grid$count == "3-0")
grid$count <- factor(grid$count, levels = levels(border$count))
grid$outs <- 0
grid$bat_side <- factor("R", levels = levels(border$bat_side))
grid$pitch_hand <- factor("R", levels = levels(border$pitch_hand))
grid$pitch_type <- "FF"
grid$pitch_group <- factor("fastball", levels = levels(border$pitch_group))
grid$pitcher <- train_fb$pitcher[1]; grid$catcher <- train_fb$catcher[1]
grid$p <- plogis(predict_pitch_log_odds(list(fastball = m), grid))
write.csv(grid[c("plate_x", "zone_z", "count", "p")], file.path(OUT, "strike_surface.csv"), row.names = FALSE)

# Same surface, sinker vs four-seamer with each pitch type's own mean traits (RHP vs RHB, 0-0).
st <- lapply(c("FF", "SI"), function(pt) {
  d <- border[border$pitch_group == "fastball" & border$season %in% TRAIN_SEASONS &
                border$pitch_type == pt & border$pitch_hand == "R", ]
  g <- grid[grid$count == "0-0", ]
  for (v in names(means)) g[[v]] <- mean(d[[v]])
  g$pitch_type <- pt
  g$p <- plogis(predict_pitch_log_odds(list(fastball = m), g))
  g$pt <- pt
  g[c("plate_x", "zone_z", "pt", "p")]
})
write.csv(do.call(rbind, st), file.path(OUT, "surface_ff_si.csv"), row.names = FALSE)
message("done")

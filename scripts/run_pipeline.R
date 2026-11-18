# End-to-end pipeline. Run from the project root.
for (f in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) source(f)

# Columns kept after cleaning (the raw Statcast table has ~120; six seasons of all of them
# do not fit comfortably in memory).
KEEP_COLUMNS <- c(
  "season", "pitcher", "catcher", "batter_id", "is_strike", "count", "balls", "strikes",
  "is_30", "outs", "bat_side", "pitch_hand", "pitch_type", "pitch_group", "zone_edge_dist",
  "strike_zone_top", "strike_zone_bottom", GAM_CHARACTERISTICS)

# is_strike is the umpire's initial call: pitches overturned by an ABS challenge (2026 on)
# are restored to the call on the field (add_initial_call()). ABS seasons also get plate
# location at the front of the plate and a stance-based zone, as in earlier seasons
# (restate_plate_depth(), restate_abs_zone()); seasons are cleaned in order so each ABS
# season's zone can come from the batters' earlier seasons.
called <- list()
for (season in sort(SEASONS)) {
  raw <- fetch_statcast_season(season)
  zone_reference <- NULL
  if (season >= ABS_FIRST_SEASON) {
    prior <- dplyr::bind_rows(called)
    zone_reference <- stance_zone_reference(prior[prior$season < ABS_FIRST_SEASON, ],
                                            raw[!is.na(raw$strike_zone_top), ])
    readr::write_csv(zone_reference, file.path(DIR_TABLES, sprintf("stance_zone_reference_%d.csv", season)))
  }
  called[[as.character(season)]] <- clean_pitches(
    raw, challenges = fetch_abs_challenges(season, raw$game_id),
    zone_reference = zone_reference)[KEEP_COLUMNS]
  rm(raw)
}
called <- dplyr::bind_rows(called)
readr::write_rds(called, file.path(DIR_PROCESSED, "called_pitches.rds"))

# Framing opportunities: pitches near the zone's edge. Models are fit on TRAIN_SEASONS;
# HOLDOUT_SEASON is predicted with them.
border <- filter_border_pitches(called)
readr::write_csv(
  dplyr::count(border, season, pitch_group, name = "n_pitches") |>
    dplyr::mutate(n_called = as.integer(table(called$season, called$pitch_group)[
      cbind(as.character(season), as.character(pitch_group))])),
  file.path(DIR_TABLES, "framing_opportunities.csv"))

# Smooth model per pitch group (stage a); pitch log-odds for every season from it.
gams <- fit_framing_gams(border[border$season %in% TRAIN_SEASONS, ])
readr::write_rds(gams, file.path(DIR_MODELS, "framing_gams.rds"))
border$pitch_log_odds <- predict_pitch_log_odds(gams, border)
train <- border[border$season %in% TRAIN_SEASONS, ]
holdout <- border[border$season == HOLDOUT_SEASON, ]

# Player x pitch-type effects over all training seasons (stage b).
type_model <- fit_player_type_effects(train, train$pitch_log_odds)
readr::write_rds(type_model, file.path(DIR_MODELS, "framing_player_type_model.rds"))
readr::write_csv(player_variance_components(type_model),
                 file.path(DIR_TABLES, "player_variance_components.csv"))

# Out of sample: predict the holdout season with models fit on the training seasons,
# from the pitch alone and with training-season player effects added; then the same with the
# intercept recalibrated to the holdout season (recalibrate_intercept()), which removes the
# season's drift in overall strike rate. Pitch-level metrics barely register player effects
# (a percent or two of strike probability); leaderboard_stability.csv tests framing as a skill.
holdout_eta <- add_player_effects(type_model, holdout, holdout$pitch_log_odds)
holdout_metrics <- dplyr::bind_rows(
  cbind(sample = "train", predictors = "pitch",
        classification_metrics(train$is_strike, plogis(train$pitch_log_odds))),
  cbind(sample = "train", predictors = "pitch + players",
        classification_metrics(train$is_strike, plogis(add_player_effects(type_model, train, train$pitch_log_odds)))),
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

# Season leaderboards: stage b refit within each season on the same pitch log-odds, then
# each player's effects converted to framing runs.
season_runs <- purrr::map(SEASONS, function(season) {
  pitches <- border[border$season == season, ]
  model <- fit_player_type_effects(pitches, pitches$pitch_log_odds)
  dplyr::mutate(pitches[c("season", "pitcher", "catcher", "pitch_type")],
                pitcher_runs = player_framing_runs(model, pitches, "pitcher"),
                catcher_runs = player_framing_runs(model, pitches, "catcher"))
}) |> dplyr::bind_rows()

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

# Effect of each pitch characteristic, within each pitch group: set it to the group's mean,
# everything else as pitched. Collinearity flags characteristics whose counterfactual is
# extrapolation (the others nearly determine it).
characteristic_effects <- purrr::imap(gams, function(gam, group) {
  pitches <- train[train$pitch_group == group, ]
  data <- prepare_gam_data(pitches, gam_pitch_types(gam))
  collinearity <- characteristic_collinearity(pitches)
  purrr::map(GAM_CHARACTERISTICS, function(feature) {
    eff <- mean_substitution_effect(gam, pitches, feature, data = data)
    data.frame(pitch_group = group, feature = feature,
               mean_abs_delta_prob = mean(abs(eff$delta_prob)),
               mean_abs_delta_runs = mean(abs(strike_prob_to_runs(eff$delta_prob, pitches$count))),
               r2_on_others = collinearity$r2_on_others[collinearity$feature == feature])
  }) |> dplyr::bind_rows()
}) |> dplyr::bind_rows()
readr::write_csv(characteristic_effects, file.path(DIR_TABLES, "characteristic_effects.csv"))

save_figure(plot_runs_distribution(boards$pitcher,
                                   sprintf("Pitcher framing runs per 1,000 opportunities (%d+ per season)",
                                           MIN_FRAMING_OPPS)),
            "pitcher_framing_runs.png")

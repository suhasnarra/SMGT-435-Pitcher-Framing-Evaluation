# Pipeline steps: count values, the framing model and leaderboards, and the Savant comparison.
# Run from the project root. scripts/ calls these one at a time; R/full_pipeline.R runs all.

#' Evaluate `expr`, printing how long it took under `label`.
timed <- function(label, expr) {
  start <- Sys.time()
  value <- force(expr)
  message(sprintf("[%s] %s: %.1f min", format(Sys.time(), "%H:%M:%S"), label,
                  as.numeric(difftime(Sys.time(), start, units = "mins"))))
  invisible(value)
}

#' Count values from COUNT_VALUE_SEASONS -> data/count_values.csv, and reload COUNT_VALUES.
run_count_values <- function(seasons = COUNT_VALUE_SEASONS) {
  cv <- count_values(fetch_statcast_seasons(seasons))
  readr::write_csv(cv, COUNT_VALUES_PATH)
  COUNT_VALUES <<- stats::setNames(cv$value, cv$count)
  invisible(cv)
}

#' Clean every season (is_strike is the umpire's initial call; ABS seasons get plate location
#' at the front of the plate and a stance-based zone, as in earlier seasons). Seasons are
#' cleaned in order so each ABS season's zone can come from the batters' earlier seasons.
#' Keeps only the columns the models read: six seasons of all ~120 do not fit in memory.
clean_all_seasons <- function(seasons = SEASONS) {
  keep <- c("season", "pitcher", "catcher", "batter_id", "is_strike", "count", "balls",
            "strikes", "is_30", "outs", "bat_side", "pitch_hand", "pitch_type", "pitch_group",
            "zone_edge_dist", "strike_zone_top", "strike_zone_bottom", GAM_CHARACTERISTICS)
  called <- list()
  for (season in sort(seasons)) {
    raw <- fetch_statcast_season(season)
    zone_reference <- NULL
    if (season >= ABS_FIRST_SEASON) {
      prior <- dplyr::bind_rows(called)
      zone_reference <- stance_zone_reference(prior[prior$season < ABS_FIRST_SEASON, ],
                                              raw[!is.na(raw$strike_zone_top), ])
      readr::write_csv(zone_reference,
                       file.path(DIR_TABLES, sprintf("stance_zone_reference_%d.csv", season)))
    }
    called[[as.character(season)]] <- clean_pitches(
      raw, challenges = fetch_abs_challenges(season, raw$game_id),
      zone_reference = zone_reference)[keep]
    rm(raw)
  }
  dplyr::bind_rows(called)
}

#' The framing model end to end: clean, fit the pitch model on TRAIN_SEASONS, fit player
#' effects (pooled and per season), and write the holdout check, leaderboards,
#' characteristic effects, and figure. Returns the season leaderboards.
run_pipeline <- function() {
  called <- timed("clean", clean_all_seasons())
  readr::write_rds(called, file.path(DIR_PROCESSED, "called_pitches.rds"))

  # Framing opportunities: pitches near the zone's edge.
  border <- filter_border_pitches(called)
  readr::write_csv(
    dplyr::count(border, season, pitch_group, name = "n_pitches") |>
      dplyr::mutate(n_called = as.integer(table(called$season, called$pitch_group)[
        cbind(as.character(season), as.character(pitch_group))])),
    file.path(DIR_TABLES, "framing_opportunities.csv"))
  rm(called)

  # Stage a: smooth pitch model per pitch group; pitch log-odds for every season from it.
  gams <- timed("fit pitch models", fit_framing_gams(border[border$season %in% TRAIN_SEASONS, ]))
  readr::write_rds(gams, file.path(DIR_MODELS, "framing_gams.rds"))
  border$pitch_log_odds <- timed("predict pitch log-odds", predict_pitch_log_odds(gams, border))
  train <- border[border$season %in% TRAIN_SEASONS, ]
  holdout <- border[border$season == HOLDOUT_SEASON, ]

  # Stage b: player effects pooled over the training seasons (variance components, holdout
  # check) and refit within each season (leaderboards), in parallel. Each season's fit is
  # converted to framing runs in its worker, so only the runs come back.
  fits <- timed("fit player effects", par_lapply(c("pooled", as.character(SEASONS)), function(s) {
    if (s == "pooled") return(fit_player_type_effects(train, train$pitch_log_odds))
    pitches <- border[border$season == as.integer(s), ]
    model <- fit_player_type_effects(pitches, pitches$pitch_log_odds)
    dplyr::mutate(pitches[c("season", "pitcher", "catcher", "pitch_type")],
                  pitcher_runs = player_framing_runs(model, pitches, "pitcher"),
                  catcher_runs = player_framing_runs(model, pitches, "catcher"))
  }))
  type_model <- fits[[1]]
  season_runs <- dplyr::bind_rows(fits[-1])
  readr::write_rds(type_model, file.path(DIR_MODELS, "framing_player_type_model.rds"))
  readr::write_csv(player_variance_components(type_model),
                   file.path(DIR_TABLES, "player_variance_components.csv"))

  # Out of sample: the holdout season predicted with models fit on the training seasons,
  # from the pitch alone and with training-season player effects; then the same with the
  # intercept recalibrated to the holdout season, which removes the season's drift in
  # overall strike rate. Pitch-level metrics barely register player effects (a percent or
  # two of strike probability); leaderboard_stability.csv tests framing as a skill.
  holdout_eta <- add_player_effects(type_model, holdout, holdout$pitch_log_odds)
  holdout_metrics <- dplyr::bind_rows(
    cbind(sample = "train", predictors = "pitch",
          classification_metrics(train$is_strike, plogis(train$pitch_log_odds))),
    cbind(sample = "train", predictors = "pitch + players",
          classification_metrics(train$is_strike,
                                 plogis(add_player_effects(type_model, train, train$pitch_log_odds)))),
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

  # Leaderboards: framing runs by season, by pitch type, and over all seasons.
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

  # Effect of each pitch characteristic, within each pitch group: set it to the group's
  # mean, everything else as pitched. Collinearity flags characteristics whose
  # counterfactual is extrapolation (the others nearly determine it).
  characteristic_effects <- timed("characteristic effects", par_lapply(names(gams), function(group) {
    gam <- gams[[group]]
    pitches <- train[train$pitch_group == group, ]
    data <- prepare_gam_data(pitches, gam_pitch_types(gam))
    eta <- stats::predict(gam, newdata = data, type = "link")
    collinearity <- characteristic_collinearity(pitches)
    dplyr::bind_rows(lapply(GAM_CHARACTERISTICS, function(feature) {
      eff <- mean_substitution_effect(gam, pitches, feature, data = data, eta = eta)
      data.frame(pitch_group = group, feature = feature,
                 mean_abs_delta_prob = mean(abs(eff$delta_prob)),
                 mean_abs_delta_runs = mean(abs(strike_prob_to_runs(eff$delta_prob, pitches$count))),
                 r2_on_others = collinearity$r2_on_others[collinearity$feature == feature])
    }))
  })) |> dplyr::bind_rows()
  readr::write_csv(characteristic_effects, file.path(DIR_TABLES, "characteristic_effects.csv"))

  # Figures for the write-up.
  save_figure(plot_runs_distribution(boards$pitcher,
                                     sprintf("Pitcher framing runs per 1,000 opportunities (%d+ per season)",
                                             MIN_FRAMING_OPPS)),
              "pitcher_framing_runs.png")
  save_figure(plot_leaderboard_extremes(boards$catcher_career, "Catcher framing runs, 2021-2026"),
              "catcher_leaderboard.png", height = 6)
  save_figure(plot_leaderboard_extremes(boards$pitcher_career, "Pitcher framing runs, 2021-2026"),
              "pitcher_leaderboard.png", height = 6)
  save_figure(plot_stability(boards$catcher, boards$pitcher), "stability.png", width = 9, height = 4.5)
  save_figure(plot_variance_components(player_variance_components(type_model)),
              "variance_components.png", height = 3)
  save_figure(plot_characteristic_effects(characteristic_effects), "characteristic_effects.png",
              width = 10, height = 4.5)
  invisible(boards)
}

#' Compare the season leaderboards (from run_pipeline()) with Baseball Savant's framing
#' leaderboards in DIR_SAVANT; `download = TRUE` refreshes those CSVs first.
run_savant_comparison <- function(download = FALSE) {
  if (download) {
    dir.create(DIR_SAVANT, recursive = TRUE, showWarnings = FALSE)
    for (type in c("catcher", "pitcher")) for (season in SEASONS) {
      url <- sprintf(paste0("https://baseballsavant.mlb.com/leaderboard/catcher-framing?type=%s",
                            "&seasonStart=%d&seasonEnd=%d&team=&min=1&csv=true"), type, season, season)
      utils::download.file(url, file.path(DIR_SAVANT, sprintf("%s_%d.csv", type, season)), quiet = TRUE)
    }
  }
  agreement <- list()
  for (type in c("catcher", "pitcher")) {
    board <- as.data.frame(readr::read_csv(file.path(DIR_TABLES, sprintf("leaderboard_%s.csv", type)),
                                           col_types = readr::cols(player_id = "c"), progress = FALSE))
    joined <- join_reference(board, read_savant_framing(type))
    if (!nrow(joined)) next  # no qualifying players match Savant's leaderboard
    readr::write_csv(dplyr::arrange(joined, dplyr::desc(season), dplyr::desc(framing_runs)),
                     file.path(DIR_TABLES, sprintf("savant_comparison_%s.csv", type)))
    agreement[[type]] <- reference_agreement(joined)
  }
  agreement <- dplyr::bind_rows(agreement, .id = "player")
  readr::write_csv(agreement, file.path(DIR_TABLES, "savant_agreement.csv"))
  comparisons <- dplyr::bind_rows(lapply(c(Catchers = "catcher", Pitchers = "pitcher"), function(type) {
    path <- file.path(DIR_TABLES, sprintf("savant_comparison_%s.csv", type))
    if (file.exists(path)) readr::read_csv(path, col_types = readr::cols(player_id = "c"), progress = FALSE)
  }), .id = "player")
  if (nrow(comparisons)) save_figure(plot_savant_agreement(comparisons), "savant_agreement.png", width = 9, height = 4.5)
  agreement
}

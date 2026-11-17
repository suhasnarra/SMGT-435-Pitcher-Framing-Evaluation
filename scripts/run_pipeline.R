# End-to-end pipeline. Run from the project root.
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)

pitches <- fetch_statcast_seasons(SEASONS)
called <- clean_pitches(pitches)
readr::write_rds(called, file.path(DIR_PROCESSED, "called_pitches.rds"))

# Additive baseline: glmer linear in the standardized features.
baseline <- fit_framing_model(standardize_features(called))
readr::write_rds(baseline, file.path(DIR_MODELS, "framing_model_additive.rds"))

# Smooth model with interactions (stage a), then player x pitch-type effects (stage b).
gam <- fit_framing_gam(called)
readr::write_rds(gam, file.path(DIR_MODELS, "framing_gam.rds"))
type_model <- fit_player_type_effects(gam, called)
readr::write_rds(type_model, file.path(DIR_MODELS, "framing_player_type_model.rds"))

readr::write_csv(player_variance_components(type_model),
                 file.path(DIR_TABLES, "player_variance_components.csv"))
for (group in c("pitcher", "pitcher_type", "catcher", "catcher_type")) {
  readr::write_csv(extract_player_effects(type_model, group),
                   file.path(DIR_TABLES, sprintf("%s_effects.csv", group)))
}

# Effect of each pitch characteristic: set it to the population mean, everything else as pitched.
gam_data <- prepare_gam_data(called)
characteristic_effects <- purrr::map(GAM_CHARACTERISTICS, function(feature) {
  eff <- mean_substitution_effect(gam, called, feature, data = gam_data)
  data.frame(feature = feature,
             mean_abs_delta_prob = mean(abs(eff$delta_prob)),
             mean_abs_delta_runs = mean(abs(strike_prob_to_runs(eff$delta_prob, called$count))))
}) |> dplyr::bind_rows()
readr::write_csv(characteristic_effects, file.path(DIR_TABLES, "characteristic_effects.csv"))

save_figure(plot_effect_distribution(extract_player_effects(type_model, "pitcher"),
                                     "Pitcher framing effects"),
            "pitcher_effects.png")

# End-to-end pipeline. Run from the project root.
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)

pitches <- purrr::map_dfr(SEASONS, fetch_statcast_season)
called <- pitches |> filter_called_pitches() |> standardize_characteristics()
readr::write_rds(called, file.path(DIR_PROCESSED, "called_pitches.rds"))

model <- fit_framing_model(called)
readr::write_rds(model, file.path(DIR_MODELS, "framing_model.rds"))

catcher_effects <- extract_player_effects(model, "catcher")
pitcher_effects <- extract_player_effects(model, "pitcher")
readr::write_csv(catcher_effects, file.path(DIR_TABLES, "catcher_effects.csv"))
readr::write_csv(pitcher_effects, file.path(DIR_TABLES, "pitcher_effects.csv"))

save_figure(plot_effect_distribution(pitcher_effects, "Pitcher framing effects"),
            "pitcher_effects.png")

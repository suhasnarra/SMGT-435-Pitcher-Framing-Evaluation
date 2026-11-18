# Count value (SMGT 435 notes, sec. 4.2): v(c) is the average linear weight of the plate
# appearance (PA) outcome over PAs that pass through count c. Four-ball counts take the
# walk's linear weight and three-strike counts the strikeout's. Values are from the batter's
# side (runs), from COUNT_VALUE_SEASONS. Writes data/count_values.csv, which
# R/00_constants.R loads as COUNT_VALUES.
# Run from the project root: Rscript scripts/compute_count_values.R

# PA outcomes that are not the result of pitches thrown in the PA.
NON_PITCH_OUTCOMES <- c("intent_walk", "truncated_pa")

#' One row per PA: outcome, base-out state at the start, runs on the play, and runs
#' scored from the start of the PA to the end of the half-inning.
plate_appearances <- function(pitches) {
  pitches |>
    dplyr::arrange(game_id, event_index, pitch_number) |>
    dplyr::summarise(
      outcome = dplyr::last(events), inning = inning[1], half = half_inning[1],
      state = paste0(outs[1], ":", +!is.na(pre_runner_1b_id[1]), +!is.na(pre_runner_2b_id[1]),
                     +!is.na(pre_runner_3b_id[1])),
      score = bat_score[1], runs_on_play = dplyr::last(post_bat_score) - bat_score[1],
      .by = c(game_id, event_index)
    ) |>
    dplyr::mutate(runs_to_end = max(score + runs_on_play) - score,
                  next_state = dplyr::lead(state), .by = c(game_id, inning, half))
}

#' Linear weight of each outcome: mean change in base-out run expectancy plus runs scored.
#' Run expectancy uses innings 1-8 only (later innings can end early).
linear_weights <- function(pas) {
  re <- with(dplyr::filter(pas, inning <= 8), tapply(runs_to_end, state, mean))
  lw <- pas |>
    dplyr::filter(!is.na(outcome)) |>
    dplyr::mutate(lw = dplyr::coalesce(re[next_state], 0) - re[state] + runs_on_play) |>
    dplyr::summarise(lw = mean(lw), .by = outcome)
  setNames(lw$lw, lw$outcome)
}

#' Count value for every count, including the PA-ending counts (4 balls, 3 strikes).
#' Each PA counts once per count it passes through (two-strike fouls repeat counts).
count_values <- function(pitches) {
  pas <- plate_appearances(pitches)
  lw <- linear_weights(pas)
  live <- pitches |>
    dplyr::distinct(game_id, event_index, balls, strikes) |>
    dplyr::inner_join(dplyr::select(pas, game_id, event_index, outcome), by = c("game_id", "event_index")) |>
    dplyr::filter(outcome %in% setdiff(names(lw), NON_PITCH_OUTCOMES)) |>
    dplyr::summarise(value = mean(lw[outcome]), n = dplyr::n(), .by = c(balls, strikes)) |>
    dplyr::transmute(count = paste(balls, strikes, sep = "-"), value, n)
  ending <- data.frame(count = c(paste(4, 0:2, sep = "-"), paste(0:3, 3, sep = "-")),
                       value = unname(lw[c(rep("walk", 3), rep("strikeout", 4))]))
  dplyr::bind_rows(live, ending) |> dplyr::arrange(count)
}

if (sys.nframe() == 0L) {
  for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f)
  cv <- count_values(fetch_statcast_seasons(COUNT_VALUE_SEASONS))
  print(cv, digits = 3)
  readr::write_csv(cv, COUNT_VALUES_PATH)
}

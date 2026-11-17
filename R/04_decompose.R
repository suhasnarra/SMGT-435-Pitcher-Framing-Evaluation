# Converting model output into framing runs.

#' Convert a change in strike probability into runs.
strike_prob_to_runs <- function(delta_prob, runs_per_strike = RUNS_PER_STRIKE) {
  delta_prob * runs_per_strike
}

#' Extract random intercepts for a grouping factor ("pitcher" or "catcher").
extract_player_effects <- function(model, group) {
  re <- lme4::ranef(model)[[group]]
  data.frame(player_id = rownames(re), effect = re[["(Intercept)"]], row.names = NULL)
}

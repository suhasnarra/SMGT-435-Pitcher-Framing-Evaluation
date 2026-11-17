# Converting model output into framing runs, using count values (SMGT 435 notes, sec. 4.4).
# Runs are from the defense's side: positive = runs saved.

#' Run value of a called strike over a ball in each "balls-strikes" count: v(c+ball) - v(c+strike).
strike_run_value <- function(count, values = COUNT_VALUES) {
  bs <- matrix(as.integer(unlist(strsplit(as.character(count), "-"))), ncol = 2, byrow = TRUE)
  unname(values[paste(bs[, 1] + 1, bs[, 2], sep = "-")] - values[paste(bs[, 1], bs[, 2] + 1, sep = "-")])
}

#' Framing run value of a called pitch: observed count value minus its expectation given
#' strike probability p. Equals -r^F in the notes; the model splits it among players.
framing_run_value <- function(is_strike, p, count, values = COUNT_VALUES) {
  strike_prob_to_runs(is_strike - p, count, values)
}

#' Convert a change in strike probability into runs, at each pitch's count.
strike_prob_to_runs <- function(delta_prob, count, values = COUNT_VALUES) {
  delta_prob * strike_run_value(count, values)
}

#' Extract random intercepts for a grouping factor ("pitcher" or "catcher").
extract_player_effects <- function(model, group) {
  re <- lme4::ranef(model)[[group]]
  data.frame(player_id = rownames(re), effect = re[["(Intercept)"]], row.names = NULL)
}

# Stuff runs for each pitch, with an exact split by trait. Sourced by deck_03 and deck_04.
#
# Joint counterfactual: set all stuff traits to the pitch type's 2021-25 average and re-predict
# with the stage-1 GAMs (player terms excluded). dp = p(eta) - p(eta_cf).
#
# Exact split: no model term involves two stuff traits, so the log-odds change is additive by
# trait. deta_k = eta - eta(trait k alone set to average), and sum_k deta_k = eta - eta_cf.
# Each trait gets its share of the joint probability change:
#   dp_k = deta_k * dp / deta      (secant slope dp / deta > 0; p(1 - p) when deta ~ 0)
# so the trait parts sum exactly to the joint change for every pitch, do not depend on the
# order traits are changed, and keep their signs (Shapley / integrated gradients for an
# additive model). Also returns the simple one-at-a-time probability changes, for comparison.
STUFF_TRAITS <- c("x0_arm", "z0", "extension", "release_speed", "drag", "ind_vert_break", "horiz_break_arm")

stuff_split <- function(gams, d, means, traits = STUFF_TRAITS) {
  idx <- match(as.character(d$pitch_type), as.character(means$pitch_type))
  predict_cf <- function(vars) {
    cf <- d
    for (v in vars) cf[[v]] <- means[[v]][idx]
    predict_pitch_log_odds(gams, cf)
  }
  eta <- predict_pitch_log_odds(gams, d)
  eta_cf <- predict_cf(traits)
  p <- plogis(eta)
  dp <- p - plogis(eta_cf)
  deta <- eta - eta_cf
  slope <- ifelse(abs(deta) < 1e-8, p * (1 - p), dp / deta)
  out <- data.frame(eta = eta, all = strike_prob_to_runs(dp, d$count))
  deta_sum <- 0
  simple_sum <- 0
  for (v in traits) {
    eta_k <- predict_cf(v)
    deta_k <- eta - eta_k
    deta_sum <- deta_sum + deta_k
    out[[v]] <- strike_prob_to_runs(deta_k * slope, d$count)
    simple_sum <- simple_sum + strike_prob_to_runs(p - plogis(eta_k), d$count)
  }
  out$simple_sum <- simple_sum
  attr(out, "max_additivity_error") <- max(abs(deta_sum - deta))
  out
}

# Called-pitch (strike probability) models with crossed pitcher and catcher effects.
#
# 1. Additive baseline: a glmer, linear in the standardized CALLED_PITCH_FEATURES.
# 2. Smooth model, in two stages:
#    a. mgcv::bam with smooth main effects, separate pairwise interaction surfaces (ti),
#       and overall pitcher and catcher random intercepts.
#    b. lme4::glmer on stage a's pitch prediction (as an offset), splitting each player's
#       effect into an overall part and a pitch-type-specific part. bam stores every
#       random-effect level as a dense coefficient, so the ~4,400 player x pitch-type
#       levels made a one-stage fit run past 10 minutes on 60k pitches; lme4 keeps them
#       sparse.

# ---- Additive baseline (glmer) -------------------------------------------------------

#' Build the baseline formula: fixed effects for the called-pitch features,
#' crossed random intercepts for pitcher and catcher.
framing_formula <- function(features = CALLED_PITCH_FEATURES) {
  stats::as.formula(paste(
    "is_strike ~", paste(features, collapse = " + "),
    "+ (1 | pitcher) + (1 | catcher)"
  ))
}

#' Fit the crossed random-effects logistic model. Features should be standardized first
#' (standardize_features()): the trajectory terms differ in scale by orders of magnitude.
#' nAGQ = 0 estimates the fixed effects inside the penalized IRLS step instead of by the
#' optimizer: with the full 21-feature HW2 set, the Laplace fit (nAGQ = 1) ran past bobyqa's
#' evaluation limit on a 60k-pitch sample (6 min), while nAGQ = 0 converged in seconds with fixed
#' effects and variance components within ~1% of it.
fit_framing_model <- function(pitches, formula = framing_formula(), nAGQ = 0) {
  lme4::glmer(formula, data = pitches, family = stats::binomial(), nAGQ = nAGQ,
              control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5)))
}

# ---- Smooth model with interactions and pitch-type effects (mgcv::bam) ---------------

#' Add the grouping and contrast factors the smooth model needs:
#'   pitcher_type, catcher_type  player x pitch-type groups for pitch-type-specific effects
#'   *_diff                      ordered factors: a by= smooth on an ordered factor fits one
#'                               difference surface per level against the first level
#'                               (0 balls, 0 strikes, four-seam fastball)
prepare_gam_data <- function(pitches) {
  pitches |>
    dplyr::mutate(
      pitcher = droplevels(pitcher),
      catcher = droplevels(catcher),
      pitch_type = droplevels(pitch_type),
      pitcher_type = droplevels(interaction(pitcher, pitch_type, sep = ":")),
      catcher_type = droplevels(interaction(catcher, pitch_type, sep = ":")),
      pitch_type_diff = factor(pitch_type, levels = levels(pitch_type), ordered = TRUE),
      balls_diff = factor(balls, levels = 0:3, ordered = TRUE),
      strikes_diff = factor(strikes, levels = 0:2, ordered = TRUE)
    )
}

#' Smooth model formula (link scale = log-odds of a called strike):
#'   location   one strike-zone surface per batter side, plus difference surfaces by
#'              balls, strikes (the zone grows at 3-0 and shrinks at 0-2), and pitch type
#'   pitch      a smooth main effect for each characteristic
#'   pairwise   interactions with a physical reason, fit without their main effects (ti):
#'              height x induced vertical break, height x speed, plate_x x horizontal break
#'              (by batter side, since break toward or away from the batter flips with side)
#'   players    s(..., bs = "re") overall pitcher and catcher random intercepts, so the
#'              smooths are not credited with what a player does (pitch-type-specific
#'              player effects are added in stage b, fit_player_type_effects())
framing_gam_formula <- function() {
  is_strike ~ bat_side + count + pitch_type + outs +
    te(plate_x, zone_z, by = bat_side, k = c(10, 8)) +
    te(plate_x, zone_z, by = balls_diff, k = c(5, 5)) +
    te(plate_x, zone_z, by = strikes_diff, k = c(5, 5)) +
    te(plate_x, zone_z, by = pitch_type_diff, k = c(5, 5)) +
    s(x0) + s(z0) + s(extension) + s(release_speed) + s(ay) +
    s(ind_vert_break) + s(horiz_break) +
    ti(zone_z, ind_vert_break) + ti(zone_z, release_speed) +
    ti(plate_x, horiz_break, by = bat_side) +
    s(pitcher, bs = "re") + s(catcher, bs = "re")
}

#' Fit the smooth model. Takes cleaned, unstandardized pitches (smooths are on the
#' original scale, so their plots read in feet, mph, and half-zones).
fit_framing_gam <- function(pitches, formula = framing_gam_formula(), threads = MODEL_THREADS) {
  mgcv::bam(formula, data = prepare_gam_data(pitches), family = stats::binomial(),
            method = "fREML", discrete = TRUE, nthreads = threads)
}

#' Random effects of one s(..., bs = "re") term (e.g. "pitcher", "catcher_type"), by level.
extract_gam_effects <- function(model, term) {
  b <- stats::coef(model)
  idx <- grep(paste0("^s\\(", term, "\\)\\."), names(b))
  data.frame(level = levels(model$model[[term]]), effect = unname(b[idx]), row.names = NULL)
}

#' Stage b: split player effects into overall and pitch-type-specific parts. The offset
#' is the smooth model's log-odds for each pitch without its player terms, so these random
#' effects measure what pitchers and catchers add beyond the pitch itself.
fit_player_type_effects <- function(gam_model, pitches, data = prepare_gam_data(pitches)) {
  data$pitch_log_odds <- as.numeric(stats::predict(
    gam_model, newdata = data, type = "link", exclude = c("s(pitcher)", "s(catcher)")))
  lme4::glmer(is_strike ~ 1 + offset(pitch_log_odds) + (1 | pitcher) + (1 | pitcher_type) +
                (1 | catcher) + (1 | catcher_type),
              data = data, family = stats::binomial(), nAGQ = 0,
              control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5)))
}

#' Standard deviation (log-odds) of each player random effect in the stage b model: how much
#' of a player's effect is overall versus specific to one pitch type.
player_variance_components <- function(model) {
  vc <- as.data.frame(lme4::VarCorr(model))
  data.frame(term = vc$grp, sd = vc$sdcor, share_of_variance = vc$vcov / sum(vc$vcov))
}

#' Effect of a pitch characteristic: the change in log-odds and strike probability when
#' `feature` is set to its population mean and everything else stays as pitched. With
#' interactions, this includes the feature's main effect and every interaction it is in.
mean_substitution_effect <- function(model, pitches, feature, data = prepare_gam_data(pitches)) {
  counterfactual <- data
  counterfactual[[feature]] <- mean(data[[feature]])
  eta <- stats::predict(model, newdata = data, type = "link")
  eta_cf <- stats::predict(model, newdata = counterfactual, type = "link")
  data.frame(feature = feature,
             delta_log_odds = unname(eta - eta_cf),
             delta_prob = unname(stats::plogis(eta) - stats::plogis(eta_cf)))
}

# Crossed random-effects framing model.

#' Build the model formula: fixed effects for the called-pitch features (HW2's
#' xgb_features), crossed random intercepts for pitcher and catcher.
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

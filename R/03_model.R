# Crossed random-effects framing model.

#' Build the model formula: fixed effects for pitch characteristics,
#' crossed random intercepts for pitcher and catcher.
framing_formula <- function(characteristics = PITCH_CHARACTERISTICS) {
  stats::as.formula(paste(
    "is_strike ~", paste(characteristics, collapse = " + "),
    "+ (1 | pitcher) + (1 | catcher)"
  ))
}

#' Fit the crossed random-effects logistic model.
fit_framing_model <- function(pitches, formula = framing_formula()) {
  lme4::glmer(formula, data = pitches, family = stats::binomial(),
              control = lme4::glmerControl(optimizer = "bobyqa"))
}

# Called-pitch (strike probability) model with crossed pitcher and catcher effects, in two
# stages:
#   a. mgcv::bam, one per pitch group (fastball / breaking / offspeed), with smooth main
#      effects, separate pairwise interaction surfaces (ti), and overall pitcher and catcher
#      random intercepts. Fit on framing opportunities (filter_border_pitches()) in
#      TRAIN_SEASONS only.
#   b. lme4::glmer on stage a's pitch prediction (as an offset), splitting each player's
#      effect into an overall part and a pitch-type-specific part. bam stores every
#      random-effect level as a dense coefficient, so the ~4,400 player x pitch-type
#      levels made a one-stage fit run past 10 minutes on 60k pitches; lme4 keeps them
#      sparse.

#' lapply() over forked worker processes (parallel::mclapply; serial on Windows, where
#' forking is unavailable). Stops if any worker fails, instead of returning its error.
par_lapply <- function(X, FUN, workers = MODEL_THREADS) {
  if (.Platform$OS.type == "windows" || workers <= 1 || length(X) <= 1) return(lapply(X, FUN))
  # mclapply warns when a worker errors; the error itself is raised below.
  out <- withCallingHandlers(
    parallel::mclapply(X, FUN, mc.cores = min(workers, length(X)), mc.preschedule = FALSE),
    warning = function(w) if (grepl("resulted in an error", conditionMessage(w))) invokeRestart("muffleWarning"))
  failed <- vapply(out, function(o) is.null(o) || inherits(o, "try-error"), logical(1))
  if (any(failed)) {
    stop("parallel worker failed: ",
         if (is.null(out[[which(failed)[1]]])) "no result (killed?)"
         else conditionMessage(attr(out[[which(failed)[1]]], "condition")))
  }
  out
}

# ---- Stage a: smooth pitch model (mgcv::bam) -------------------------------------------

#' Add the grouping and contrast factors the smooth model needs:
#'   pitcher_type, catcher_type  player x pitch-type groups for pitch-type-specific effects
#'   hand_side                   pitcher hand x batter side (LL, RL, LR, RR)
#'   *_diff                      ordered factors: a by= smooth on an ordered factor fits one
#'                               difference surface per level against the first level
#'                               (0 balls, 0 strikes, not 3-0, the group's first pitch type)
#' `pitch_types` fixes the pitch-type levels, so data predicted on (e.g. a holdout season
#' missing one type) is coded the same way as the data the model was fit on.
prepare_gam_data <- function(pitches, pitch_types = levels(droplevels(pitches$pitch_type))) {
  pitches |>
    dplyr::mutate(
      pitcher = droplevels(pitcher),
      catcher = droplevels(catcher),
      pitch_type = factor(as.character(pitch_type), levels = pitch_types),
      pitcher_type = droplevels(interaction(pitcher, pitch_type, sep = ":")),
      catcher_type = droplevels(interaction(catcher, pitch_type, sep = ":")),
      hand_side = interaction(pitch_hand, bat_side, sep = ""),
      pitch_type_diff = factor(pitch_type, levels = pitch_types, ordered = TRUE),
      balls_diff = factor(balls, levels = 0:3, ordered = TRUE),
      strikes_diff = factor(strikes, levels = 0:2, ordered = TRUE),
      is_30_diff = factor(is_30, levels = 0:1, ordered = TRUE)
    )
}

#' Smooth model formula (link scale = log-odds of a called strike):
#'   location   one strike-zone surface per batter side, plus difference surfaces by
#'              balls, strikes (the zone grows at 3-0 and shrinks at 0-2), the 3-0 count
#'              (is_30: the count factor already has a 3-0 level, so the flag enters as a
#'              zone-shape difference, not a second intercept; low rank, since only ~100
#'              breaking and ~45 offspeed border pitches a season are thrown 3-0), and pitch type
#'   pitch      a smooth main effect for each characteristic
#'   pairwise   interactions with a physical reason, fit without their main effects (ti):
#'              height x induced vertical break, height x speed, plate_x x arm-side break
#'              (by pitcher hand x batter side: whether arm-side break moves toward or away
#'              from the batter, and toward which edge of the zone, depends on both)
#'   players    s(..., bs = "re") overall pitcher and catcher random intercepts, so the
#'              smooths are not credited with what a player does (pitch-type-specific
#'              player effects are added in stage b, fit_player_type_effects())
framing_gam_formula <- function() {
  is_strike ~ bat_side + pitch_hand + count + pitch_type + outs +
    te(plate_x, zone_z, by = bat_side, k = c(10, 8)) +
    te(plate_x, zone_z, by = balls_diff, k = c(5, 5)) +
    te(plate_x, zone_z, by = strikes_diff, k = c(5, 5)) +
    te(plate_x, zone_z, by = is_30_diff, k = c(3, 3)) +
    te(plate_x, zone_z, by = pitch_type_diff, k = c(5, 5)) +
    s(x0_arm) + s(z0) + s(extension) + s(release_speed) + s(drag) +
    s(ind_vert_break) + s(horiz_break_arm) +
    ti(zone_z, ind_vert_break) + ti(zone_z, release_speed) +
    ti(plate_x, horiz_break_arm, by = hand_side) +
    s(pitcher, bs = "re") + s(catcher, bs = "re")
}

#' Fit the smooth model. Takes cleaned, unstandardized pitches (smooths are on the
#' original scale, so their plots read in feet, mph, and half-zones).
fit_framing_gam <- function(pitches, formula = framing_gam_formula(), threads = MODEL_THREADS) {
  mgcv::bam(formula, data = prepare_gam_data(pitches), family = stats::binomial(),
            method = "fREML", discrete = TRUE, nthreads = threads)
}

#' Fit one smooth model per pitch group, in parallel; returns a named list of bam fits.
fit_framing_gams <- function(pitches, ...) {
  groups <- levels(droplevels(pitches$pitch_group))
  par_lapply(stats::setNames(groups, groups), function(g) {
    fit_framing_gam(pitches[pitches$pitch_group == g, ], ...)
  })
}

#' Pitch-type levels a smooth model was fit with.
gam_pitch_types <- function(model) levels(model$model$pitch_type)

#' Each pitch's strike log-odds from its pitch group's smooth model, without the player
#' terms: what the pitch itself (location, count, characteristics) is worth. Works on
#' pitches the models were not fit on; their pitchers and catchers need not be in the fit.
predict_pitch_log_odds <- function(gams, pitches) {
  by_group <- par_lapply(names(gams), function(g) {
    rows <- which(pitches$pitch_group == g)
    if (!length(rows)) return(list(rows = rows, eta = numeric()))
    m <- gams[[g]]
    data <- prepare_gam_data(pitches[rows, ], gam_pitch_types(m))
    # Player terms are excluded, but predict() still builds them: use a fitted level.
    data$pitcher <- factor(levels(m$model$pitcher)[1], levels = levels(m$model$pitcher))
    data$catcher <- factor(levels(m$model$catcher)[1], levels = levels(m$model$catcher))
    list(rows = rows, eta = as.numeric(stats::predict(m, newdata = data, type = "link",
                                                      exclude = c("s(pitcher)", "s(catcher)"))))
  })
  out <- rep(NA_real_, nrow(pitches))
  for (g in by_group) out[g$rows] <- g$eta
  out
}

# ---- Stage b: player effects (lme4::glmer) ---------------------------------------------

#' Stage b: split player effects into overall and pitch-type-specific parts. The offset
#' (pitch_log_odds, from predict_pitch_log_odds()) is the smooth models' log-odds for each
#' pitch without player terms, so these random effects measure what pitchers and catchers
#' add beyond the pitch itself. Fit once per season for the leaderboards.
fit_player_type_effects <- function(pitches, pitch_log_odds) {
  data <- prepare_gam_data(pitches)
  data$pitch_log_odds <- pitch_log_odds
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
#' Fit per pitch group, so the mean is the group's mean (e.g. an average fastball's speed).
#' Pass `eta` (the model's log-odds on `data`) to reuse it across features.
mean_substitution_effect <- function(model, pitches, feature, data = prepare_gam_data(pitches),
                                     eta = stats::predict(model, newdata = data, type = "link")) {
  counterfactual <- data
  counterfactual[[feature]] <- mean(data[[feature]])
  eta_cf <- stats::predict(model, newdata = counterfactual, type = "link")
  data.frame(feature = feature,
             delta_log_odds = unname(eta - eta_cf),
             delta_prob = unname(stats::plogis(eta) - stats::plogis(eta_cf)))
}

#' Share of each characteristic's variance explained (linear R^2) by the other
#' characteristics. A high value means setting it to its mean while holding the others fixed
#' describes a pitch that does not occur, so its mean_substitution_effect() is extrapolation.
characteristic_collinearity <- function(pitches, features = GAM_CHARACTERISTICS) {
  x <- as.data.frame(pitches[features])
  data.frame(feature = features, r2_on_others = vapply(features, function(f) {
    summary(stats::lm(stats::reformulate(setdiff(features, f), f), data = x))$r.squared
  }, numeric(1)), row.names = NULL)
}

# ---- Out-of-sample checks ------------------------------------------------------------

#' Predictive accuracy of strike probabilities p for outcomes y: log loss, Brier score,
#' and AUC (Mann-Whitney form: the chance a random strike outranks a random ball).
classification_metrics <- function(y, p) {
  r <- rank(p)
  n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))  # n1 * n0 overflows integers
  data.frame(n = length(y),
             log_loss = -mean(y * log(p) + (1 - y) * log(1 - p)),
             brier = mean((y - p)^2),
             auc = (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0))
}

#' Calibration in the large: the intercept that, added to log-odds `eta`, makes the mean
#' predicted strike probability match outcomes `y`. The called zone drifts between seasons
#' (it narrowed in 2025 and 2026), so a held-out season's level is off even when the model
#' ranks pitches well; recalibrating separates that drift from what the model gets wrong.
recalibrate_intercept <- function(y, eta) {
  unname(stats::coef(stats::glm(y ~ 1 + offset(eta), family = stats::binomial()))[1])
}

#' Add a fitted stage b model's intercept and player effects to pitch log-odds: the sum of
#' each pitch's pitcher, pitcher x type, catcher, and catcher x type random effects (0 for
#' players the model has not seen). Predicts a held-out season with training-season effects.
add_player_effects <- function(model, pitches, pitch_log_odds) {
  data <- prepare_gam_data(pitches)
  re <- lme4::ranef(model)
  total <- pitch_log_odds + unname(lme4::fixef(model)[1])
  for (group in c("pitcher", "pitcher_type", "catcher", "catcher_type")) {
    effect <- re[[group]][["(Intercept)"]][match(as.character(data[[group]]), rownames(re[[group]]))]
    total <- total + ifelse(is.na(effect), 0, effect)
  }
  total
}

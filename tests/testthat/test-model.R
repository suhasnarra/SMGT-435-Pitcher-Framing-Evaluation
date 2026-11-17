test_that("framing formula includes characteristics and crossed effects", {
  f <- deparse(framing_formula(c("plate_x", "plate_z")))
  expect_match(f, "plate_x \\+ plate_z")
  expect_match(f, "\\(1 \\| pitcher\\) \\+ \\(1 \\| catcher\\)")
})

test_that("default framing formula uses every called-pitch feature", {
  expect_setequal(all.vars(framing_formula()), c("is_strike", CALLED_PITCH_FEATURES, "pitcher", "catcher"))
  expect_length(CALLED_PITCH_FEATURES, 14)
  expect_false(any(c("vy0", "vx0", "vz0", "ax", "az", "plate_z", "vaa", "abs_haa",
                     "abs_plate_x", "abs_horiz_break") %in% CALLED_PITCH_FEATURES))
  expect_true(all(c("plate_x", "horiz_break", "bat_side") %in% CALLED_PITCH_FEATURES))
})

# Small synthetic called-pitch table with what prepare_gam_data() reads.
make_gam_pitches <- function(n = 400) {
  set.seed(1)
  data.frame(
    plate_x = runif(n, -1.5, 1.5), zone_z = runif(n, -2, 2),
    pitcher = factor(sample(1:6, n, TRUE)), catcher = factor(sample(1:3, n, TRUE)),
    pitch_type = factor(sample(c("FF", "SL", "CH"), n, TRUE), levels = unique(PITCH_TYPE_FAMILIES)),
    balls = sample(0:3, n, TRUE), strikes = sample(0:2, n, TRUE)
  ) |>
    dplyr::mutate(is_strike = rbinom(n, 1, plogis(3 - 2 * abs(plate_x) - abs(zone_z))))
}

test_that("prepare_gam_data builds player x pitch-type groups and difference factors", {
  out <- prepare_gam_data(make_gam_pitches())
  expect_setequal(levels(out$pitch_type), c("FF", "SL", "CH"))
  expect_equal(as.character(out$pitcher_type), paste(out$pitcher, out$pitch_type, sep = ":"))
  expect_equal(as.character(out$catcher_type), paste(out$catcher, out$pitch_type, sep = ":"))
  expect_true(is.ordered(out$pitch_type_diff) && is.ordered(out$balls_diff) && is.ordered(out$strikes_diff))
  expect_equal(levels(out$balls_diff), as.character(0:3))
  expect_equal(levels(out$strikes_diff), as.character(0:2))
})

test_that("smooth model formula has location surfaces, interactions, and player effects", {
  f <- gsub("\\s+", " ", paste(deparse(framing_gam_formula()), collapse = " "))
  expect_match(f, "te(plate_x, zone_z, by = bat_side", fixed = TRUE)
  for (by in c("balls_diff", "strikes_diff", "pitch_type_diff"))
    expect_match(f, paste0("te(plate_x, zone_z, by = ", by), fixed = TRUE)
  expect_match(f, "ti(zone_z, ind_vert_break)", fixed = TRUE)
  expect_match(f, "ti(plate_x, horiz_break, by = bat_side)", fixed = TRUE)
  expect_match(f, "s(pitcher, bs = \"re\") + s(catcher, bs = \"re\")", fixed = TRUE)
  expect_true(all(GAM_CHARACTERISTICS %in% all.vars(framing_gam_formula())))
})

test_that("mean_substitution_effect is b * (x - mean(x)) for a term linear in x", {
  df <- make_gam_pitches()
  m <- mgcv::gam(is_strike ~ plate_x + s(zone_z, k = 5), data = df, family = binomial())
  eff <- mean_substitution_effect(m, df, "plate_x")
  expect_equal(eff$delta_log_odds, unname(coef(m)["plate_x"] * (df$plate_x - mean(df$plate_x))))
  p <- fitted(m)
  expect_equal(eff$delta_prob, unname(p - plogis(qlogis(p) - eff$delta_log_odds)))
})

test_that("extract_gam_effects returns one effect per random-effect level", {
  df <- prepare_gam_data(make_gam_pitches())
  m <- mgcv::gam(is_strike ~ s(plate_x, k = 5) + s(pitcher, bs = "re"), data = df, family = binomial())
  eff <- extract_gam_effects(m, "pitcher")
  expect_equal(eff$level, levels(df$pitcher))
  expect_equal(eff$effect, unname(coef(m)[grep("^s\\(pitcher\\)", names(coef(m)))]))
})

toy_values <- c("0-0" = 0, "1-0" = 0.04, "0-1" = -0.04, "3-2" = 0, "4-2" = 0.3, "3-3" = -0.3)

test_that("strike_run_value is v(c + ball) - v(c + strike)", {
  expect_equal(strike_run_value(c("0-0", "3-2"), toy_values), c(0.08, 0.6))
  expect_true(all(strike_run_value(COUNT_LEVELS) > 0))
})

test_that("framing_run_value is the observed-minus-expected count value", {
  expect_equal(framing_run_value(c(1, 0), 0.25, "3-2", toy_values), c(0.45, -0.15))
  expect_equal(strike_prob_to_runs(0.5, "0-0", toy_values), 0.04)
})

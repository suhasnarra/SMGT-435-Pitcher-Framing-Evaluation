test_that("pitch characteristics are arm-side and use the drag coefficient", {
  expect_true(all(c("x0_arm", "horiz_break_arm", "drag") %in% GAM_CHARACTERISTICS))
  expect_false(any(c("x0", "horiz_break", "ay") %in% GAM_CHARACTERISTICS))
})

# Small synthetic called-pitch table with what prepare_gam_data() reads.
make_gam_pitches <- function(n = 400) {
  set.seed(1)
  data.frame(
    plate_x = runif(n, -1.5, 1.5), zone_z = runif(n, -2, 2),
    pitcher = factor(sample(1:6, n, TRUE)), catcher = factor(sample(1:3, n, TRUE)),
    pitch_type = factor(sample(c("FF", "SL", "CH"), n, TRUE), levels = unique(PITCH_TYPE_FAMILIES)),
    pitch_hand = factor(sample(c("L", "R"), n, TRUE), levels = c("L", "R")),
    bat_side = factor(sample(c("L", "R"), n, TRUE), levels = c("L", "R")),
    balls = sample(0:3, n, TRUE), strikes = sample(0:2, n, TRUE)
  ) |>
    dplyr::mutate(is_strike = rbinom(n, 1, plogis(3 - 2 * abs(plate_x) - abs(zone_z))),
                  is_30 = as.integer(balls == 3 & strikes == 0),
                  count = factor(paste(balls, strikes, sep = "-"), levels = COUNT_LEVELS),
                  pitch_group = factor(PITCH_GROUPS[as.character(pitch_type)], levels = unique(PITCH_GROUPS)))
}

test_that("prepare_gam_data builds player x pitch-type groups and difference factors", {
  out <- prepare_gam_data(make_gam_pitches())
  expect_setequal(levels(out$pitch_type), c("FF", "SL", "CH"))
  expect_equal(as.character(out$pitcher_type), paste(out$pitcher, out$pitch_type, sep = ":"))
  expect_equal(as.character(out$catcher_type), paste(out$catcher, out$pitch_type, sep = ":"))
  expect_true(is.ordered(out$pitch_type_diff) && is.ordered(out$balls_diff) &&
                is.ordered(out$strikes_diff) && is.ordered(out$is_30_diff))
  expect_equal(levels(out$is_30_diff), c("0", "1"))
  expect_equal(as.character(out$hand_side), paste0(out$pitch_hand, out$bat_side))
  fixed <- prepare_gam_data(make_gam_pitches(), pitch_types = c("SL", "CH", "CU"))
  expect_equal(levels(fixed$pitch_type), c("SL", "CH", "CU"))
  expect_equal(levels(out$balls_diff), as.character(0:3))
  expect_equal(levels(out$strikes_diff), as.character(0:2))
})

test_that("smooth model formula has location surfaces, interactions, and player effects", {
  f <- gsub("\\s+", " ", paste(deparse(framing_gam_formula()), collapse = " "))
  expect_match(f, "te(plate_x, zone_z, by = bat_side", fixed = TRUE)
  for (by in c("balls_diff", "strikes_diff", "is_30_diff", "pitch_type_diff"))
    expect_match(f, paste0("te(plate_x, zone_z, by = ", by), fixed = TRUE)
  expect_match(f, "ti(zone_z, ind_vert_break)", fixed = TRUE)
  expect_match(f, "ti(plate_x, horiz_break_arm, by = hand_side)", fixed = TRUE)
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

toy_values <- c("0-0" = 0, "1-0" = 0.04, "0-1" = -0.04, "3-2" = 0, "4-2" = 0.3, "3-3" = -0.3)

test_that("strike_run_value is v(c + ball) - v(c + strike)", {
  expect_equal(strike_run_value(c("0-0", "3-2"), toy_values), c(0.08, 0.6))
  expect_true(all(strike_run_value(COUNT_LEVELS) > 0))
})

test_that("strike_prob_to_runs scales a probability change by the count's strike value", {
  expect_equal(strike_prob_to_runs(0.5, "0-0", toy_values), 0.04)
})

# Toy smooth model with the player terms predict_pitch_log_odds() excludes.
fit_toy_gam <- function(df) {
  mgcv::gam(is_strike ~ s(plate_x, k = 5) + s(pitcher, bs = "re") + s(catcher, bs = "re"),
            data = prepare_gam_data(df), family = binomial())
}

test_that("predict_pitch_log_odds uses each pitch's group model and handles unseen players", {
  df <- make_gam_pitches(600)
  gams <- lapply(split(df, droplevels(df$pitch_group)), fit_toy_gam)
  new <- df[1:20, ]
  new$pitcher <- factor("999")  # not in any fit
  out <- predict_pitch_log_odds(gams, new)
  expect_true(all(is.finite(out)))
  g <- as.character(new$pitch_group[1])
  expected <- predict(gams[[g]], newdata = prepare_gam_data(df[1:20, ][new$pitch_group == g, ],
                                                            gam_pitch_types(gams[[g]])),
                      type = "link", exclude = c("s(pitcher)", "s(catcher)"))
  expect_equal(out[new$pitch_group == g], as.numeric(expected))
})

test_that("classification_metrics matches hand-computed log loss, Brier, and AUC", {
  m <- classification_metrics(c(1, 0, 1, 0), c(0.9, 0.2, 0.4, 0.6))
  expect_equal(m$log_loss, -mean(log(c(0.9, 0.8, 0.4, 0.4))))
  expect_equal(m$brier, mean(c(0.01, 0.04, 0.36, 0.36)))
  expect_equal(m$auc, 0.75)  # 3 of 4 strike-ball pairs ranked correctly
  big <- rep(c(1, 0), each = 5e4)  # 5e4 * 5e4 strike-ball pairs exceed the integer range
  expect_equal(classification_metrics(big, rep(c(0.6, 0.4), each = 5e4))$auc, 1)
})

# Stage b fit on toy data with real player signal.
fit_toy_stage_b <- function() {
  df <- make_gam_pitches(1500)
  df$is_strike <- rbinom(nrow(df), 1, plogis(qlogis(0.5) + c(-0.8, 0, 0.8)[as.integer(df$catcher)]))
  list(df = df, model = suppressMessages(fit_player_type_effects(df, rep(0, nrow(df)))))
}

test_that("recalibrate_intercept matches the mean prediction to the outcome rate", {
  set.seed(4)
  eta <- rnorm(2000)
  y <- rbinom(2000, 1, plogis(eta - 0.7))
  b <- recalibrate_intercept(y, eta)
  expect_equal(mean(plogis(eta + b)), mean(y), tolerance = 1e-6)
  expect_lt(b, 0)
})

test_that("add_player_effects reproduces the stage b linear predictor on its own data", {
  toy <- fit_toy_stage_b()
  expect_equal(add_player_effects(toy$model, toy$df, rep(0, nrow(toy$df))),
               unname(predict(toy$model, type = "link")))
})

test_that("player_framing_runs credits catchers who get more strikes", {
  toy <- fit_toy_stage_b()
  runs <- player_framing_runs(toy$model, toy$df, "catcher")
  by_catcher <- tapply(runs, toy$df$catcher, sum)
  expect_true(by_catcher[["3"]] > 0 && by_catcher[["1"]] < 0)
  expect_length(runs, nrow(toy$df))
})

test_that("framing_leaderboard sums runs, filters, and sorts within season", {
  df <- data.frame(season = c(1, 1, 1, 2, 2), catcher = factor(c("a", "a", "b", "a", "b")))
  out <- framing_leaderboard(df, c(1, 2, 5, -1, 0), c("season", "catcher"), min_pitches = 1)
  expect_equal(out$season, c(2, 2, 1, 1))
  expect_equal(out$player_id, c("b", "a", "b", "a"))
  expect_equal(out$framing_runs, c(0, -1, 5, 3))
  expect_equal(out$runs_per_1000, c(0, -1000, 5000, 1500))
  expect_equal(nrow(framing_leaderboard(df, rep(1, 5), c("season", "catcher"), min_pitches = 2)), 1)
})

test_that("leaderboard_stability correlates consecutive seasons", {
  board <- data.frame(season = rep(1:2, each = 3), player_id = rep(c("a", "b", "c"), 2),
                      runs_per_1000 = c(1, 2, 3, 2, 4, 6))
  out <- leaderboard_stability(board)
  expect_equal(out$season, 2)
  expect_equal(out$n_players, 3)
  expect_equal(out$cor, 1)
  expect_equal(nrow(leaderboard_stability(board[board$season == 1, ])), 0)
})

test_that("characteristic_collinearity flags a feature the others determine", {
  set.seed(2)
  df <- data.frame(a = rnorm(200), b = rnorm(200))
  df$c <- df$a + df$b + rnorm(200, sd = 0.01)
  out <- characteristic_collinearity(df, c("a", "b", "c"))
  expect_gt(out$r2_on_others[out$feature == "c"], 0.99)
})

test_that("reference_agreement measures correlation and top-n overlap per season", {
  joined <- data.frame(player_id = as.character(1:6), season = rep(2024:2025, each = 3),
                       framing_runs = c(3, 2, 1, 1, 2, 3), savant_runs = c(6, 4, 2, 3, 1, 2))
  out <- reference_agreement(joined, top_n = 1)
  expect_equal(out$season, c("2024", "2025", "all"))
  expect_equal(out$spearman[1:2], c(1, -0.5))
  expect_equal(out$top_overlap[1:2], c(1, 0))
})

test_that("read_savant_framing stacks seasons from file names", {
  dir <- tempfile(); dir.create(dir)
  write.csv(data.frame(id = c(1, 2), name = c("A", "B"), pitches = c(10, 20), rv_tot = c(1.5, -2)),
            file.path(dir, "catcher_2024.csv"), row.names = FALSE)
  out <- read_savant_framing("catcher", dir)
  expect_equal(out$season, c(2024L, 2024L))
  expect_equal(out$savant_runs, c(1.5, -2))
  expect_type(out$player_id, "character")
})

test_that("fetch_player_names keeps accented names through its cache", {
  path <- tempfile(fileext = ".csv")
  readr::write_csv(data.frame(player_id = "1", name = "Christian Vázquez"), path)
  out <- fetch_player_names("1", path = path)
  expect_equal(out$name, "Christian Vázquez")
})

test_that("par_lapply matches lapply and surfaces worker errors", {
  expect_equal(par_lapply(list(a = 1, b = 2, c = 3), function(x) x^2, workers = 2),
               list(a = 1, b = 4, c = 9))
  if (.Platform$OS.type != "windows") {
    expect_error(par_lapply(1:2, function(x) if (x == 2) stop("boom") else x, workers = 2), "boom")
  }
})

test_that("write-up figures build on toy tables", {
  set.seed(5)
  board <- data.frame(player_id = as.character(rep(1:30, 2)), name = paste("Player", rep(1:30, 2)),
                      season = rep(2024:2025, each = 30), n_pitches = 300,
                      framing_runs = rnorm(60), runs_per_1000 = rnorm(60))
  effects <- expand.grid(pitch_group = c("fastball", "breaking", "offspeed"), feature = GAM_CHARACTERISTICS,
                         stringsAsFactors = FALSE)
  effects$mean_abs_delta_runs <- runif(nrow(effects), 0, 0.05)
  components <- data.frame(term = c("pitcher_type", "pitcher", "catcher_type", "catcher"),
                           sd = 0.1, share_of_variance = c(0.25, 0.28, 0.06, 0.41))
  comparisons <- data.frame(player = rep(c("Catchers", "Pitchers"), each = 20),
                            framing_runs = rnorm(40), savant_runs = rnorm(40))
  plots <- list(plot_runs_distribution(board, "t"), plot_leaderboard_extremes(board, "t", n = 5),
                plot_stability(board, board), plot_variance_components(components),
                plot_characteristic_effects(effects), plot_savant_agreement(comparisons))
  for (p in plots) expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
  expect_equal(nrow(season_pairs(board)), 30)
})

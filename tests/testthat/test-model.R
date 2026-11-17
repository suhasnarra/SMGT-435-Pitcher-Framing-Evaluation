test_that("framing formula includes characteristics and crossed effects", {
  f <- deparse(framing_formula(c("plate_x", "plate_z")))
  expect_match(f, "plate_x \\+ plate_z")
  expect_match(f, "\\(1 \\| pitcher\\) \\+ \\(1 \\| catcher\\)")
})

test_that("default framing formula uses every called-pitch feature", {
  expect_setequal(all.vars(framing_formula()), c("is_strike", CALLED_PITCH_FEATURES, "pitcher", "catcher"))
  expect_length(CALLED_PITCH_FEATURES, 13)
  expect_false(any(c("vy0", "vx0", "vz0", "ax", "az", "plate_z", "vaa", "abs_haa") %in%
                     CALLED_PITCH_FEATURES))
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

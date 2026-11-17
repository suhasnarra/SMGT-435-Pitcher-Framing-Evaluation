test_that("framing formula includes characteristics and crossed effects", {
  f <- deparse(framing_formula(c("plate_x", "plate_z")))
  expect_match(f, "plate_x \\+ plate_z")
  expect_match(f, "\\(1 \\| pitcher\\) \\+ \\(1 \\| catcher\\)")
})

test_that("strike_prob_to_runs scales by run value", {
  expect_equal(strike_prob_to_runs(1), RUNS_PER_STRIKE)
  expect_equal(strike_prob_to_runs(0.5, runs_per_strike = 0.2), 0.1)
})

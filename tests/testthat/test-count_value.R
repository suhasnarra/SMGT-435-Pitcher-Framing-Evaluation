source(file.path(PROJECT_ROOT, "scripts", "compute_count_values.R"))

# One half-inning, bases empty: PA 1 walks (2 pitches), PA 2 strikes out (3 pitches).
toy <- data.frame(
  game_id = 1, event_index = c(1, 1, 2, 2, 2), pitch_number = c(1, 2, 1, 2, 3),
  inning = 1, half_inning = "top", outs = 0, bat_score = 0, post_bat_score = 0,
  pre_runner_1b_id = c(NA, NA, 7, 7, 7), pre_runner_2b_id = NA, pre_runner_3b_id = NA,
  balls = c(0, 3, 0, 0, 0), strikes = c(0, 2, 0, 1, 2),
  events = c(NA, "walk", NA, NA, "strikeout")
)

test_that("plate_appearances builds one row per PA with base-out states", {
  pas <- plate_appearances(toy)
  expect_equal(pas$outcome, c("walk", "strikeout"))
  expect_equal(pas$state, c("0:000", "0:100"))
  expect_equal(pas$next_state, c("0:100", NA))
})

test_that("count_values averages linear weights and fills PA-ending counts", {
  cv <- count_values(toy)
  v <- setNames(cv$value, cv$count)
  lw <- linear_weights(plate_appearances(toy))
  expect_equal(unname(v[c("0-0", "3-2", "4-1", "2-3")]),
               unname(c(mean(lw), lw["walk"], lw["walk"], lw["strikeout"])))
  expect_equal(cv$n[cv$count == "0-0"], 2)
})

test_that("committed count values cover every count", {
  expect_setequal(names(COUNT_VALUES), c(outer(0:4, 0:3, paste, sep = "-"))[-20])
})

source(file.path(PROJECT_ROOT, "R", "paper.R"))

# Synthetic pitcher: 3 sinkers, 2 changeups, 1 slider (pooled into "Other" at min_n = 2).
parts <- data.frame(
  pitch_type = c("SI", "SI", "SI", "CH", "CH", "SL"), edge = c("arm", "arm", "top", "arm", "top", "top"),
  x0_arm = c(.1, .1, .1, -.05, -.05, .02), z0 = 0, extension = .01, release_speed = -.02, drag = 0,
  ind_vert_break = .03, horiz_break_arm = 0, is_strike = c(0, 1, 0, 1, 0, 1),
  expected = c(.5, .5, .5, .5, .5, .5)
)
stuff_type <- data.frame(player_id = "1", pitch_type = c("SI", "CH", "SL"),
                         stuff_runs = c(.5, -.1, .1), stuff_runs_raw = c(.42, -.08, .05))
talent_type <- data.frame(player_id = c("1", "1", "2"), season = 2026, pitch_type = c("SI", "CH", "SI"),
                          framing_runs = c(-.6, -.2, 9))

test_that("pitch_type_decomposition pools thin types and keeps every run", {
  dec <- pitch_type_decomposition(parts, stuff_type, talent_type, -1, "1", 2026, min_n = 2)
  expect_equal(unique(as.character(dec$pitch_type)), c("SI", "CH", "Other"))
  expect_equal(sum(dec$runs[dec$component != "Latent framing talent"]),
               sum(parts[names(TRAIT_FAMILIES)]) + sum(stuff_type$stuff_runs - stuff_type$stuff_runs_raw))
  expect_equal(dec$runs[dec$component == "Latent framing talent"], c(-.6, -.2, -.2))
  expect_equal(dec$n[dec$pitch_type == "Other"][1], 1)
})

test_that("decomposition_summary totals stuff and talent", {
  s <- decomposition_summary(pitch_type_decomposition(parts, stuff_type, talent_type, -1, "1", 2026, min_n = 2))
  all <- s[s$pitch_type == "All", ]
  expect_equal(all$talent, -1)
  expect_equal(all$total, all$stuff + all$talent)
  expect_equal(all$n, nrow(parts))
})

test_that("edge_gap_by_type nets out the league gap in points", {
  league <- data.frame(edge = c("arm", "top"), strike = c(.4, .3), expected = c(.5, .5))
  g <- edge_gap_by_type(parts, league)
  expect_equal(g$pts[g$pitch_type == "SI" & g$edge == "arm"], 100 * (0 - (-.1)))
})

test_that("spearman_brown is the identity at n0 and rises with n", {
  expect_equal(spearman_brown(.3, 242, 242), .3)
  expect_gt(spearman_brown(.3, 242, 1175), .6)
})

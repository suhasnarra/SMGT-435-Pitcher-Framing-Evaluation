source(file.path(PROJECT_ROOT, "scripts", "build_full_pipeline.R"))

test_that("R/full_pipeline.R is up to date with the modules (rebuild: scripts/build_full_pipeline.R)", {
  expect_identical(readLines(file.path(PROJECT_ROOT, "R", "full_pipeline.R")),
                   full_pipeline_text(file.path(PROJECT_ROOT, "R")))
})

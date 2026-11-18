# Run all tests from the project root: Rscript tests/testthat.R
library(testthat)
for (f in sort(list.files("R", pattern = "^[0-9]{2}_.*[.]R$", full.names = TRUE))) source(f)
test_dir("tests/testthat")

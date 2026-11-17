# Install any missing project dependencies.
source("R/00_constants.R")
missing <- setdiff(REQUIRED_PACKAGES, rownames(installed.packages()))
github <- c(sabRmetrics = "saberpowers/sabRmetrics")  # not on CRAN
cran <- setdiff(missing, names(github))
if (length(cran)) install.packages(cran, repos = "https://cloud.r-project.org")
if (any(names(github) %in% missing)) {
  if (!requireNamespace("remotes", quietly = TRUE)) {
    install.packages("remotes", repos = "https://cloud.r-project.org")
  }
  remotes::install_github(github[names(github) %in% missing])
}

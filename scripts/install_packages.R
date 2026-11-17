# Install any missing project dependencies.
source("R/00_constants.R")
missing <- setdiff(REQUIRED_PACKAGES, rownames(installed.packages()))
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")

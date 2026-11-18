# Compare season leaderboards with Baseball Savant's (R/06_validate.R). Run from the project
# root after scripts/run_pipeline.R. Pass --download to refresh the Savant CSVs.
for (f in sort(list.files("R", pattern = "^[0-9]{2}_.*[.]R$", full.names = TRUE))) source(f)
print(run_savant_comparison(download = "--download" %in% commandArgs(TRUE)), digits = 2)

# Framing model end to end (R/07_run.R). Run from the project root after
# scripts/compute_count_values.R; R/full_pipeline.R runs every step.
for (f in sort(list.files("R", pattern = "^[0-9]{2}_.*[.]R$", full.names = TRUE))) source(f)
run_pipeline()

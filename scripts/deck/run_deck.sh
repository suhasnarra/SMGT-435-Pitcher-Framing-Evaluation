#!/usr/bin/env bash
# Rebuild every table and figure used in the presentation deck (output/deck/).
# Run from the project root after the main pipeline (Rscript R/full_pipeline.R), which writes
# data/processed/called_pitches.rds, output/models/framing_gams.rds and output/tables/.
set -euo pipefail
Rscript scripts/deck/deck_01_border_analysis.R
Rscript scripts/deck/deck_02_edge_calibration.R
Rscript scripts/deck/deck_03_stuff_runs.R
Rscript scripts/deck/deck_04_valdez_2026.R
python3 scripts/deck/deck_05_tables.py
python3 scripts/deck/deck_06_method_charts.py
python3 scripts/deck/deck_07_two_source_charts.py

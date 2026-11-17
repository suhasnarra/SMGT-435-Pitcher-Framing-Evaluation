# SMGT 435: Pitcher Framing Evaluation

Class project for SMGT 435 (Baseball Analytics).

**Research question:** Can a pitcher improve framing, or is framing an artifact of innate pitch characteristics (e.g., pitch type) that are difficult to change?

**Approach:** A crossed random-effects model credits pitchers and catchers with whole or partial responsibility for pitch characteristics, then decomposes framing runs by characteristic.

**Called-pitch model features** (`CALLED_PITCH_FEATURES`): one feature per degree of freedom of the pitch's flight, so any one can be set to its population mean while the rest stay fixed and still describe a realistic pitch: release point (`x0, z0, extension`), `release_speed`, drag (`ay`), induced vertical and absolute horizontal break, and location (`abs_plate_x`, height in half-zones `zone_z`, distance outside the zone `zone_dist`); plus `balls, strikes, outs`. The other HW2 `xgb_features` (`vx0, vy0, vz0, ax, az, plate_z, vaa, abs_haa`) are still computed in cleaning but left out of the model because these features determine them (R^2 up to 0.9997). Horizontal quantities are absolute values, so handedness is not modeled.

**Data:** Statcast pitch-level data from Baseball Savant via the `sabRmetrics` R package (GitHub: saberpowers/sabRmetrics), downloaded in parallel.

## Structure
```
R/
  00_constants.R      global constants (paths, seasons, pitch characteristics, run values)
  01_data_acquire.R   parallel Statcast download (sabRmetrics), cached to data/raw
  02_data_clean.R     filter called pitches; zone location, trajectory features, count, pitch-type families
  03_model.R          crossed random-effects (pitcher x catcher) glmer on CALLED_PITCH_FEATURES
  04_decompose.R      convert effects to framing runs via count values
  05_visualize.R      figures
scripts/
  install_packages.R  install missing dependencies
  run_pipeline.R      end-to-end pipeline
  compute_count_values.R  count values -> data/count_values.csv (loaded by 00_constants.R)
tests/
  testthat.R          test runner
  testthat/           unit tests for R/ functions
data/raw/, data/processed/   (contents not tracked)
output/figures/, output/tables/, output/models/
docs/                 proposal and write-ups
```

## Usage
Run from the project root (or open the `.Rproj` in RStudio):
```
Rscript scripts/install_packages.R
Rscript tests/testthat.R
Rscript scripts/run_pipeline.R
```

All code is written in R as functions or global constants, and tested before pushing.

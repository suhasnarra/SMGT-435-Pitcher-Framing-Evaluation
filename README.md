# SMGT 435: Pitcher Framing Evaluation

Class project for SMGT 435 (Baseball Analytics).

**Research question:** Can a pitcher improve framing, or is framing an artifact of innate pitch characteristics (e.g., pitch type) that are difficult to change?

## Data
Statcast 2021-2026 via `sabRmetrics` (GitHub: saberpowers/sabRmetrics). Models are fit on 2021-2025; 2026 is held out.

- **Framing opportunities:** called pitches within 3 in of the zone edge, inside or out (`BORDER_BAND_FT`, `filter_border_pitches()`).
- **Zone:** top and bottom from Statcast; side edges (plate half-width plus a ball radius) and the derived `zone_z`, `zone_edge_dist` computed here.
- **Outcome:** the umpire's initial call. From 2026, ABS challenges can overturn a call and Statcast records the final call, so challenges are read from the MLB Stats API play-by-play feed (`fetch_abs_challenges()`) and overturned calls flipped back (`add_initial_call()`).
- **2026 definitions:** Statcast measures `plate_x`/`plate_z` at the middle of the plate and reports the fixed ABS zone (27%-53.5% of batter height). `restate_plate_depth()` and `restate_abs_zone()` return 2026 to the 2021-2025 basis (front of plate; each batter's latest pre-ABS stance zone, or a height-based map for new batters).

## Model (`R/03_model.R`)
1. **Pitch model:** `mgcv::bam` per pitch group (fastball FF/SI/FC, breaking SL/ST/CU, offspeed CH/FS). Zone surface per batter side; zone-shape differences by balls, strikes, 3-0 (`is_30`), and pitch type; smooths of each characteristic in `GAM_CHARACTERISTICS` (arm-side release and break with `pitch_hand`, drag coefficient `ay / vy0^2`); interactions height x induced vertical break, height x speed, plate_x x arm-side break by hand x side; pitcher and catcher random intercepts.
2. **Player effects:** `lme4::glmer` with the pitch model's log-odds (player terms excluded) as an offset; random effects for pitcher, pitcher x pitch type, catcher, catcher x pitch type. Fit pooled over 2021-2025 and once per season for leaderboards.
3. **Framing runs:** each player's effect on strike probability, times the count's strike run value (`data/count_values.csv`).

## Outputs (`output/tables/`)
- `leaderboard_{catcher,pitcher,catcher_type,pitcher_type}.csv`, `leaderboard_{catcher,pitcher}_career.csv`: framing runs (positive = runs saved) and runs per 1,000 opportunities.
- `leaderboard_stability.csv`: year-to-year correlation of runs per 1,000.
- `holdout_metrics.csv`: log loss, Brier, AUC on 2021-2025 vs. 2026, with and without player effects, raw and with the intercept recalibrated to 2026.
- `characteristic_effects.csv`: effect of setting each characteristic to its pitch group's mean, with its R^2 on the other characteristics.
- `player_variance_components.csv`, `framing_opportunities.csv`, `stance_zone_reference_2026.csv`.
- `savant_agreement.csv`, `savant_comparison_{catcher,pitcher}.csv`: agreement with Baseball Savant's framing leaderboards.

Figures (`output/figures/`): `catcher_leaderboard.png`, `pitcher_leaderboard.png` (career top and bottom 10), `pitcher_framing_runs.png` (distribution), `stability.png` (season t vs. t + 1), `variance_components.png`, `characteristic_effects.png`, `savant_agreement.png`.

## Presentation deck (`scripts/deck/`, `output/deck/`)
Tables and figures behind the slides. Run after the main pipeline:
```
bash scripts/deck/run_deck.sh
```
- `deck_01_border_analysis.R`: strike-probability surfaces (by count; four-seamer vs sinker), pitcher traits, top/bottom-20 strikes above expected.
- `deck_02_edge_calibration.R`: called-strike rate vs the stage-1 expectation by zone edge (arm side, glove side, top, bottom).
- `deck_03_stuff_runs.R`: 2026 **stuff runs**: each pitch re-predicted with its seven traits set to its pitch type's 2021-25 average, times the count's run value, centered so 0 is the average 2026 pitch of that type.
- `deck_04_valdez_2026.R`: Framber Valdez's 2026 stuff runs by trait, pitch type, and zone edge.
- `deck_05_tables.py`: 2026 table of latent talent (season leaderboard) plus stuff runs; Savant check.
- `deck_06_method_charts.py`, `deck_07_two_source_charts.py`: figures in `output/deck/figures/`.
- `deck_slides.py`, `deck_08_slides_results.py`: Google Slides API requests for the results slides.

Pitcher framing = stuff runs + latent talent runs (the pitcher and pitcher x pitch-type random effects).

## Final paper (`docs/paper.Rmd`)
Renders to `docs/paper.pdf` from the committed tables in `output/tables/` and `output/deck/` (no refit needed):
```
Rscript -e 'rmarkdown::render("docs/paper.Rmd")'
```
Needs `rmarkdown`, `knitr`, `kableExtra`, `dplyr`, `tidyr`, `ggplot2` and a LaTeX install. `R/paper.R` holds the paper's tables and
the Valdez pitch-type decomposition (stuff by trait family plus latent talent, by pitch type and zone edge).

## Structure
```
R/
  00_constants.R      constants (paths, seasons, pitch groups, zone, ABS)
  01_data_acquire.R   Statcast download; ABS challenges from the MLB Stats API
  02_data_clean.R     called pitches, initial call, 2026 restatement, zone and trajectory features
  03_model.R          pitch model (bam) and player effects (glmer); holdout metrics
  04_decompose.R      count values, framing runs, leaderboards, player names
  05_visualize.R      figures
  06_validate.R       comparison with Savant
  07_run.R            pipeline steps: run_count_values(), run_pipeline(), run_savant_comparison()
  full_pipeline.R     all modules plus the run steps in one file (generated; for submission)
scripts/
  install_packages.R, compute_count_values.R, run_pipeline.R, compare_savant.R
  build_full_pipeline.R  regenerate R/full_pipeline.R after editing a module
tests/testthat/       unit tests
```

## Usage
Run from the project root. The whole project in one step, about 11 minutes and at most
~12 GB of memory on a 12-core Mac (model fits run in parallel on `MODEL_THREADS` worker
processes; set it lower to use less memory):
```
Rscript scripts/install_packages.R
Rscript R/full_pipeline.R
```
Or step by step, and the tests:
```
Rscript scripts/compute_count_values.R
Rscript scripts/run_pipeline.R
Rscript scripts/compare_savant.R
Rscript tests/testthat.R
```

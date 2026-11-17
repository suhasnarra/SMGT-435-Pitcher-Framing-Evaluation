# SMGT 435: Pitcher Framing Evaluation

Class project for SMGT 435 (Baseball Analytics).

**Research question:** Can a pitcher improve framing, or is framing an artifact of innate pitch characteristics (e.g., pitch type) that are difficult to change?

**Approach:** A crossed random-effects model credits pitchers and catchers with whole or partial responsibility for pitch characteristics (velocity, spin, break, release point, location), then decomposes framing runs by characteristic.

**Data:** Pitch tracking, event, and player data via the `baseballr` R package.

## Structure
- `R/` modular functions and global constants
- `data/raw/`, `data/processed/` (contents not tracked)
- `output/` figures and tables
- `docs/` proposal and write-ups

All code is written in R as functions or global constants, and tested before pushing.

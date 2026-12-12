# Tables and the pitch-type figure for the final paper (docs/paper.Rmd). Reads only the
# pipeline's and deck's committed CSV outputs, so the paper renders without refitting.

DIR_DECK <- file.path(PROJECT_ROOT, "output", "deck")
DIR_DECK_FIGURES <- file.path(DIR_DECK, "figures")
VALDEZ_ID <- "664285"

# Stuff traits grouped into the families the paper reports (column names in
# valdez_2026_pitches.csv, from scripts/deck/stuff_split.R).
TRAIT_FAMILIES <- c(x0_arm = "Release point", z0 = "Release point", extension = "Extension",
                    release_speed = "Velocity and drag", drag = "Velocity and drag",
                    ind_vert_break = "Movement", horiz_break_arm = "Movement")
DECOMP_LEVELS <- c(unique(TRAIT_FAMILIES), "2026 baseline", "Latent talent")
DECOMP_COLORS <- c("Release point" = "#2A7F75", "Extension" = "#5DB9B0",
                   "Velocity and drag" = "#F28E2B", "Movement" = "#9FD8D1",
                   "2026 baseline" = "#BDBDBD", "Latent talent" = "#F04B55")

#' Read one pipeline table (output/tables/<name>.csv) or deck table (dir = DIR_DECK).
read_output <- function(name, dir = DIR_TABLES) {
  utils::read.csv(file.path(dir, paste0(name, ".csv")), stringsAsFactors = FALSE)
}

#' One pitcher-season's framing runs split by pitch type into stuff (by trait family, plus
#' the 2026 re-centering) and latent talent. `pitch_parts`: per-pitch trait runs (deck_04);
#' `stuff_type`: centered and raw stuff runs by pitcher x type (deck_03); `talent_type`:
#' pitcher x pitch-type leaderboard; `talent_total`: the pitcher's season talent runs. Types
#' under `min_n` pitches (no leaderboard row) pool into "Other", whose talent is the season
#' total minus the listed types. Long format: pitch_type, n, component, runs.
pitch_type_decomposition <- function(pitch_parts, stuff_type, talent_type, talent_total,
                                     player_id, season, min_n = MIN_FRAMING_OPPS_TYPE) {
  n <- dplyr::count(pitch_parts, pitch_type)
  group <- function(pt) ifelse(pt %in% n$pitch_type[n$n >= min_n], pt, "Other")
  traits <- pitch_parts |>
    tidyr::pivot_longer(dplyr::all_of(names(TRAIT_FAMILIES)), names_to = "trait", values_to = "runs") |>
    dplyr::transmute(pitch_type, component = TRAIT_FAMILIES[trait], runs)
  stuff <- stuff_type[as.character(stuff_type$player_id) == player_id, ]
  centering <- data.frame(pitch_type = stuff$pitch_type, component = "2026 baseline",
                          runs = stuff$stuff_runs - stuff$stuff_runs_raw)
  talent <- talent_type[as.character(talent_type$player_id) == player_id & talent_type$season == season &
                          talent_type$pitch_type %in% n$pitch_type, ]
  talent <- data.frame(pitch_type = c(talent$pitch_type, "Other"), component = "Latent talent",
                       runs = c(talent$framing_runs, talent_total - sum(talent$framing_runs)))
  n$pitch_type <- group(n$pitch_type)
  dplyr::bind_rows(traits, centering, talent) |>
    dplyr::mutate(pitch_type = group(pitch_type)) |>
    dplyr::summarise(runs = sum(runs), .by = c(pitch_type, component)) |>
    dplyr::left_join(dplyr::summarise(n, n = sum(n), .by = pitch_type), by = "pitch_type") |>
    dplyr::mutate(component = factor(component, DECOMP_LEVELS)) |>
    dplyr::arrange(pitch_type == "Other", dplyr::desc(n), component)
}

#' Called-strike rate minus the pitch model's expectation, by pitch type and zone edge, net of
#' the league's gap on that edge (`league`: edge, strike, expected), in percentage points.
edge_gap_by_type <- function(pitch_parts, league) {
  league_gap <- with(league, stats::setNames(strike - expected, edge))
  pitch_parts |>
    dplyr::summarise(n = dplyr::n(), gap = mean(is_strike - expected), .by = c(pitch_type, edge)) |>
    dplyr::mutate(pts = 100 * (gap - unname(league_gap[edge])))
}

#' Wide summary of a decomposition: one row per pitch type plus a total row, with stuff,
#' talent and total runs. Pitch types below the leaderboard's minimum have no talent row (NA).
decomposition_summary <- function(dec) {
  wide <- dec |>
    dplyr::mutate(part = ifelse(component == "Latent talent", "talent", "stuff")) |>
    dplyr::summarise(runs = sum(runs), .by = c(pitch_type, n, part)) |>
    tidyr::pivot_wider(names_from = part, values_from = runs) |>
    dplyr::mutate(total = stuff + talent)
  total <- dplyr::summarise(wide, pitch_type = "All", dplyr::across(c(n, stuff, talent, total), sum))
  dplyr::bind_rows(wide, total)
}

#' Stacked bars of a decomposition by pitch type, with a dot at each type's net total.
plot_type_decomposition <- function(dec, labels = PITCH_TYPE_LABELS) {
  name <- ifelse(dec$pitch_type %in% names(labels), labels[dec$pitch_type], dec$pitch_type)
  dec$label <- factor(sprintf("%s\n(n = %d)", name, dec$n))
  dec$label <- factor(dec$label, unique(dec$label))
  totals <- dplyr::summarise(dec, runs = sum(runs), .by = label)
  ggplot2::ggplot(dec, ggplot2::aes(label, runs)) +
    ggplot2::geom_col(ggplot2::aes(fill = component), width = 0.6) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_point(data = totals, size = 2.6) +
    ggplot2::geom_label(data = totals, ggplot2::aes(label = sprintf("%+.2f", runs)),
                        nudge_x = 0.42, size = 3, label.size = 0, fill = "white") +
    ggplot2::scale_fill_manual(values = DECOMP_COLORS, drop = FALSE) +
    ggplot2::labs(x = NULL, y = "2026 framing runs (+ = runs saved)", fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "right", panel.grid.major.x = ggplot2::element_blank())
}

PITCH_TYPE_LABELS <- c(FF = "Four-seam", SI = "Sinker", FC = "Cutter", SL = "Slider", ST = "Sweeper",
                       CU = "Curveball", CH = "Changeup", FS = "Splitter")

#' A player's framing runs by pitch type and season (wide), from a pitcher x type leaderboard.
talent_by_season <- function(talent_type, player_id) {
  talent_type[as.character(talent_type$player_id) == player_id, ] |>
    dplyr::select(season, pitch_type, framing_runs) |>
    tidyr::pivot_wider(names_from = pitch_type, values_from = framing_runs) |>
    dplyr::arrange(season)
}

#' Spearman-Brown projection: the reliability r observed at n0 pitches, projected to n.
spearman_brown <- function(r, n0, n) {
  k <- n / n0
  k * r / (1 + (k - 1) * r)
}

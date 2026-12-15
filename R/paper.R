# Tables and the pitch-type figure for the final paper (docs/paper.Rmd). Reads only the
# pipeline's and deck's committed CSV outputs, so the paper renders without refitting.

DIR_DECK <- file.path(PROJECT_ROOT, "output", "deck")
DIR_DECK_FIGURES <- file.path(DIR_DECK, "figures")
VALDEZ_ID <- "664285"

# Stuff traits grouped into the families the paper reports (column names in
# valdez_2026_pitches.csv, from scripts/deck/stuff_split.R).
TRAIT_FAMILIES <- c(x0_arm = "Release Point", z0 = "Release Point", extension = "Extension",
                    release_speed = "Velocity and Drag", drag = "Velocity and Drag",
                    ind_vert_break = "Movement", horiz_break_arm = "Movement")
DECOMP_LEVELS <- c(unique(TRAIT_FAMILIES), "2026 Baseline", "Latent Framing Talent")
DECOMP_COLORS <- c("Release Point" = "#2A7F75", "Extension" = "#5DB9B0",
                   "Velocity and Drag" = "#F28E2B", "Movement" = "#9FD8D1",
                   "2026 Baseline" = "#BDBDBD", "Latent Framing Talent" = "#F04B55")

#' Read one pipeline table (output/tables/<name>.csv) or deck table (dir = DIR_DECK).
read_output <- function(name, dir = DIR_TABLES) {
  utils::read.csv(file.path(dir, paste0(name, ".csv")), stringsAsFactors = FALSE, encoding = "UTF-8")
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
  centering <- data.frame(pitch_type = stuff$pitch_type, component = "2026 Baseline",
                          runs = stuff$stuff_runs - stuff$stuff_runs_raw)
  talent <- talent_type[as.character(talent_type$player_id) == player_id & talent_type$season == season &
                          talent_type$pitch_type %in% n$pitch_type, ]
  talent <- data.frame(pitch_type = c(talent$pitch_type, "Other"), component = "Latent Framing Talent",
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
    dplyr::mutate(part = ifelse(component == "Latent Framing Talent", "talent", "stuff")) |>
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
    ggplot2::labs(x = NULL, y = "2026 Framing Runs", fill = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(legend.position = "right", panel.grid.major.x = ggplot2::element_blank())
}

PITCH_TYPE_LABELS <- c(FF = "Four-Seam", SI = "Sinker", FC = "Cutter", SL = "Slider", ST = "Sweeper",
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

# ---- Deck charts, rebuilt in R with the paper's terms -------------------------------------
# Paper terms: "pitch characteristics" (deck: stuff) and "latent framing talent" (deck: latent
# talent). Colors follow scripts/deck/deck_07_two_source_charts.py.
COL <- c(blue = "#4F7CAC", red = "#F44A53", teal = "#5FB9B3", orange = "#FF8800", grey = "#999999")
TERM_PC <- "Pitch Characteristics"
TERM_LT <- "Latent Framing Talent"
TRAIT_LABELS <- c(x0_arm = "Release Side", extension = "Extension", z0 = "Release Height",
                  ind_vert_break = "Sink (Low IVB)", horiz_break_arm = "Arm-Side Run",
                  drag = "Drag", release_speed = "Velocity")
EDGE_LABELS <- c(arm = "Arm", glove = "Glove", top = "Top", bottom = "Bottom")

#' Shared minimal theme for the paper's charts.
theme_paper <- function(base_size = 9) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom",
                   plot.title = ggplot2::element_text(face = "bold", size = base_size + 1))
}

#' Season leaderboard ranked by latent framing talent (`framing_runs`): the top and bottom
#' `n` pitchers, with pitch-characteristic runs stacked on talent and a dot at the total.
plot_two_sources <- function(lb, n = 8, highlight = VALDEZ_ID) {
  lb <- lb[order(lb$rank), ]
  d <- rbind(utils::head(lb, n), utils::tail(lb, n))
  d$label <- factor(sprintf("%s (#%d)", d$name, d$rank), rev(sprintf("%s (#%d)", d$name, d$rank)))
  same <- sign(d$stuff_runs) == sign(d$framing_runs)
  bars <- rbind(
    data.frame(label = d$label, part = ifelse(d$framing_runs >= 0, "talent_pos", "talent_neg"),
               xmin = pmin(0, d$framing_runs), xmax = pmax(0, d$framing_runs)),
    data.frame(label = d$label, part = "pc", xmin = pmin(ifelse(same, d$framing_runs, 0), ifelse(same, d$framing_runs, 0) + d$stuff_runs),
               xmax = pmax(ifelse(same, d$framing_runs, 0), ifelse(same, d$framing_runs, 0) + d$stuff_runs)))
  bars$y <- as.numeric(bars$label)
  fills <- c(talent_pos = COL[["blue"]], talent_neg = COL[["red"]], pc = COL[["teal"]])
  ggplot2::ggplot(bars) +
    ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y - 0.32, ymax = y + 0.32, fill = part)) +
    ggplot2::geom_point(data = d, ggplot2::aes(framing_runs + stuff_runs, as.numeric(label), shape = "Total"), size = 1.6) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40") +
    ggplot2::geom_hline(yintercept = n + 0.5, linetype = "dashed", colour = "grey75") +
    ggplot2::scale_y_continuous(breaks = seq_along(levels(d$label)), labels = levels(d$label), expand = c(0.01, 0)) +
    ggplot2::scale_fill_manual(values = fills, breaks = c("talent_pos", "talent_neg", "pc"),
                               labels = c(paste(TERM_LT, "(+)"), paste(TERM_LT, "(-)"), TERM_PC)) +
    ggplot2::scale_shape_manual(values = c(Total = 16)) +
    ggplot2::labs(x = "2026 Runs (+ = Runs Saved)", y = NULL, fill = NULL, shape = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, order = 1), shape = ggplot2::guide_legend(order = 2)) +
    theme_paper() + ggplot2::theme(legend.text = ggplot2::element_text(size = 7), legend.box = "vertical", legend.spacing.y = ggplot2::unit(0, "pt"),
                                   legend.key.size = ggplot2::unit(8, "pt"))
}

#' Pitch-characteristic runs against latent framing talent runs, one point per pitcher.
plot_sources_scatter <- function(lb, highlight = VALDEZ_ID) {
  h <- lb[as.character(lb$player_id) == highlight, ]
  ggplot2::ggplot(lb, ggplot2::aes(stuff_runs, framing_runs)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey85") + ggplot2::geom_vline(xintercept = 0, colour = "grey85") +
    ggplot2::geom_point(colour = COL[["blue"]], alpha = 0.55, size = 1) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey50", linetype = "dashed", linewidth = 0.5) +
    ggplot2::geom_point(data = h, colour = COL[["red"]], size = 2.4) +
    ggplot2::annotate("text", x = h$stuff_runs, y = h$framing_runs + 0.3, label = h$name, colour = COL[["red"]],
                      hjust = 1, size = 2.8, fontface = "bold") +
    ggplot2::annotate("text", x = min(lb$stuff_runs), y = max(lb$framing_runs), hjust = 0, size = 2.8,
                      label = sprintf("r = %.2f (n = %d)", stats::cor(lb$stuff_runs, lb$framing_runs), nrow(lb))) +
    ggplot2::labs(x = "2026 Pitch Characteristic Runs", y = paste("2026", TERM_LT, "Runs")) +
    theme_paper()
}

#' Waterfall of one pitcher-season: pitch-characteristic runs by trait, the 2026 re-centering,
#' their total, latent framing talent, and net framing.
plot_waterfall <- function(pitch_parts, stuff_type, talent, player_id = VALDEZ_ID) {
  traits <- sort(colSums(pitch_parts[names(TRAIT_LABELS)]), decreasing = TRUE)
  st <- stuff_type[as.character(stuff_type$player_id) == player_id, ]
  steps <- c(stats::setNames(traits, TRAIT_LABELS[names(traits)]),
             "2026 Baseline" = sum(st$stuff_runs - st$stuff_runs_raw))
  pc <- sum(steps)
  end <- cumsum(steps)
  d <- data.frame(label = c(names(steps), paste(TERM_PC, "Total"), TERM_LT, "Total Framing"),
                  start = c(end - steps, 0, pc, 0), end = c(end, pc, pc + talent, pc + talent),
                  value = c(steps, pc, talent, pc + talent))
  d$fill <- ifelse(d$label == TERM_LT, "red", ifelse(d$label == "Total Framing", "grey", ifelse(d$value >= 0, "teal", "orange")))
  d$x <- seq_len(nrow(d))
  d$label <- factor(d$label, d$label)
  ggplot2::ggplot(d) +
    ggplot2::geom_rect(ggplot2::aes(xmin = x - 0.32, xmax = x + 0.32, ymin = pmin(start, end), ymax = pmax(start, end), fill = fill)) +
    ggplot2::geom_text(ggplot2::aes(x, pmax(start, end) + 0.12, label = sprintf("%+.2f", value),
                                    colour = value < 0), size = 2.6, fontface = "bold") +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_vline(xintercept = length(steps) + 0.5, linetype = "dashed", colour = "grey75") +
    ggplot2::scale_fill_manual(values = COL, guide = "none") +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "black", `TRUE` = COL[["red"]]), guide = "none") +
    ggplot2::scale_x_continuous(breaks = d$x, labels = levels(d$label)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.12))) +
    ggplot2::labs(x = NULL, y = "2026 Framing Runs") +
    theme_paper() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1), panel.grid.major.x = ggplot2::element_blank())
}

#' One pitcher's pitch-characteristic runs by zone edge (left) and called-strike rate minus
#' expectation, net of the league, by edge (right).
plot_edges <- function(pitch_parts, league) {
  g <- edge_gap_by_type(transform(pitch_parts, pitch_type = "All"), league)
  pc <- dplyr::summarise(pitch_parts, value = sum(all), .by = edge)
  d <- rbind(data.frame(edge = pc$edge, value = pc$value, panel = "Pitch Characteristic Runs"),
             data.frame(edge = g$edge, value = g$pts, panel = "Strikes vs Expected (Pts)"))
  d$edge <- factor(EDGE_LABELS[d$edge], EDGE_LABELS)
  d$fill <- ifelse(d$panel == "Pitch Characteristic Runs", "teal", ifelse(d$value >= 0, "blue", "red"))
  ggplot2::ggplot(d, ggplot2::aes(edge, value, fill = fill)) +
    ggplot2::geom_col(width = 0.6) + ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(panel == "Strikes vs Expected (Pts)", sprintf("%+.0f", value), sprintf("%+.2f", value)),
                                    vjust = ifelse(value >= 0, -0.3, 1.2)), size = 2.6) +
    ggplot2::facet_wrap(~panel, scales = "free_y") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.15)) +
    ggplot2::scale_fill_manual(values = COL, guide = "none") +
    ggplot2::labs(x = NULL, y = NULL) + theme_paper()
}

#' Stage-1 strike probability by count (deck's strike_surface.csv), with the 50% contour, the
#' rulebook zone and the +/- 3 in framing band drawn on an average batter.
plot_strike_surface <- function(surface, counts = c("3-0", "0-0", "0-2"), mid = 2.5, half_z = 0.9,
                                half_w = 17 / 24 + 0.12, ball = 0.12, band = 0.25) {
  surface <- surface[surface$count %in% counts, ]
  surface$z <- mid + surface$zone_z * half_z
  surface$panel <- factor(paste(surface$count, "Count"), paste(counts, "Count"))
  zones <- do.call(rbind, lapply(c(0, band, -band), function(d)
    data.frame(xmin = -half_w - d, xmax = half_w + d, ymin = mid - half_z - ball - d, ymax = mid + half_z + ball + d, band = d != 0)))
  ggplot2::ggplot(surface, ggplot2::aes(plate_x, z)) +
    ggplot2::geom_raster(ggplot2::aes(fill = p)) +
    ggplot2::geom_contour(ggplot2::aes(z = p), breaks = 0.5, colour = COL[["red"]], linewidth = 0.8) +
    ggplot2::geom_rect(data = zones, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, linetype = band),
                       inherit.aes = FALSE, fill = NA, colour = "black", linewidth = 0.4) +
    ggplot2::scale_fill_gradientn(colours = c("#FFFFFF", "#CFE0F1", COL[["blue"]], "#0B5394"), limits = c(0, 1),
                                  name = "P(Called\nStrike)") +
    ggplot2::scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dashed"), guide = "none") +
    ggplot2::facet_wrap(~panel) +
    ggplot2::coord_equal(xlim = c(-1.4, 1.4), ylim = mid + c(-1.65, 1.65), expand = FALSE) +
    ggplot2::labs(x = "Horizontal Location (Ft, Catcher's View)", y = "Height (Ft)") +
    theme_paper() + ggplot2::theme(legend.position = "right", strip.text = ggplot2::element_text(face = "bold"))
}

#' Share of player-effect variance by stage-2 term, largest first.
plot_variance <- function(v) {
  lab <- c(catcher = "Catcher", pitcher = "Pitcher", pitcher_type = "Pitcher x Pitch Type", catcher_type = "Catcher x Pitch Type")
  v$label <- stats::reorder(lab[v$term], v$share_of_variance)
  ggplot2::ggplot(v, ggplot2::aes(share_of_variance, label)) +
    ggplot2::geom_col(width = 0.6, fill = COL[["blue"]]) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", 100 * share_of_variance)), hjust = -0.2, size = 2.8) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(x = "Share of Player-Effect Variance (Log-Odds)", y = NULL) + theme_paper()
}

#' Facet label with each panel's correlation: "Catchers (r = 0.90, n = 56)".
facet_r_labels <- function(d, x, y) {
  r <- vapply(split(d, d$player), function(g) stats::cor(g[[x]], g[[y]]), numeric(1))
  n <- table(d$player)
  stats::setNames(sprintf("%ss (r = %.2f, n = %d)", tools::toTitleCase(names(r)), r, as.integer(n[names(r)])), names(r))
}

#' Our season framing runs against Baseball Savant's for one season, catchers and pitchers.
plot_savant <- function(cmp_catcher, cmp_pitcher, season) {
  d <- rbind(cbind(player = "catcher", cmp_catcher[cmp_catcher$season == season, c("framing_runs", "savant_runs")]),
             cbind(player = "pitcher", cmp_pitcher[cmp_pitcher$season == season, c("framing_runs", "savant_runs")]))
  ggplot2::ggplot(d, ggplot2::aes(savant_runs, framing_runs)) +
    ggplot2::geom_abline(linetype = "dashed", colour = "grey60") +
    ggplot2::geom_point(colour = COL[["blue"]], alpha = 0.6, size = 1) +
    ggplot2::facet_wrap(~player, scales = "free", labeller = ggplot2::as_labeller(facet_r_labels(d, "savant_runs", "framing_runs"))) +
    ggplot2::labs(x = sprintf("Savant Framing Runs, %d", season), y = sprintf("Our Framing Runs, %d", season)) +
    theme_paper()
}

#' Runs per 1,000 opportunities in season `to - 1` against `to`, for players in both seasons.
plot_season_pairs <- function(lb_pitcher, lb_catcher, to) {
  pair <- function(lb, who) {
    a <- lb[lb$season == to - 1, c("player_id", "runs_per_1000")]
    b <- lb[lb$season == to, c("player_id", "runs_per_1000")]
    m <- merge(a, b, by = "player_id", suffixes = c("_prev", "_now"))
    cbind(player = rep(who, nrow(m)), m)
  }
  d <- rbind(pair(lb_catcher, "catcher"), pair(lb_pitcher, "pitcher"))
  ggplot2::ggplot(d, ggplot2::aes(runs_per_1000_prev, runs_per_1000_now)) +
    ggplot2::geom_point(colour = COL[["blue"]], alpha = 0.5, size = 0.9) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "black", linewidth = 0.5) +
    ggplot2::facet_wrap(~player, scales = "free", labeller = ggplot2::as_labeller(facet_r_labels(d, "runs_per_1000_prev", "runs_per_1000_now"))) +
    ggplot2::labs(x = sprintf("Runs per 1,000, %d", to - 1), y = sprintf("Runs per 1,000, %d", to)) +
    theme_paper()
}

#' Spearman-Brown curves: year-to-year r projected over sample size for pitchers and catchers,
#' from each one's observed r at its median season sample, with the pitcher read off at the
#' catcher's sample.
plot_reliability <- function(r, n, max_n = 2000) {
  grid <- seq(25, max_n, by = 25)
  d <- rbind(data.frame(player = "Pitcher", n = grid, r = spearman_brown(r[["pitcher"]], n[["pitcher"]], grid)),
             data.frame(player = "Catcher", n = grid, r = spearman_brown(r[["catcher"]], n[["catcher"]], grid)))
  pts <- data.frame(player = c("Pitcher", "Catcher", "Pitcher"), n = c(n[["pitcher"]], n[["catcher"]], n[["catcher"]]),
                    r = c(r[["pitcher"]], r[["catcher"]], spearman_brown(r[["pitcher"]], n[["pitcher"]], n[["catcher"]])))
  ggplot2::ggplot(d, ggplot2::aes(n, r, colour = player, linetype = player)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(data = pts, size = 2) +
    ggplot2::annotate("text", x = pts$n[3], y = pts$r[3] + 0.13, label = sprintf("Pitcher at a Catcher's\nSample: r = %.2f", pts$r[3]),
                      colour = COL[["red"]], size = 2.6, hjust = 0.6) +
    ggplot2::scale_colour_manual(values = c(Pitcher = COL[["blue"]], Catcher = "grey55")) +
    ggplot2::scale_linetype_manual(values = c(Pitcher = "solid", Catcher = "dashed")) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(x = "Framing Opportunities per Season", y = "Year-to-Year Correlation", colour = NULL, linetype = NULL) +
    theme_paper() + ggplot2::theme(legend.position = c(0.75, 0.15))
}

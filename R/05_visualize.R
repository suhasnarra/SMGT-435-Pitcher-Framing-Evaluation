# Figures for the write-up (static PNGs, light background).
# One hue for single-series figures; blue/red for runs saved/cost (diverging, gray midpoint).

FIG_COLORS <- c(series = "#2a78d6", saved = "#2a78d6", cost = "#e34948",
                text = "#0b0b0b", muted = "#52514e", grid = "#e7e6e2", surface = "#fcfcfb")

#' Shared look: white-ish surface, recessive grid and axes, text in ink (never series color).
theme_framing <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = FIG_COLORS[["surface"]], color = NA),
      panel.grid.major = ggplot2::element_line(color = FIG_COLORS[["grid"]], linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      text = ggplot2::element_text(color = FIG_COLORS[["text"]]),
      axis.text = ggplot2::element_text(color = FIG_COLORS[["muted"]]),
      plot.subtitle = ggplot2::element_text(color = FIG_COLORS[["muted"]]),
      plot.caption = ggplot2::element_text(color = FIG_COLORS[["muted"]], hjust = 0),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      legend.position = "top", legend.justification = "left",
      plot.title.position = "plot", plot.caption.position = "plot")
}

#' Histogram of a leaderboard's framing runs per 1,000 framing opportunities.
plot_runs_distribution <- function(board, title) {
  ggplot2::ggplot(board, ggplot2::aes(x = runs_per_1000)) +
    ggplot2::geom_histogram(bins = 40, fill = FIG_COLORS[["series"]], color = FIG_COLORS[["surface"]],
                            linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = 0, color = FIG_COLORS[["muted"]], linewidth = 0.4) +
    ggplot2::labs(title = title, x = "Framing runs per 1,000 border pitches", y = "Player-seasons") +
    theme_framing()
}

#' The `n` best and `n` worst players on a (career) leaderboard, as horizontal bars:
#' blue = runs saved, red = runs cost.
plot_leaderboard_extremes <- function(board, title, n = 10) {
  board <- board[order(-board$framing_runs), ]
  top <- utils::head(board, n); bottom <- utils::tail(board, n)
  d <- rbind(top, bottom[!bottom$player_id %in% top$player_id, ])
  d$label <- ifelse(is.na(d$name), d$player_id, d$name)
  d$label <- factor(d$label, levels = rev(unique(d$label)))
  d$side <- ifelse(d$framing_runs >= 0, "Runs saved", "Runs cost")
  ggplot2::ggplot(d, ggplot2::aes(x = framing_runs, y = label, fill = side)) +
    ggplot2::geom_col(width = 0.7) +
    ggplot2::geom_vline(xintercept = 0, color = FIG_COLORS[["muted"]], linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = c("Runs saved" = FIG_COLORS[["saved"]],
                                          "Runs cost" = FIG_COLORS[["cost"]]),
                               breaks = c("Runs saved", "Runs cost"), name = NULL) +
    ggplot2::labs(title = title, subtitle = sprintf("Top and bottom %d", n),
                  x = "Framing runs (positive = runs saved)", y = NULL) +
    theme_framing() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

#' Consecutive-season pairs of runs_per_1000 for players qualifying in both seasons.
season_pairs <- function(board) {
  do.call(rbind, lapply(sort(unique(board$season))[-1], function(s) {
    merge(stats::setNames(board[board$season == s - 1, c("player_id", "runs_per_1000")],
                          c("player_id", "previous")),
          stats::setNames(board[board$season == s, c("player_id", "runs_per_1000")],
                          c("player_id", "current")), by = "player_id")
  }))
}

#' Year-to-year stability: each player's runs per 1,000 in one season against the next,
#' catchers and pitchers side by side, with the correlation in each panel.
plot_stability <- function(catcher_board, pitcher_board) {
  d <- rbind(cbind(player = "Catchers", season_pairs(catcher_board)),
             cbind(player = "Pitchers", season_pairs(pitcher_board)))
  r <- do.call(rbind, lapply(split(d, d$player), function(x) {
    data.frame(player = x$player[1], label = sprintf("r = %.2f (n = %d)", stats::cor(x$previous, x$current), nrow(x)))
  }))
  ggplot2::ggplot(d, ggplot2::aes(previous, current)) +
    ggplot2::geom_hline(yintercept = 0, color = FIG_COLORS[["grid"]]) +
    ggplot2::geom_vline(xintercept = 0, color = FIG_COLORS[["grid"]]) +
    ggplot2::geom_point(color = FIG_COLORS[["series"]], alpha = 0.45, size = 1.6) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = FIG_COLORS[["text"]],
                         linewidth = 0.7) +
    ggplot2::geom_text(data = r, ggplot2::aes(x = -Inf, y = Inf, label = label), inherit.aes = FALSE,
                       hjust = -0.1, vjust = 1.5, size = 3.5, color = FIG_COLORS[["text"]]) +
    ggplot2::facet_wrap(~player, scales = "free") +
    ggplot2::labs(title = "Year-to-year stability of framing",
                  subtitle = "Framing runs per 1,000 border pitches, consecutive seasons (2021-2026)",
                  x = "Season t", y = "Season t + 1") +
    theme_framing()
}

#' Share of player-effect variance (stage b) by term.
plot_variance_components <- function(components) {
  labels <- c(catcher = "Catcher (overall)", pitcher = "Pitcher (overall)",
              pitcher_type = "Pitcher x pitch type", catcher_type = "Catcher x pitch type")
  components$label <- factor(labels[components$term], levels = rev(labels[components$term[order(-components$share_of_variance)]]))
  ggplot2::ggplot(components, ggplot2::aes(share_of_variance, label)) +
    ggplot2::geom_col(width = 0.6, fill = FIG_COLORS[["series"]]) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.0f%%", 100 * share_of_variance)),
                       hjust = -0.2, size = 3.5, color = FIG_COLORS[["text"]]) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"),
                                expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(title = "Player-effect variance by term",
                  subtitle = "Share of player-effect variance (log-odds), 2021-2025",
                  x = NULL, y = NULL) +
    theme_framing() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

#' Runs per 1,000 pitches that each pitch characteristic moves (setting it to its pitch
#' group's mean), by pitch group. Location (plate_x, zone_z) is left out of the bars (it is
#' an order of magnitude larger and is what the umpire is meant to call); its range is in
#' the caption.
plot_characteristic_effects <- function(effects) {
  labels <- c(x0_arm = "Release side (arm)", z0 = "Release height", extension = "Extension",
              release_speed = "Velocity", drag = "Drag coefficient",
              ind_vert_break = "Induced vertical break", horiz_break_arm = "Horizontal break (arm)")
  d <- effects[effects$feature %in% names(labels), ]
  location <- 1000 * effects$mean_abs_delta_runs[effects$feature %in% c("plate_x", "zone_z")]
  d$label <- factor(labels[d$feature], levels = rev(labels))
  d$pitch_group <- factor(tools::toTitleCase(as.character(d$pitch_group)),
                          levels = c("Fastball", "Breaking", "Offspeed"))
  ggplot2::ggplot(d, ggplot2::aes(1000 * mean_abs_delta_runs, label)) +
    ggplot2::geom_col(width = 0.6, fill = FIG_COLORS[["series"]]) +
    ggplot2::facet_wrap(~pitch_group) +
    ggplot2::labs(title = "Effect of each pitch characteristic on called strikes",
                  subtitle = "Mean absolute change in runs per 1,000 border pitches when one characteristic is set to its group mean",
                  caption = sprintf("Location (plate_x, zone_z) not shown: %.0f-%.0f runs per 1,000 pitches.",
                                    min(location), max(location)),
                  x = "Runs per 1,000 pitches", y = NULL) +
    theme_framing() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

#' Season framing runs against Baseball Savant's, catchers and pitchers side by side, with
#' the y = x line and the correlation in each panel. `comparisons` binds the
#' savant_comparison tables with a `player` column.
plot_savant_agreement <- function(comparisons) {
  r <- do.call(rbind, lapply(split(comparisons, comparisons$player), function(x) {
    data.frame(player = x$player[1],
               label = sprintf("r = %.2f (n = %d)", stats::cor(x$framing_runs, x$savant_runs), nrow(x)))
  }))
  ggplot2::ggplot(comparisons, ggplot2::aes(savant_runs, framing_runs)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, color = FIG_COLORS[["muted"]], linetype = "dashed",
                         linewidth = 0.4) +
    ggplot2::geom_point(color = FIG_COLORS[["series"]], alpha = 0.5, size = 1.6) +
    ggplot2::geom_text(data = r, ggplot2::aes(x = -Inf, y = Inf, label = label), inherit.aes = FALSE,
                       hjust = -0.1, vjust = 1.5, size = 3.5, color = FIG_COLORS[["text"]]) +
    ggplot2::facet_wrap(~player, scales = "free") +
    ggplot2::labs(title = "Framing runs vs. Baseball Savant",
                  subtitle = "Player-seasons, 2021-2026; dashed line = equal",
                  x = "Savant framing runs", y = "Our framing runs") +
    theme_framing()
}

#' Save a ggplot to output/figures.
save_figure <- function(plot, name, width = 7, height = 5) {
  ggplot2::ggsave(file.path(DIR_FIGURES, name), plot, width = width, height = height, dpi = 200)
}

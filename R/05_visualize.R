# Figures for the write-up.

#' Histogram of a leaderboard's framing runs per 1,000 framing opportunities.
plot_runs_distribution <- function(board, title) {
  ggplot2::ggplot(board, ggplot2::aes(x = runs_per_1000)) +
    ggplot2::geom_histogram(bins = 40) +
    ggplot2::labs(title = title, x = "Framing runs per 1,000 border pitches", y = "Player-seasons") +
    ggplot2::theme_minimal()
}

#' Save a ggplot to output/figures.
save_figure <- function(plot, name, width = 7, height = 5) {
  ggplot2::ggsave(file.path(DIR_FIGURES, name), plot, width = width, height = height)
}

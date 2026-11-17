# Figures for the write-up.

#' Plot the distribution of player framing effects.
plot_effect_distribution <- function(effects, title = "Framing effects") {
  ggplot2::ggplot(effects, ggplot2::aes(x = effect)) +
    ggplot2::geom_histogram(bins = 40) +
    ggplot2::labs(title = title, x = "Random intercept (log-odds)", y = "Players") +
    ggplot2::theme_minimal()
}

#' Save a ggplot to output/figures.
save_figure <- function(plot, name, width = 7, height = 5) {
  ggplot2::ggsave(file.path(DIR_FIGURES, name), plot, width = width, height = height)
}

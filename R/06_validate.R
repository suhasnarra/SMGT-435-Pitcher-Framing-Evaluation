# Validating leaderboards against an outside framing model (Baseball Savant's catcher
# framing leaderboard, which also has a pitcher view). Savant credits each called pitch in
# its "shadow zone" with the run value of the strike-probability change it gets.

#' Read Savant framing leaderboards (one CSV per type and season, named <type>_<season>.csv,
#' as saved by scripts/compare_savant.R) into one table: player_id, season, savant_pitches,
#' savant_runs. Savant's rv_tot is runs from the defense's side, like framing_runs.
read_savant_framing <- function(type, dir = DIR_SAVANT) {
  files <- list.files(dir, pattern = sprintf("^%s_[0-9]{4}[.]csv$", type), full.names = TRUE)
  do.call(rbind, lapply(files, function(f) {
    x <- readr::read_csv(f, show_col_types = FALSE, progress = FALSE)
    data.frame(player_id = as.character(x$id),
               season = as.integer(sub(".*_([0-9]{4})[.]csv$", "\\1", f)),
               savant_pitches = x$pitches, savant_runs = x$rv_tot)
  }))
}

#' Join a season leaderboard to a reference on player_id and season.
join_reference <- function(board, reference) {
  merge(board, reference, by = c("player_id", "season"))
}

#' Agreement with the reference, per season and overall: Pearson and Spearman correlation of
#' total framing runs, and the share of the reference's top `top_n` our top `top_n` contains.
reference_agreement <- function(joined, top_n = 10) {
  summarize <- function(x, season) {
    top_ours <- x$player_id[order(-x$framing_runs)][seq_len(min(top_n, nrow(x)))]
    top_ref <- x$player_id[order(-x$savant_runs)][seq_len(min(top_n, nrow(x)))]
    data.frame(season = season, n_players = nrow(x),
               pearson = stats::cor(x$framing_runs, x$savant_runs),
               spearman = stats::cor(x$framing_runs, x$savant_runs, method = "spearman"),
               top_overlap = length(intersect(top_ours, top_ref)) / length(top_ref))
  }
  rbind(do.call(rbind, lapply(split(joined, joined$season), function(x) summarize(x, as.character(x$season[1])))),
        summarize(joined, "all"))
}

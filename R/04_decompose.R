# Converting model output into framing runs, using count values (SMGT 435 notes, sec. 4.4).
# Runs are from the defense's side: positive = runs saved.

#' Run value of a called strike over a ball in each "balls-strikes" count: v(c+ball) - v(c+strike).
strike_run_value <- function(count, values = COUNT_VALUES) {
  bs <- matrix(as.integer(unlist(strsplit(as.character(count), "-"))), ncol = 2, byrow = TRUE)
  unname(values[paste(bs[, 1] + 1, bs[, 2], sep = "-")] - values[paste(bs[, 1], bs[, 2] + 1, sep = "-")])
}

#' Convert a change in strike probability into runs, at each pitch's count.
strike_prob_to_runs <- function(delta_prob, count, values = COUNT_VALUES) {
  delta_prob * strike_run_value(count, values)
}

#' Framing runs each pitch's `player` ("pitcher" or "catcher") adds, from a stage b model:
#' the change in strike probability from removing that player's overall and pitch-type
#' effects (everything else kept), converted to runs at the pitch's count. Positive = runs
#' saved. Rows line up with `pitches`, the data the model was fit on.
player_framing_runs <- function(model, pitches, player) {
  data <- prepare_gam_data(pitches)
  re <- lme4::ranef(model)
  own <- 0
  for (group in c(player, paste0(player, "_type"))) {
    effect <- re[[group]][["(Intercept)"]][match(as.character(data[[group]]), rownames(re[[group]]))]
    own <- own + ifelse(is.na(effect), 0, effect)
  }
  eta <- stats::predict(model, type = "link")
  strike_prob_to_runs(stats::plogis(eta) - stats::plogis(eta - own), data$count)
}

#' Leaderboard: framing runs summed by `by` columns (e.g. c("season", "catcher") or
#' c("season", "pitcher", "pitch_type")), with framing opportunities and runs per 1,000
#' opportunities. Keeps groups with at least
#' `min_pitches` and sorts by runs within each season. The player column is renamed player_id.
framing_leaderboard <- function(pitches, runs, by, min_pitches) {
  player <- intersect(c("pitcher", "catcher"), by)
  pitches$framing_runs <- runs
  out <- pitches |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(n_pitches = dplyr::n(), framing_runs = sum(framing_runs),
                     .groups = "drop") |>
    dplyr::mutate(runs_per_1000 = 1000 * framing_runs / n_pitches) |>
    dplyr::filter(n_pitches >= min_pitches) |>
    dplyr::rename(player_id = dplyr::all_of(player)) |>
    dplyr::mutate(player_id = as.character(player_id))
  if ("season" %in% by) out <- dplyr::arrange(out, dplyr::desc(season), dplyr::desc(framing_runs))
  else out <- dplyr::arrange(out, dplyr::desc(framing_runs))
  as.data.frame(out)
}

#' Year-to-year stability of a leaderboard: correlation of each player's runs_per_1000 in
#' consecutive seasons (players qualifying in both). Framing that is a skill repeats.
leaderboard_stability <- function(board) {
  seasons <- sort(unique(board$season))
  empty <- data.frame(season = integer(), n_players = integer(), cor = numeric())
  do.call(rbind, c(list(empty), lapply(seasons[-1], function(s) {
    pair <- merge(board[board$season == s - 1, c("player_id", "runs_per_1000")],
                  board[board$season == s, c("player_id", "runs_per_1000")], by = "player_id")
    data.frame(season = s, n_players = nrow(pair),
               cor = if (nrow(pair) > 2) stats::cor(pair[[2]], pair[[3]]) else NA_real_)
  })))
}

#' Player names by MLBAM id, cached in PLAYER_NAMES_PATH; ids not cached are looked up in
#' the MLB Stats API (statsapi.mlb.com, public) in batches.
fetch_player_names <- function(ids, path = PLAYER_NAMES_PATH) {
  ids <- unique(as.character(ids))
  # readr reads and writes UTF-8 whatever the locale (write.csv escapes accents as <U+00E1>
  # under Rscript's C locale).
  cache <- if (file.exists(path)) {
    as.data.frame(readr::read_csv(path, col_types = "cc", progress = FALSE))
  } else data.frame(player_id = character(), name = character())
  missing <- setdiff(ids, cache$player_id)
  for (batch in split(missing, ceiling(seq_along(missing) / 150))) {
    url <- paste0("https://statsapi.mlb.com/api/v1/people?personIds=", paste(batch, collapse = ","))
    people <- jsonlite::fromJSON(url)$people
    if (length(people)) cache <- rbind(cache, data.frame(player_id = as.character(people$id),
                                                         name = people$fullName))
  }
  if (length(missing)) readr::write_csv(cache, path)
  cache[cache$player_id %in% ids, ]
}

#' Add a name column to a leaderboard (after player_id).
add_player_names <- function(board, names = fetch_player_names(board$player_id)) {
  board$name <- names$name[match(board$player_id, names$player_id)]
  board[c("player_id", "name", setdiff(names(board), c("player_id", "name")))]
}

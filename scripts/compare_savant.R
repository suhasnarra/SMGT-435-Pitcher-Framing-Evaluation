# Compare season framing leaderboards (from scripts/run_pipeline.R) with Baseball Savant's.
# Run from the project root after the pipeline. Pass --download to refresh the Savant CSVs.
for (f in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) source(f)

if ("--download" %in% commandArgs(TRUE)) {
  dir.create(DIR_SAVANT, recursive = TRUE, showWarnings = FALSE)
  for (type in c("catcher", "pitcher")) for (season in SEASONS) {
    url <- sprintf(paste0("https://baseballsavant.mlb.com/leaderboard/catcher-framing?type=%s",
                          "&seasonStart=%d&seasonEnd=%d&team=&min=1&csv=true"), type, season, season)
    utils::download.file(url, file.path(DIR_SAVANT, sprintf("%s_%d.csv", type, season)), quiet = TRUE)
  }
}

agreement <- list()
for (type in c("catcher", "pitcher")) {
  board <- as.data.frame(readr::read_csv(file.path(DIR_TABLES, sprintf("leaderboard_%s.csv", type)),
                                         col_types = readr::cols(player_id = "c"), progress = FALSE))
  joined <- join_reference(board, read_savant_framing(type))
  if (!nrow(joined)) next  # no qualifying players match Savant's leaderboard
  readr::write_csv(dplyr::arrange(joined, dplyr::desc(season), dplyr::desc(framing_runs)),
                   file.path(DIR_TABLES, sprintf("savant_comparison_%s.csv", type)))
  agreement[[type]] <- reference_agreement(joined)
}
agreement <- dplyr::bind_rows(agreement, .id = "player")
readr::write_csv(agreement, file.path(DIR_TABLES, "savant_agreement.csv"))
print(agreement, digits = 2)

# Offline scoring by default. Only the explicit research runner fetches data.
source("config.R")
source("R/benchmark_archive_31.R")
source("R/benchmark_providers_31.R")

season <- CURRENT_SEASON
out_dir <- "output/benchmark-research"
archive <- readr::read_csv(paste0("output/benchmark_pregame_archive_", season, ".csv"),
                           show_col_types = FALSE, guess_max = Inf)
matched <- readr::read_csv(paste0("output/benchmark_matched_", season, ".csv"),
                           show_col_types = FALSE)
result <- bench31_score_verified(archive, matched, season, out_dir)
cat("Verified player-weeks:", nrow(result$pairwise_players), "\n")

if (identical(Sys.getenv("FM_RESEARCH_BACKFILL"), "true")) {
  identity <- bench31_identity_map()
  now <- Sys.time()
  model <- archive |>
    dplyr::filter(.data$season == .env$season, provider == "fantasy_model",
                  scoring_id == "half_ppr", week %in% matched$week,
                  minutes_to_kickoff > 0, captured_at_utc < kickoff_utc, kickoff_utc < now)
  observations <- lapply(sort(unique(model$week)), function(w) {
    bench31_capture_backfill_providers(season, w, identity, model[model$week == w, ], now)
  })
  status <- dplyr::bind_rows(lapply(observations, "[[", "status"))
  rows <- dplyr::bind_rows(lapply(observations, "[[", "rows"))
  if (!nrow(rows)) stop("No historical Sleeper observations returned")
  combined <- bench31_append_missing_archive(archive, rows)
  historical <- dplyr::filter(combined, capture_mode == "historical_backfill")
  bench31_atomic_write_csv(historical, file.path(out_dir, "historical_sleeper.csv"))
  bench31_atomic_write_csv(status, file.path(out_dir, "backfill_status.csv"))
}

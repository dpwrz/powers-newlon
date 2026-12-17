# The legacy season CSV is immutable. One file per append keeps Git blobs
# bounded without ever reserializing or rounding earlier observations.
history_dir <- function(path) tools::file_path_sans_ext(path)

append_projection_history <- function(path, snap) {
  if (!nrow(snap)) return(invisible(NULL))
  stopifnot(all(is.finite(snap$week)), all(snap$week %in% 1:22))
  for (week in unique(snap$week)) {
    folder <- file.path(history_dir(path), sprintf("week-%02d", as.integer(week)))
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile(tmpdir = folder, fileext = ".tmp")
    readr::write_csv(snap[snap$week == week, , drop = FALSE], tmp)
    dest <- file.path(folder, paste0(format(Sys.time(), "%Y%m%dT%H%M%OS6", tz = "UTC"),
                                     "-", basename(tmp), ".csv"))
    if (file.size(tmp) >= 100 * 1024^2 || file.exists(dest) || !file.rename(tmp, dest))
      stop("Could not safely persist projection history: ", tmp)
  }
  invisible(NULL)
}

read_projection_history <- function(path) {
  files <- c(path[file.exists(path)], sort(list.files(history_dir(path),
    pattern = "[.]csv$", recursive = TRUE, full.names = TRUE)))
  if (!length(files)) return(data.frame())
  # Infer types once across all generations, keeping identifiers and labels literal.
  rows <- dplyr::bind_rows(lapply(files, function(f) {
    x <- readr::read_csv(f, col_types = readr::cols(.default = "c"), progress = FALSE)
    readr::stop_for_problems(x)
    x
  }))
  labels <- intersect(names(rows), c("generated_at", "model_version", "player_id",
    "player_display_name", "position", "team", "opponent", "projection_confidence",
    "locked_method_24"))
  types <- do.call(readr::cols, setNames(as.list(rep("c", length(labels))), labels))
  readr::type_convert(rows, col_types = types)
}

source("R/projection_history.R")
path <- tempfile(fileext = ".csv")
stopifnot(nrow(read_projection_history(path)) == 0)
snap <- data.frame(week = c(14L, 15L), player_id = c("0001", "0002"),
                   model_version = "3.1", projected_weekly_fppg = c(11.5, 0))
append_projection_history(path, snap)
stopifnot(nrow(read_projection_history(path)) == 2)
readr::write_csv(transform(snap, model_version = 2.5), path)
before <- tools::md5sum(path)
append_projection_history(path, transform(snap, extra = 1))
rows <- read_projection_history(path)
stopifnot(identical(before, tools::md5sum(path)), nrow(rows) == 6,
          all(table(rows$week) == 3), sum(is.na(rows$extra)) == 4,
          all(rows$player_id %in% snap$player_id),
          sum(rows$projected_weekly_fppg) == 34.5,
          inherits(try(append_projection_history(path, transform(snap, week = NA_real_)),
                       silent = TRUE), "try-error"))
cat("Projection history checks passed.\n")

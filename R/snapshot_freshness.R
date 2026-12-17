# The active regular-season week is the first one with a future kickoff.
projection_week_due <- function(schedule, now = Sys.time()) {
  if ("game_type" %in% names(schedule))
    schedule <- schedule[schedule$game_type %in% "REG", , drop = FALSE]
  if (!nrow(schedule)) stop("No regular season schedule")
  times <- as.character(schedule$gametime)
  short <- grepl("^[0-9]{1,2}:[0-9]{2}$", times)
  times[short] <- paste0(times[short], ":00")
  kick <- as.POSIXct(paste(schedule$gameday, times),
                     format = "%Y-%m-%d %H:%M:%S", tz = "America/New_York")
  future <- as.integer(schedule$week[is.finite(as.numeric(kick)) & as.numeric(kick) > as.numeric(now)])
  if (all(is.na(kick))) stop("No valid kickoff times")
  if (length(future)) min(future) else NA_integer_
}

snapshot_current <- function(snapshot, due, now = Sys.time()) {
  if (is.null(snapshot) || !length(snapshot$generated_at)) return(FALSE)
  stamp <- as.POSIXct(snapshot$generated_at, format = "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
  hours <- as.numeric(difftime(now, stamp, units = "hours"))
  isTRUE(is.finite(hours) && hours >= 0 && hours <= 48 &&
         length(snapshot$player_count) == 1 && snapshot$player_count > 0 &&
         (is.na(due) || identical(as.integer(snapshot$projection_week), as.integer(due))))
}

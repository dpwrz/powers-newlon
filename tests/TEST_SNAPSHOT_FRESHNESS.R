source("R/snapshot_freshness.R")
now <- as.POSIXct("2026-12-17 01:00:00", tz = "UTC")
schedule <- data.frame(week = c(14, 15, 16, 1), game_type = c("REG","REG","REG","WC"),
                       gameday = c("2026-12-14","2026-12-17","2026-12-24","2027-01-15"),
                       gametime = c("20:15","20:15:00","13:00","12:30"))
due <- projection_week_due(schedule, now)
s <- list(generated_at = "2026-12-17 00:00:00 UTC", projection_week = 15, player_count = 589)
stopifnot(due == 15, projection_week_due(schedule, now + 86400 * 2) == 16,
          snapshot_current(s, due, now), !snapshot_current(s, 16, now),
          !snapshot_current(s, due, now + 49 * 3600), !snapshot_current(NULL, due, now),
          !snapshot_current(s, due, now - 7200))
s$player_count <- 0
stopifnot(!snapshot_current(s, due, now))
cat("Snapshot freshness checks passed.\n")

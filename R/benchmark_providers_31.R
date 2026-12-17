# Research only. Live capture stays in benchmark_archive_31.R.
# Historical observations never enter the frozen comparison cohort.
bench31_capture_backfill_providers <- function(season, week, identity, model_rows, captured_at = Sys.time()) {
  rows <- list()
  status <- list()

  add_status <- function(provider, n, message) {
    status[[length(status) + 1]] <<- tibble::tibble(
      provider = provider,
      week = as.integer(week),
      rows_captured = as.integer(n),
      status = if (n > 0) "ok" else "unavailable",
      message = message
    )
  }

  sleeper <- bench31_fetch_sleeper_week(season, week)
  sr <- bench31_sleeper_rows(sleeper, identity, model_rows, captured_at)
  if (nrow(sr)) {
    sr$capture_mode <- "historical_backfill"
    sr$minutes_to_kickoff <- as.numeric(difftime(
      as.POSIXct(sr$kickoff_utc, tz = "UTC"), captured_at, units = "mins"
    ))
    rows[[length(rows) + 1]] <- sr
  }
  se <- attr(sleeper, "errors")
  add_status(
    "sleeper", nrow(sr),
    if (nrow(sr)) "Historical week-addressed Sleeper projection backfill"
    else if (length(se)) paste(se, collapse = " | ")
    else "No historical Sleeper rows matched"
  )

  list(rows = dplyr::bind_rows(rows), status = dplyr::bind_rows(status))
}

bench31_append_missing_archive <- function(existing, candidates) {
  existing <- bench31_normalize_archive_types(existing)
  candidates <- bench31_normalize_archive_types(candidates)
  if (!nrow(candidates)) return(existing)
  key <- function(d) paste(d$season, d$week, d$player_id, d$provider, d$scoring_id, sep = "|")
  existing_keys <- if (nrow(existing)) key(existing) else character()
  candidates <- candidates[!duplicated(key(candidates)) & !key(candidates) %in% existing_keys, , drop = FALSE]
  dplyr::bind_rows(existing, candidates) |>
    dplyr::arrange(season, week, position, provider, provider_rank, player_display_name)
}

# ---------------- Provider-neutral scoring --------------------------------

bench31_safe_cor <- function(a, b, method = "pearson") {
  a <- suppressWarnings(as.numeric(a)); b <- suppressWarnings(as.numeric(b))
  k <- is.finite(a) & is.finite(b)
  if (sum(k) < 4 || stats::sd(a[k]) == 0 || stats::sd(b[k]) == 0) return(NA_real_)
  suppressWarnings(stats::cor(a[k], b[k], method = method))
}

bench31_pair_accuracy <- function(pred_rank, actual_rank) {
  k <- is.finite(pred_rank) & is.finite(actual_rank)
  pred_rank <- pred_rank[k]; actual_rank <- actual_rank[k]
  n <- length(pred_rank)
  if (n < 2) return(c(correct = 0, pairs = 0, accuracy = NA_real_))
  correct <- 0; pairs <- 0
  for (i in seq_len(n - 1)) {
    for (j in (i + 1):n) {
      if (actual_rank[[i]] == actual_rank[[j]] || pred_rank[[i]] == pred_rank[[j]]) next
      pairs <- pairs + 1
      if ((pred_rank[[i]] - pred_rank[[j]]) * (actual_rank[[i]] - actual_rank[[j]]) > 0) correct <- correct + 1
    }
  }
  c(correct = correct, pairs = pairs, accuracy = if (pairs) correct / pairs else NA_real_)
}

bench31_cutoff <- function(position, kind = c("starter", "relevant", "topn")) {
  kind <- match.arg(kind)
  maps <- list(
    starter = c(QB = 12, RB = 24, WR = 36, TE = 12),
    relevant = c(QB = 24, RB = 36, WR = 48, TE = 24),
    topn = c(QB = 12, RB = 24, WR = 24, TE = 12)
  )
  unname(maps[[kind]][[as.character(position)]])
}

bench31_metric_group <- function(d, pos) {
  pos <- as.character(pos)[[1]]
  starter_cut <- bench31_cutoff(pos, "starter")
  relevant_cut <- bench31_cutoff(pos, "relevant")
  topn <- bench31_cutoff(pos, "topn")

  projection_n <- sum(is.finite(d$projection))
  rank_n <- sum(is.finite(d$effective_rank))
  point <- d[is.finite(d$projection), , drop = FALSE]
  starter <- point[is.finite(point$effective_rank) & point$effective_rank <= starter_cut, , drop = FALSE]
  relevant <- point[is.finite(point$effective_rank) & point$effective_rank <= relevant_cut, , drop = FALSE]

  rel_rank <- d[is.finite(d$effective_rank) & d$effective_rank <= relevant_cut, , drop = FALSE]
  pa <- bench31_pair_accuracy(rel_rank$effective_rank, rel_rank$actual_rank)

  top_hit <- NA_real_
  if (rank_n >= topn && nrow(d) >= topn) {
    pred <- which(is.finite(d$effective_rank) & d$effective_rank <= topn)
    act <- which(is.finite(d$actual_rank) & d$actual_rank <= topn)
    top_hit <- length(intersect(pred, act)) / topn
  }

  tibble::tibble(
    n = nrow(d),
    projection_n = projection_n,
    rank_n = rank_n,
    MAE = if (projection_n) mean(abs(point$actual_points - point$projection)) else NA_real_,
    RMSE = if (projection_n) sqrt(mean((point$actual_points - point$projection)^2)) else NA_real_,
    bias = if (projection_n) mean(point$actual_points - point$projection) else NA_real_,
    correlation = if (projection_n) bench31_safe_cor(point$projection, point$actual_points) else NA_real_,
    rank_correlation = if (rank_n) bench31_safe_cor(d$effective_rank, d$actual_rank, "spearman") else NA_real_,
    starter_n = nrow(starter),
    starter_MAE = if (nrow(starter)) mean(abs(starter$actual_points - starter$projection)) else NA_real_,
    relevant_n = nrow(relevant),
    relevant_MAE = if (nrow(relevant)) mean(abs(relevant$actual_points - relevant$projection)) else NA_real_,
    top_n = topn,
    top_n_hit_rate = top_hit,
    start_sit_pairs = as.integer(pa[["pairs"]]),
    start_sit_accuracy = unname(pa[["accuracy"]])
  )
}

bench31_pairwise_group <- function(d, pos) {
  pos <- as.character(pos)[[1]]
  starter_cut <- bench31_cutoff(pos, "starter")
  relevant_cut <- bench31_cutoff(pos, "relevant")
  topn <- bench31_cutoff(pos, "topn")

  d <- d |>
    dplyr::mutate(
      model_rank = rank(-model_projection, ties.method = "min", na.last = "keep"),
      external_rank = dplyr::if_else(
        is.finite(external_provider_rank),
        rank(external_provider_rank, ties.method = "min", na.last = "keep"),
        rank(-external_projection, ties.method = "min", na.last = "keep")
      ),
      actual_rank = rank(-actual_points, ties.method = "min", na.last = "keep")
    )

  point <- d[is.finite(d$model_projection) & is.finite(d$external_projection), , drop = FALSE]
  starter_union <- d[
    (is.finite(d$model_rank) & d$model_rank <= starter_cut) |
      (is.finite(d$external_rank) & d$external_rank <= starter_cut),
    , drop = FALSE
  ]
  relevant_union <- d[
    (is.finite(d$model_rank) & d$model_rank <= relevant_cut) |
      (is.finite(d$external_rank) & d$external_rank <= relevant_cut),
    , drop = FALSE
  ]

  starter_point <- starter_union[
    is.finite(starter_union$model_projection) & is.finite(starter_union$external_projection),
    , drop = FALSE
  ]
  relevant_point <- relevant_union[
    is.finite(relevant_union$model_projection) & is.finite(relevant_union$external_projection),
    , drop = FALSE
  ]

  mpa <- bench31_pair_accuracy(relevant_union$model_rank, relevant_union$actual_rank)
  epa <- bench31_pair_accuracy(relevant_union$external_rank, relevant_union$actual_rank)

  model_top <- external_top <- NA_real_
  if (nrow(d) >= topn && sum(is.finite(d$external_rank)) >= topn) {
    actual_idx <- which(d$actual_rank <= topn)
    model_idx <- which(d$model_rank <= topn)
    external_idx <- which(d$external_rank <= topn)
    model_top <- length(intersect(actual_idx, model_idx)) / topn
    external_top <- length(intersect(actual_idx, external_idx)) / topn
  }

  model_mae <- if (nrow(point)) mean(abs(point$actual_points - point$model_projection)) else NA_real_
  ext_mae <- if (nrow(point)) mean(abs(point$actual_points - point$external_projection)) else NA_real_
  model_rmse <- if (nrow(point)) sqrt(mean((point$actual_points - point$model_projection)^2)) else NA_real_
  ext_rmse <- if (nrow(point)) sqrt(mean((point$actual_points - point$external_projection)^2)) else NA_real_
  model_starter_mae <- if (nrow(starter_point)) mean(abs(starter_point$actual_points - starter_point$model_projection)) else NA_real_
  ext_starter_mae <- if (nrow(starter_point)) mean(abs(starter_point$actual_points - starter_point$external_projection)) else NA_real_
  model_relevant_mae <- if (nrow(relevant_point)) mean(abs(relevant_point$actual_points - relevant_point$model_projection)) else NA_real_
  ext_relevant_mae <- if (nrow(relevant_point)) mean(abs(relevant_point$actual_points - relevant_point$external_projection)) else NA_real_

  tibble::tibble(
    n_common = nrow(d),
    point_n_common = nrow(point),
    starter_union_n = nrow(starter_union),
    relevant_union_n = nrow(relevant_union),
    model_MAE = model_mae,
    provider_MAE = ext_mae,
    model_MAE_advantage = ext_mae - model_mae,
    model_RMSE = model_rmse,
    provider_RMSE = ext_rmse,
    model_RMSE_advantage = ext_rmse - model_rmse,
    model_bias = if (nrow(point)) mean(point$actual_points - point$model_projection) else NA_real_,
    provider_bias = if (nrow(point)) mean(point$actual_points - point$external_projection) else NA_real_,
    model_correlation = if (nrow(point)) bench31_safe_cor(point$model_projection, point$actual_points) else NA_real_,
    provider_correlation = if (nrow(point)) bench31_safe_cor(point$external_projection, point$actual_points) else NA_real_,
    model_rank_correlation = bench31_safe_cor(d$model_rank, d$actual_rank, "spearman"),
    provider_rank_correlation = bench31_safe_cor(d$external_rank, d$actual_rank, "spearman"),
    model_starter_MAE = model_starter_mae,
    provider_starter_MAE = ext_starter_mae,
    model_starter_MAE_advantage = ext_starter_mae - model_starter_mae,
    model_relevant_MAE = model_relevant_mae,
    provider_relevant_MAE = ext_relevant_mae,
    model_relevant_MAE_advantage = ext_relevant_mae - model_relevant_mae,
    top_n = topn,
    model_top_n_hit_rate = model_top,
    provider_top_n_hit_rate = external_top,
    model_start_sit_pairs = as.integer(mpa[["pairs"]]),
    provider_start_sit_pairs = as.integer(epa[["pairs"]]),
    model_start_sit_accuracy = unname(mpa[["accuracy"]]),
    provider_start_sit_accuracy = unname(epa[["accuracy"]]),
    model_start_sit_advantage = unname(mpa[["accuracy"]] - epa[["accuracy"]])
  )
}

bench31_map_metric_groups <- function(d, keys, fn) {
  if (!nrow(d)) return(tibble::tibble())
  missing <- setdiff(keys, names(d))
  if (length(missing)) stop("Benchmark grouping columns missing: ", paste(missing, collapse = ", "))

  key_parts <- lapply(keys, function(k) {
    x <- as.character(d[[k]])
    x[is.na(x)] <- "<NA>"
    x
  })
  group_id <- do.call(paste, c(key_parts, list(sep = "\u241F")))
  groups <- split(seq_len(nrow(d)), group_id, drop = TRUE)

  purrr::map_dfr(groups, function(ix) {
    g <- d[ix, , drop = FALSE]
    key <- g[1, keys, drop = FALSE]
    value <- fn(g, as.character(key$position[[1]]))
    dplyr::bind_cols(key, value)
  })
}

# Override original scorer with provider-neutral metrics and pairwise common-cohort
# comparisons against Fantasy Model.
bench31_verified_cohort <- function(archive, matched, target_season) {
  stopifnot(!anyDuplicated(matched[c("week", "id")]))
  if (!"capture_mode" %in% names(archive)) archive$capture_mode <- ""
  expected <- matched |>
    tidyr::pivot_longer(c(fantasy_model, sleeper), names_to = "provider", values_to = "expected") |>
    dplyr::transmute(week, player_id = id, position, provider, actual_points = actual, expected)

  archive |>
    dplyr::filter(
      season == target_season, scoring_id == "half_ppr",
      is.na(capture_mode) | capture_mode %in% c("", "live_pregame"),
      is.finite(projection), minutes_to_kickoff > 0,
      as.POSIXct(captured_at_utc, tz = "UTC") < as.POSIXct(kickoff_utc, tz = "UTC")
    ) |>
    dplyr::inner_join(expected, by = c("week", "player_id", "position", "provider")) |>
    dplyr::filter(is.finite(actual_points), dplyr::near(projection, expected)) |>
    dplyr::group_by(week, player_id, position) |>
    dplyr::filter(dplyr::n() == 2L, dplyr::n_distinct(provider) == 2L) |>
    dplyr::ungroup() |>
    dplyr::mutate(capture_mode = "live_pregame") |>
    dplyr::select(-expected)
}

bench31_score_verified <- function(archive, matched, season, out_dir) {
  scored <- bench31_verified_cohort(archive, matched, season) |>
    dplyr::mutate(
      projection = bench31_num(projection),
      provider_rank = bench31_num(provider_rank),
      error = dplyr::if_else(is.finite(projection), actual_points - projection, NA_real_),
      abs_error = abs(error),
      sq_error = error^2
    ) |>
    dplyr::group_by(week, provider, scoring_id, capture_mode, position) |>
    dplyr::mutate(
      effective_rank = dplyr::if_else(
        is.finite(provider_rank),
        provider_rank,
        rank(-projection, ties.method = "min", na.last = "keep")
      ),
      actual_rank = rank(-actual_points, ties.method = "min", na.last = "keep")
    ) |>
    dplyr::ungroup()

  if (!nrow(scored)) stop("No verified comparison rows")
  metric_keys <- c("week", "provider", "scoring_id", "capture_mode", "position")
  metrics <- bench31_map_metric_groups(
    scored,
    metric_keys,
    bench31_metric_group
  )
  if (nrow(scored) && (!nrow(metrics) || !all(metric_keys %in% names(metrics)))) {
    stop(
      "Benchmark metric mapper returned an invalid schema. Columns: ",
      paste(names(metrics), collapse = ", ")
    )
  }
  if (nrow(metrics)) {
    metrics <- metrics |>
      dplyr::arrange(week, position, provider, scoring_id)
  }

  model <- scored |>
    dplyr::filter(provider == "fantasy_model", scoring_id == "half_ppr") |>
    dplyr::select(
      week, player_id, position, actual_points,
      model_projection = projection,
      model_provider_rank = effective_rank
    )

  external <- scored |>
    dplyr::filter(provider != "fantasy_model") |>
    dplyr::select(
      week, player_id, position, provider, scoring_id, capture_mode,
      external_projection = projection,
      external_provider_rank = effective_rank
    )

  paired_players <- external |>
    dplyr::inner_join(model, by = c("week", "player_id", "position"))

  pairwise <- if (nrow(paired_players)) {
    pair_keys <- c("week", "provider", "scoring_id", "capture_mode", "position")
    out <- bench31_map_metric_groups(
      paired_players,
      pair_keys,
      bench31_pairwise_group
    )
    if (!nrow(out) || !all(pair_keys %in% names(out))) {
      stop(
        "Benchmark pairwise mapper returned an invalid schema. Columns: ",
        paste(names(out), collapse = ", ")
      )
    }
    out |>
      dplyr::arrange(week, position, provider, scoring_id)
  } else tibble::tibble()

  bench31_atomic_write_csv(scored, file.path(out_dir, paste0("benchmark_scored_long_", season, ".csv")))
  bench31_atomic_write_csv(metrics, file.path(out_dir, paste0("benchmark_metrics_", season, ".csv")))
  if (nrow(paired_players)) bench31_atomic_write_csv(paired_players, file.path(out_dir, paste0("benchmark_pairwise_players_", season, ".csv")))
  if (nrow(pairwise)) bench31_atomic_write_csv(pairwise, file.path(out_dir, paste0("benchmark_pairwise_", season, ".csv")))

  invisible(list(scored = scored, metrics = metrics, pairwise_players = paired_players, pairwise = pairwise))
}

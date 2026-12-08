# Walk-forward backtest: price every prop each week using only prior data, then grade it.

run_backtest <- function(data, season, weeks, n_sims = 2000, min_games = 3) {
  out <- list()
  for (wk in weeks) {
    cutoff <- game_t(season, wk)
    played <- data$weekly[data$weekly$t == cutoff & data$weekly$position %in% SKILL_POSITIONS, ]
    for (i in seq_len(nrow(played))) {
      p <- played[i, ]
      for (stat in stats_for_position(p$position)) {
        proj <- project_player(p$player_id, stat, season, wk, data)
        if (is.null(proj) || proj$games_used < min_games ||
            proj$volume_mean < STAT_SPECS[[stat]]$min_volume) next
        sims <- simulate_prop(proj, n_sims)
        line <- make_line(sims)
        prev <- recent_rows(data$weekly, data$weekly$player_id == p$player_id, cutoff, 8)
        naive_mean <- mean(prev[[stat]])
        naive_line <- floor(naive_mean) + 0.5
        out[[length(out) + 1]] <- data.frame(
          season = season, week = wk, player_id = p$player_id, player_name = p$player_name,
          position = p$position, stat = stat, line = line, model_median = stats::median(sims),
          p_over = mean(sims > line), naive_mean = naive_mean, naive_line = naive_line,
          p_over_naive = mean(sims > naive_line), actual = p[[stat]],
          stringsAsFactors = FALSE
        )
      }
    }
    message("Backtest: season ", season, " week ", wk, " done (", length(out), " props so far)")
  }
  if (length(out) == 0) return(NULL)
  do.call(rbind, out)
}

backtest_summary <- function(bt) {
  bt$over <- bt$actual > bt$line
  bt$err_model <- abs(bt$model_median - bt$actual)
  bt$err_naive <- abs(bt$naive_mean - bt$actual)
  do.call(rbind, lapply(split(bt, bt$stat), function(d) {
    data.frame(
      Prop = STAT_SPECS[[d$stat[1]]]$label,
      Props = nrow(d),
      `Over hit rate at our line` = sprintf("%.1f%%", 100 * mean(d$over)),
      `Model error (MAE)` = round(mean(d$err_model), 1),
      `Naive avg error (MAE)` = round(mean(d$err_naive), 1),
      `Model beats naive` = ifelse(mean(d$err_model) < mean(d$err_naive), "Yes", "No"),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }))
}

# How far off the line was from what actually happened, for one prop type
miss_summary <- function(bt, stat) {
  d <- bt[bt$stat == stat, ]
  miss <- d$actual - d$line
  band <- if (STAT_SPECS[[stat]]$count_only) c(1, 2) else c(10, 20)
  list(
    miss = miss, band = band, n = length(miss),
    median_abs = stats::median(abs(miss)),
    within1 = mean(abs(miss) <= band[1]),
    within2 = mean(abs(miss) <= band[2])
  )
}

# Calibration: at the naive (season-average) line the model gives a wide range of
# probabilities, so we can check whether "60% over" really happens ~60% of the time.
calibration_table <- function(bt) {
  bt$hit <- bt$actual > bt$naive_line
  bt$bin <- cut(bt$p_over_naive, breaks = seq(0, 1, 0.1), include.lowest = TRUE)
  agg <- do.call(rbind, lapply(split(bt, bt$bin, drop = TRUE), function(d) {
    data.frame(bin = as.character(d$bin[1]), predicted = mean(d$p_over_naive),
               observed = mean(d$hit), n = nrow(d), stringsAsFactors = FALSE)
  }))
  rownames(agg) <- NULL
  agg
}

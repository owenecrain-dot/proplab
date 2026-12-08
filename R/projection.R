# Project one player's prop for one game using only data from before that game.

find_game <- function(team, season, week, schedule) {
  g <- schedule[schedule$season == season & schedule$week == week &
                  (schedule$home_team == team | schedule$away_team == team), , drop = FALSE]
  if (nrow(g) == 0) return(NULL)
  g <- g[1, ]
  home <- g$home_team == team
  list(game_id = g$game_id, opponent = if (home) g$away_team else g$home_team, home = home)
}

# Recency-weighted share of team volume for one player on one team (used for "teammate out")
player_share <- function(player_id, team, spec, cutoff, data, half_life = 6, max_games = 24) {
  h <- recent_rows(data$weekly, data$weekly$player_id == player_id & data$weekly$team == team, cutoff, max_games)
  if (nrow(h) == 0) return(0)
  w <- decay_weights(nrow(h), half_life)
  s <- safe_div(wsum(h[[spec$volume]], w), wsum(h[[spec$team_volume]], w))
  if (is.na(s)) 0 else s
}

# Simple team strength: recency-weighted point differential, shrunk toward 0
team_rating <- function(tg, w) {
  diff <- tg$points_for - tg$points_against
  ok <- !is.na(diff)
  if (!any(ok)) return(0)
  sum(w[ok] * diff[ok]) / (sum(w[ok]) + 4)
}

project_player <- function(player_id, stat, season, week, data, wind = 0,
                           teammates_out = character(0), half_life = 6, max_games = 24) {
  spec <- STAT_SPECS[[stat]]
  if (is.null(spec)) stop("Unknown stat: ", stat)
  cutoff <- game_t(season, week)

  # --- Player history (strictly before this game: no look-ahead) ---
  hist <- recent_rows(data$weekly, data$weekly$player_id == player_id, cutoff, max_games)
  if (nrow(hist) == 0) return(NULL)
  pos  <- hist$position[nrow(hist)]
  team <- hist$team[nrow(hist)]
  game <- find_game(team, season, week, data$schedule)
  if (is.null(game)) return(NULL)
  prior <- get_prior(data$priors, pos, stat, season)
  w <- decay_weights(nrow(hist), half_life)
  n_eff <- sum(w)

  # --- 1. Usage share of team volume ---
  share_raw <- safe_div(wsum(hist[[spec$volume]], w), wsum(hist[[spec$team_volume]], w))
  if (is.na(share_raw)) share_raw <- prior$share
  share <- (n_eff * share_raw + K_SHARE * prior$share) / (n_eff + K_SHARE)
  freed <- 0
  if (length(teammates_out) > 0) {
    tm <- vapply(teammates_out, function(id) player_share(id, team, spec, cutoff, data, half_life, max_games), numeric(1))
    freed <- min(sum(tm), 0.8)
    share <- min(share / (1 - freed), 0.97)  # proportional redistribution of the freed volume
  }

  # --- 2. Team volume, opponent, game script ---
  tg <- recent_rows(data$team_games, data$team_games$team == team, cutoff, 16)
  og <- recent_rows(data$team_games, data$team_games$team == game$opponent, cutoff, 16)
  lg <- data$team_games[data$team_games$t < cutoff & data$team_games$t >= cutoff - 200, , drop = FALSE]
  if (nrow(tg) == 0 || nrow(lg) == 0) return(NULL)
  wt <- decay_weights(nrow(tg), half_life)
  wo <- decay_weights(nrow(og), half_life)

  team_vol <- wmean(tg[[spec$team_volume]], wt)
  league_vol <- mean(lg[[spec$league_volume]], na.rm = TRUE)
  opp_vol_factor <- if (nrow(og)) shrink_ratio(wmean(og[[spec$allowed_volume]], wo), league_vol) else 1

  rating_team <- team_rating(tg, wt)
  rating_opp  <- if (nrow(og)) team_rating(og, wo) else 0
  proj_margin <- rating_team - rating_opp + if (game$home) HFA else -HFA
  script_factor <- if (spec$pass_game) 1 - 0.008 * proj_margin else 1 + 0.012 * proj_margin
  script_factor <- clamp(script_factor, 0.8, 1.2)

  team_vol_proj <- team_vol * opp_vol_factor * script_factor
  volume_mean <- max(team_vol_proj * share, 0)

  # --- 3. Success rate (completion % / catch rate) ---
  if (is.null(spec$success)) {
    rate_player <- 1; opp_rate_factor <- 1; success_rate <- 1
  } else {
    rate_player <- (wsum(hist[[spec$success]], w) + K_RATE * prior$success_rate) /
      (wsum(hist[[spec$volume]], w) + K_RATE)
    league_rate <- safe_div(sum(lg[[spec$league_success]], na.rm = TRUE), sum(lg[[spec$league_volume]], na.rm = TRUE))
    opp_rate <- if (nrow(og)) safe_div(wsum(og[[spec$allowed_success]], wo), wsum(og[[spec$allowed_volume]], wo)) else NA_real_
    opp_rate_factor <- shrink_ratio(opp_rate, league_rate)
    success_rate <- clamp(rate_player * opp_rate_factor, 0.05, 0.95)
  }

  # --- 4. Yards per success ---
  succ_col   <- spec$success %||% spec$volume
  league_sc  <- spec$league_success %||% spec$league_volume
  allowed_sc <- spec$allowed_success %||% spec$allowed_volume
  yps_player <- (wsum(hist[[spec$yards]], w) + K_YDS * prior$yards_per_success) /
    (wsum(hist[[succ_col]], w) + K_YDS)
  league_yps <- safe_div(sum(lg[[spec$league_yards]], na.rm = TRUE), sum(lg[[league_sc]], na.rm = TRUE))
  opp_yps <- if (nrow(og)) safe_div(wsum(og[[spec$allowed_yards]], wo), wsum(og[[allowed_sc]], wo)) else NA_real_
  opp_yds_factor <- shrink_ratio(opp_yps, league_yps)
  wind <- wind %||% 0
  if (is.na(wind)) wind <- 0
  wind_factor <- if (spec$pass_game && wind > 10) max(1 - 0.006 * (wind - 10), 0.85) else 1
  yards_per_success <- max(yps_player * opp_yds_factor * wind_factor, 0.5)

  breakdown <- data.frame(
    Step = c("Games used (recency-weighted)", "Usage share of team volume",
             "Team volume (recent avg)", "Opponent volume adjustment", "Game-script adjustment",
             "Projected opportunities", "Success rate", "Yards per success", "Opponent yards adjustment",
             "Wind adjustment"),
    Value = c(
      sprintf("%d games (effective %.1f)", nrow(hist), n_eff),
      sprintf("%.1f%% (raw %.1f%%%s)", 100 * share, 100 * share_raw,
              if (freed > 0) sprintf(", +%.1f%% freed by teammates out", 100 * freed) else ""),
      sprintf("%.1f %s per game", team_vol, spec$volume),
      sprintf("x%.3f", opp_vol_factor),
      sprintf("x%.3f (projected margin %+.1f)", script_factor, proj_margin),
      sprintf("%.1f %s", volume_mean, spec$volume),
      if (is.null(spec$success)) "n/a (every carry)" else sprintf("%.1f%% (opp. x%.3f)", 100 * success_rate, opp_rate_factor),
      if (spec$count_only) "n/a (count prop)" else sprintf("%.2f yards", yards_per_success),
      if (spec$count_only) "n/a" else sprintf("x%.3f", opp_yds_factor),
      if (spec$count_only) "n/a" else sprintf("x%.3f (%.0f mph)", wind_factor, wind)
    ),
    stringsAsFactors = FALSE
  )

  list(
    stat = stat, label = spec$label, player_id = player_id,
    player_name = hist$player_name[nrow(hist)], position = pos, team = team,
    opponent = game$opponent, home = game$home, games_used = nrow(hist),
    share = share, volume_mean = volume_mean, success_rate = success_rate,
    yards_per_success = yards_per_success, per_success_sd = spec$per_success_sd,
    nb_size = spec$nb_size, count_only = spec$count_only, proj_margin = proj_margin,
    breakdown = breakdown
  )
}

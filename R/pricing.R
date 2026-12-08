# Simulate outcomes and turn them into a line and odds.

# Three-stage Monte Carlo:
#   opportunities ~ Negative binomial(mean = volume_mean, size = nb_size)
#   successes     ~ Binomial(opportunities, success_rate)
#   yards | succ  ~ Gamma(mean = succ * yards_per_success, var = succ * per_success_sd^2)
# The gamma keeps yards positive and right-skewed, like real yardage.
#
# Projection uncertainty: we don't know the player's true role or efficiency exactly, so each
# simulated game also draws its own mean volume and yards per success (mean-preserving
# lognormal noise). Without this the model was overconfident in the tails in the backtest.
VOL_UNCERTAINTY <- 0.20
EFF_UNCERTAINTY <- 0.12

mean_noise <- function(n, sd) exp(stats::rnorm(n, -sd^2 / 2, sd))  # mean 1

simulate_prop <- function(proj, n_sims = 10000, seed = NULL,
                          vol_sd = VOL_UNCERTAINTY, eff_sd = EFF_UNCERTAINTY) {
  if (!is.null(seed)) set.seed(seed)
  mu <- max(proj$volume_mean, 0) * mean_noise(n_sims, vol_sd)
  vol <- stats::rnbinom(n_sims, size = proj$nb_size, mu = mu)
  succ <- if (proj$success_rate < 1) stats::rbinom(n_sims, vol, proj$success_rate) else vol
  if (isTRUE(proj$count_only)) return(as.numeric(succ))
  yps <- proj$yards_per_success * mean_noise(n_sims, eff_sd)
  out <- numeric(n_sims)
  pos <- succ > 0
  if (any(pos)) {
    m <- succ[pos] * yps[pos]
    v <- succ[pos] * proj$per_success_sd^2
    out[pos] <- stats::rgamma(sum(pos), shape = m^2 / v, scale = v / m)
  }
  out
}

# Books set the line near the median so each side wins ~50%. Half-points avoid pushes.
# For whole-number stats (receptions) the half-point just above the median can leave the
# over well under 50%, so we take whichever neighbouring half-point is closest to 50/50.
make_line <- function(sims) {
  med <- stats::median(sims)
  cands <- c(floor(med) + 0.5, floor(med) - 0.5)
  cands <- cands[cands > 0]
  gap <- vapply(cands, function(l) abs(mean(sims > l) - 0.5), numeric(1))
  cands[which.min(gap)]
}

prob_to_american <- function(p) ifelse(p >= 0.5, -100 * p / (1 - p), 100 * (1 - p) / p)

american_to_prob <- function(odds) ifelse(odds < 0, -odds / (-odds + 100), 100 / (odds + 100))

# Model view of any line the user types in (and optionally the odds they're offered on the over)
check_line <- function(sims, line, over_odds = NA) {
  p_over <- mean(sims > line)
  p_under <- mean(sims < line)
  out <- list(line = line, p_over = p_over, p_under = p_under, p_push = 1 - p_over - p_under,
              fair_over = prob_to_american(clamp(p_over / max(p_over + p_under, 1e-9), 0.001, 0.999)),
              implied = NA_real_, edge = NA_real_, ev_per_100 = NA_real_)
  if (!is.na(over_odds) && abs(over_odds) >= 100) {
    win <- if (over_odds > 0) over_odds else 100 * 100 / abs(over_odds)
    out$implied <- american_to_prob(over_odds)
    out$edge <- p_over - out$implied
    out$ev_per_100 <- p_over * win - p_under * 100   # pushes return the stake
  }
  out
}

# vig = total overround (0.0476 makes a 50/50 prop -110 / -110)
price_line <- function(sims, line, vig = 0.0476) {
  p_over <- mean(sims > line)
  p_under <- mean(sims < line)
  tot <- p_over + p_under
  po <- if (tot > 0) clamp(p_over / tot, 0.01, 0.99) else 0.5
  pu <- 1 - po
  data.frame(
    line = line, p_over = po, p_under = pu,
    fair_over = prob_to_american(po), fair_under = prob_to_american(pu),
    book_over = prob_to_american(clamp(po * (1 + vig), 0.01, 0.99)),
    book_under = prob_to_american(clamp(pu * (1 + vig), 0.01, 0.99))
  )
}

# Alternate lines around the main line (sensitivity table)
alt_lines <- function(sims, line, step, vig = 0.0476, n = 3) {
  lines <- line + step * (-n:n)
  lines <- lines[lines > 0]
  do.call(rbind, lapply(lines, function(l) price_line(sims, l, vig)))
}

sim_summary <- function(sims) {
  q <- stats::quantile(sims, c(0.1, 0.5, 0.9), names = FALSE)
  list(p10 = q[1], median = q[2], p90 = q[3], mean = mean(sims))
}

# Players who appeared for these teams in each team's last few games before the cutoff
active_players <- function(teams, cutoff, data, last_n = 3) {
  out <- list()
  for (tm in teams) {
    tg <- data$team_games[data$team_games$team == tm & data$team_games$t < cutoff, ]
    recent_t <- utils::tail(sort(unique(tg$t)), last_n)
    w <- data$weekly[data$weekly$team == tm & data$weekly$t %in% recent_t &
                       data$weekly$position %in% SKILL_POSITIONS, ]
    if (nrow(w) == 0) next
    w$touches <- w$attempts + w$carries + w$targets
    agg <- stats::aggregate(touches ~ player_id + player_name + position, data = w, FUN = sum)
    agg <- agg[agg$touches > 0, ]
    if (nrow(agg) == 0) next
    agg$team <- tm
    out[[tm]] <- agg[order(-agg$touches), ]
  }
  if (length(out) == 0) {
    return(data.frame(player_id = character(), player_name = character(), position = character(),
                      touches = numeric(), team = character(), stringsAsFactors = FALSE))
  }
  res <- do.call(rbind, out)
  rownames(res) <- NULL
  res
}

# Price every main prop for every active player in one game
# out: player_ids ruled out. They are dropped from the board, and their usage is
# redistributed to their own teammates (an injured player on the other team has no effect,
# because player_share() only counts games for the same team).
price_game <- function(season, week, teams, data, vig = 0.0476, wind = 0, n_sims = 4000,
                       out = character(0)) {
  cutoff <- game_t(season, week)
  players <- active_players(teams, cutoff, data)
  players <- players[!players$player_id %in% out, ]
  rows <- list()
  for (i in seq_len(nrow(players))) {
    for (stat in stats_for_position(players$position[i])) {
      proj <- project_player(players$player_id[i], stat, season, week, data, wind = wind,
                             teammates_out = out)
      if (is.null(proj) || proj$volume_mean < STAT_SPECS[[stat]]$min_volume) next
      sims <- simulate_prop(proj, n_sims)
      line <- make_line(sims)
      pr <- price_line(sims, line, vig)
      rows[[length(rows) + 1]] <- data.frame(
        Player = proj$player_name, Pos = proj$position, Team = proj$team,
        Prop = proj$label, Median = round(stats::median(sims), 1), Line = line,
        `P(over)` = round(pr$p_over, 3), Over = fmt_odds(pr$book_over), Under = fmt_odds(pr$book_under),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

actual_result <- function(data, player_id, season, week, stat) {
  r <- data$weekly[data$weekly$player_id == player_id & data$weekly$t == game_t(season, week), ]
  if (nrow(r) == 0) NA_real_ else r[[stat]][1]
}

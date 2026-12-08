# Shared constants and small helpers. Plain R, no Shiny.

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# How each prop is built: volume -> successes -> yards.
# volume:   opportunities the player gets (attempts, carries, targets)
# success:  opportunities that produce yards (completions, receptions); NULL = every carry counts
# team_*:   the team's total of that volume (for usage share)
# allowed_*: what the opponent's defense has allowed
# league_*: league totals used as the baseline for opponent adjustments
STAT_SPECS <- list(
  passing_yards = list(
    label = "Passing yards", volume = "attempts", success = "completions", yards = "passing_yards",
    team_volume = "team_attempts",
    allowed_volume = "allowed_attempts", allowed_success = "allowed_completions", allowed_yards = "allowed_pass_yds",
    league_volume = "team_attempts", league_success = "team_completions", league_yards = "team_pass_yds",
    pass_game = TRUE, count_only = FALSE, per_success_sd = 10, nb_size = 30, step = 10, min_volume = 15
  ),
  rushing_yards = list(
    label = "Rushing yards", volume = "carries", success = NULL, yards = "rushing_yards",
    team_volume = "team_carries",
    allowed_volume = "allowed_carries", allowed_success = NULL, allowed_yards = "allowed_rush_yds",
    league_volume = "team_carries", league_success = NULL, league_yards = "team_rush_yds",
    pass_game = FALSE, count_only = FALSE, per_success_sd = 6, nb_size = 8, step = 5, min_volume = 3
  ),
  receiving_yards = list(
    label = "Receiving yards", volume = "targets", success = "receptions", yards = "receiving_yards",
    team_volume = "team_targets",
    allowed_volume = "allowed_targets", allowed_success = "allowed_receptions", allowed_yards = "allowed_rec_yds",
    league_volume = "team_targets", league_success = "team_receptions", league_yards = "team_rec_yds",
    pass_game = TRUE, count_only = FALSE, per_success_sd = 9, nb_size = 10, step = 5, min_volume = 2
  ),
  receptions = list(
    label = "Receptions", volume = "targets", success = "receptions", yards = "receiving_yards",
    team_volume = "team_targets",
    allowed_volume = "allowed_targets", allowed_success = "allowed_receptions", allowed_yards = "allowed_rec_yds",
    league_volume = "team_targets", league_success = "team_receptions", league_yards = "team_rec_yds",
    pass_game = TRUE, count_only = TRUE, per_success_sd = 9, nb_size = 10, step = 1, min_volume = 2
  )
)

SKILL_POSITIONS <- c("QB", "RB", "WR", "TE")

# Bump this whenever the model changes so the saved backtest is rebuilt automatically
MODEL_VERSION <- "1.2"

# Fallback priors if a position/stat combo has no league data
DEFAULT_PRIORS <- list(
  passing_yards   = list(share = 0.90, success_rate = 0.64, yards_per_success = 11.0),
  rushing_yards   = list(share = 0.15, success_rate = 1.00, yards_per_success = 4.2),
  receiving_yards = list(share = 0.10, success_rate = 0.65, yards_per_success = 10.5),
  receptions      = list(share = 0.10, success_rate = 0.65, yards_per_success = 10.5)
)

# Shrinkage strengths (how much evidence before we trust the player's own number)
K_SHARE <- 2    # games
K_RATE  <- 20   # opportunities
K_YDS   <- 15   # successes
HFA     <- 1.5  # home-field advantage, points
OPP_WEIGHT <- 0.5  # how much of an opponent's deviation from league average we believe

stats_for_position <- function(position) {
  switch(position,
    QB = c("passing_yards", "rushing_yards"),
    RB = c("rushing_yards", "receptions", "receiving_yards"),
    WR = c("receiving_yards", "receptions"),
    TE = c("receiving_yards", "receptions"),
    character(0)
  )
}

stat_choices <- function(stats) setNames(stats, vapply(stats, function(s) STAT_SPECS[[s]]$label, ""))

game_t <- function(season, week) as.integer(season) * 100L + as.integer(week)

decay_weights <- function(n, half_life = 6) {
  if (n <= 0) return(numeric(0))
  0.5^((n - seq_len(n)) / half_life)
}

wsum <- function(x, w) sum(w * x, na.rm = TRUE)

wmean <- function(x, w) {
  ok <- !is.na(x)
  if (!any(ok)) return(NA_real_)
  sum(w[ok] * x[ok]) / sum(w[ok])
}

safe_div <- function(a, b) if (length(b) == 0 || is.na(b) || b <= 0) NA_real_ else a / b

clamp <- function(x, lo, hi) pmin(pmax(x, lo), hi)

# Believe only part of how far x sits from the baseline
shrink_ratio <- function(x, base, weight = OPP_WEIGHT) {
  if (length(x) == 0 || is.na(x) || is.na(base) || base <= 0) return(1)
  1 + weight * (x / base - 1)
}

# Rows matching mask strictly before cutoff, oldest -> newest, last n
recent_rows <- function(df, mask, cutoff, n) {
  x <- df[mask & df$t < cutoff, , drop = FALSE]
  x <- x[order(x$t), , drop = FALSE]
  utils::tail(x, n)
}

fmt_odds <- function(x) ifelse(is.na(x), "-", ifelse(round(x) > 0, paste0("+", round(x)), as.character(round(x))))

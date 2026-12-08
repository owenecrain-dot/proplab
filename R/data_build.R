# Turn raw player-week stats + schedule into the tables the app uses.
# Used by data-raw/build_data.R and by the tests (with toy data).

STAT_COLS <- c("attempts", "completions", "passing_yards", "carries", "rushing_yards",
               "targets", "receptions", "receiving_yards")
TEAM_SUFFIX <- c("attempts", "completions", "pass_yds", "carries", "rush_yds",
                 "targets", "receptions", "rec_yds")

# weekly: one row per player-game with player_id, player_name, position, team, opponent,
#         season, week and STAT_COLS
# schedule: game_id, season, week, game_type, gameday, gametime, home_team, away_team,
#           home_score, away_score, roof, wind
build_app_data <- function(weekly, schedule) {
  weekly <- as.data.frame(weekly, stringsAsFactors = FALSE)
  for (col in STAT_COLS) weekly[[col]][is.na(weekly[[col]])] <- 0
  weekly <- weekly[!is.na(weekly$team) & !is.na(weekly$opponent), ]

  # Team offense per game
  off <- aggregate(weekly[STAT_COLS], by = weekly[c("season", "week", "team", "opponent")], FUN = sum)
  names(off)[match(STAT_COLS, names(off))] <- paste0("team_", TEAM_SUFFIX)

  # Defense: what each team allowed = opponent's offense
  def <- off[, c("season", "week", "opponent", paste0("team_", TEAM_SUFFIX))]
  names(def) <- c("season", "week", "team", paste0("allowed_", TEAM_SUFFIX))
  team_games <- merge(off, def, by = c("season", "week", "team"), all.x = TRUE)

  # Scores and home/away from the schedule
  sched_long <- rbind(
    data.frame(season = schedule$season, week = schedule$week, team = schedule$home_team,
               home = TRUE, points_for = schedule$home_score, points_against = schedule$away_score),
    data.frame(season = schedule$season, week = schedule$week, team = schedule$away_team,
               home = FALSE, points_for = schedule$away_score, points_against = schedule$home_score)
  )
  team_games <- merge(team_games, sched_long, by = c("season", "week", "team"), all.x = TRUE)
  team_games$t <- game_t(team_games$season, team_games$week)
  team_games <- team_games[order(team_games$team, team_games$t), ]

  # Attach team totals to each player row
  weekly <- merge(weekly, team_games[, c("season", "week", "team", "team_attempts", "team_carries", "team_targets")],
                  by = c("season", "week", "team"), all.x = TRUE)
  weekly$t <- game_t(weekly$season, weekly$week)
  weekly <- weekly[order(weekly$player_id, weekly$t), ]
  rownames(weekly) <- NULL
  rownames(team_games) <- NULL

  list(
    weekly = weekly,
    team_games = team_games,
    schedule = as.data.frame(schedule, stringsAsFactors = FALSE),
    priors = compute_priors(weekly),
    built_at = Sys.time()
  )
}

# League-average share / success rate / yards per success by position, used as shrinkage targets.
# Priors for season S use only seasons S-3 to S-1, so they never contain future information.
compute_priors <- function(weekly) {
  rows <- list()
  for (season in sort(unique(weekly$season))) {
  past <- weekly[weekly$season < season & weekly$season >= season - 3, ]
  for (pos in SKILL_POSITIONS) {
    for (stat in names(STAT_SPECS)) {
      spec <- STAT_SPECS[[stat]]
      d <- past[past$position == pos & past[[spec$volume]] > 0, ]
      if (nrow(d) < 10) next
      succ_col <- spec$success %||% spec$volume
      rows[[length(rows) + 1]] <- data.frame(
        season = season, position = pos, stat = stat,
        share = safe_div(sum(d[[spec$volume]]), sum(d[[spec$team_volume]])),
        success_rate = if (is.null(spec$success)) 1 else safe_div(sum(d[[spec$success]]), sum(d[[spec$volume]])),
        yards_per_success = safe_div(sum(d[[spec$yards]]), sum(d[[succ_col]])),
        stringsAsFactors = FALSE
      )
    }
  }
  }
  if (!length(rows)) {
    return(data.frame(season = integer(), position = character(), stat = character(), share = numeric(),
                      success_rate = numeric(), yards_per_success = numeric()))
  }
  do.call(rbind, rows)
}

get_prior <- function(priors, position, stat, season) {
  row <- priors[priors$season == season & priors$position == position & priors$stat == stat, ]
  if (nrow(row) == 1 && !anyNA(row[, c("share", "success_rate", "yards_per_success")])) {
    return(list(share = row$share, success_rate = row$success_rate, yards_per_success = row$yards_per_success))
  }
  DEFAULT_PRIORS[[stat]]
}

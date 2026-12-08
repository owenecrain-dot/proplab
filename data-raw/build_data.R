# Rebuilds data/app_data.rds from scratch. Run from the project root:
#   source("data-raw/build_data.R")
# Re-run before the demo so the latest completed week is included.
# Takes a few minutes, mostly the backtest.

library(nflreadr)

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

current <- nflreadr::most_recent_season()
seasons <- (current - 4):current

# ---- Player-week stats (nflverse) ----
ps <- as.data.frame(nflreadr::load_player_stats(seasons))
# Column names changed across nflreadr versions; normalize them
if (!"team" %in% names(ps) && "recent_team" %in% names(ps)) ps$team <- ps$recent_team
if (!"player_display_name" %in% names(ps)) ps$player_display_name <- ps$player_name
if (!"opponent_team" %in% names(ps)) stop("load_player_stats() has no opponent_team column; check nflreadr version")
if (!"completions" %in% names(ps) && "passing_completions" %in% names(ps)) ps$completions <- ps$passing_completions

ps <- ps[ps$season_type == "REG", ]
ps$position[ps$position == "FB"] <- "RB"
ps <- ps[ps$position %in% SKILL_POSITIONS, ]

weekly <- data.frame(
  player_id = ps$player_id,
  player_name = ps$player_display_name,
  position = ps$position,
  team = ps$team,
  opponent = ps$opponent_team,
  season = as.integer(ps$season),
  week = as.integer(ps$week),
  attempts = ps$attempts, completions = ps$completions, passing_yards = ps$passing_yards,
  carries = ps$carries, rushing_yards = ps$rushing_yards,
  targets = ps$targets, receptions = ps$receptions, receiving_yards = ps$receiving_yards,
  stringsAsFactors = FALSE
)

# ---- Schedule (nflverse) ----
sc <- as.data.frame(nflreadr::load_schedules(seasons))
sc <- sc[sc$game_type == "REG", ]
schedule <- data.frame(
  game_id = sc$game_id, season = as.integer(sc$season), week = as.integer(sc$week),
  game_type = sc$game_type, gameday = as.character(sc$gameday), gametime = as.character(sc$gametime),
  home_team = sc$home_team, away_team = sc$away_team,
  home_score = sc$home_score, away_score = sc$away_score,
  roof = sc$roof, wind = sc$wind,
  stringsAsFactors = FALSE
)

app_data <- build_app_data(weekly, schedule)

# ---- Walk-forward backtest on the last completed season ----
# The backtest season doesn't change week to week, so reuse the saved backtest
# (keeps weekly updates fast). Set PROPLAB_REBUILD_BACKTEST=true to force a rerun,
# e.g. after changing the model.
complete <- unique(schedule$season[schedule$week == 18 & !is.na(schedule$home_score)])
bt_season <- max(complete)
old <- if (file.exists("data/app_data.rds")) readRDS("data/app_data.rds") else NULL
force_bt <- tolower(Sys.getenv("PROPLAB_REBUILD_BACKTEST", "false")) == "true"
if (!force_bt && !is.null(old$backtest) && identical(old$backtest_season, bt_season) &&
    identical(old$model_version, MODEL_VERSION)) {
  message("Reusing saved backtest for ", bt_season)
  app_data$backtest <- old$backtest
} else {
  app_data$backtest <- run_backtest(app_data, bt_season, weeks = 4:18, n_sims = 2000)
}
app_data$backtest_season <- bt_season
app_data$model_version <- MODEL_VERSION

dir.create("data", showWarnings = FALSE)
saveRDS(app_data, "data/app_data.rds")
message("Saved data/app_data.rds: ", nrow(app_data$weekly), " player-games, ",
        nrow(app_data$backtest %||% data.frame()), " backtested props")

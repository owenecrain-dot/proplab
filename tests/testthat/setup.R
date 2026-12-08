for (f in list.files(test_path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)) source(f)

# Two toy teams, six played weeks, week 7 upcoming
make_toy_data <- function(edit = NULL) {
  players <- data.frame(
    player_id = c("q1", "w1", "w2", "r1", "q2", "w3", "r2"),
    player_name = c("QB One", "WR One", "WR Two", "RB One", "QB Two", "WR Three", "RB Two"),
    position = c("QB", "WR", "WR", "RB", "QB", "WR", "RB"),
    team = c(rep("AAA", 4), rep("BBB", 3)),
    stringsAsFactors = FALSE
  )
  rows <- list()
  for (wk in 1:6) for (i in seq_len(nrow(players))) {
    p <- players[i, ]
    r <- data.frame(p, opponent = if (p$team == "AAA") "BBB" else "AAA", season = 2025L, week = wk,
                    attempts = 0, completions = 0, passing_yards = 0, carries = 0, rushing_yards = 0,
                    targets = 0, receptions = 0, receiving_yards = 0, stringsAsFactors = FALSE)
    if (p$position == "QB") { r$attempts <- 34; r$completions <- 22; r$passing_yards <- 240; r$carries <- 3; r$rushing_yards <- 12 }
    if (p$position == "RB") { r$carries <- 16; r$rushing_yards <- 70; r$targets <- 4; r$receptions <- 3; r$receiving_yards <- 20 }
    if (p$position == "WR") {
      tg <- if (p$player_id == "w2") 6 else 10
      r$targets <- tg; r$receptions <- round(tg * 0.65); r$receiving_yards <- round(tg * 0.65) * 12
    }
    rows[[length(rows) + 1]] <- r
  }
  weekly <- do.call(rbind, rows)
  if (!is.null(edit)) weekly <- edit(weekly)
  schedule <- data.frame(
    game_id = paste0("2025_", 1:7), season = 2025L, week = 1:7, game_type = "REG",
    gameday = "2025-10-01", gametime = "13:00",
    home_team = rep(c("AAA", "BBB"), length.out = 7), away_team = rep(c("BBB", "AAA"), length.out = 7),
    home_score = c(24, 20, 27, 17, 21, 30, NA), away_score = c(20, 17, 24, 14, 24, 10, NA),
    roof = "outdoors", wind = 5, stringsAsFactors = FALSE
  )
  build_app_data(weekly, schedule)
}

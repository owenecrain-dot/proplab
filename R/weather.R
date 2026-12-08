# Second data source: Open-Meteo forecast (free, no API key) for kickoff wind at
# upcoming outdoor games. Played games use the wind recorded in the nflverse schedule.

STADIUMS <- data.frame(
  team = c("ARI","ATL","BAL","BUF","CAR","CHI","CIN","CLE","DAL","DEN","DET","GB","HOU","IND",
           "JAX","KC","LA","LAC","LV","MIA","MIN","NE","NO","NYG","NYJ","PHI","PIT","SEA","SF",
           "TB","TEN","WAS"),
  lat = c(33.5276,33.7554,39.2780,42.7738,35.2258,41.8623,39.0955,41.5061,32.7473,39.7439,42.3400,
          44.5013,29.6847,39.7601,30.3239,39.0489,33.9535,33.9535,36.0909,25.9580,44.9740,42.0909,
          29.9511,40.8135,40.8135,39.9008,40.4468,47.5952,37.4030,27.9759,36.1665,38.9078),
  lon = c(-112.2626,-84.4009,-76.6227,-78.7870,-80.8528,-87.6167,-84.5161,-81.6995,-97.0945,-105.0201,
          -83.0456,-88.0622,-95.4107,-86.1639,-81.6373,-94.4839,-118.3392,-118.3392,-115.1833,-80.2389,
          -93.2581,-71.2643,-90.0812,-74.0745,-74.0745,-75.1675,-80.0158,-122.3316,-121.9700,-82.5033,
          -86.7713,-76.8645),
  stringsAsFactors = FALSE
)

is_indoor <- function(roof) !is.na(roof) && roof %in% c("dome", "closed")

fetch_kickoff_wind <- function(home_team, gameday, gametime) {
  loc <- STADIUMS[STADIUMS$team == home_team, ]
  if (nrow(loc) != 1 || is.na(gameday)) return(NA_real_)
  url <- sprintf(paste0("https://api.open-meteo.com/v1/forecast?latitude=%.4f&longitude=%.4f",
                        "&hourly=wind_speed_10m&wind_speed_unit=mph&timezone=America%%2FNew_York",
                        "&start_date=%s&end_date=%s"),
                 loc$lat, loc$lon, gameday, gameday)
  res <- tryCatch(jsonlite::fromJSON(url), error = function(e) NULL)
  if (is.null(res) || is.null(res$hourly)) return(NA_real_)
  hr <- if (is.na(gametime) || !nzchar(gametime)) 13L else as.integer(substr(gametime, 1, 2))
  i <- match(sprintf("%sT%02d:00", gameday, hr), res$hourly$time)
  if (is.na(i)) NA_real_ else res$hourly$wind_speed_10m[i]
}

# Returns list(wind, source) for the selected game
game_wind <- function(g) {
  if (is_indoor(g$roof)) return(list(wind = 0, source = "Indoor stadium"))
  if (!is.na(g$home_score)) {
    w <- g$wind
    return(list(wind = if (is.na(w)) 0 else w,
                source = if (is.na(w)) "No recorded wind (assumed calm)" else "Recorded at kickoff (nflverse)"))
  }
  w <- fetch_kickoff_wind(g$home_team, g$gameday, g$gametime)
  if (is.na(w)) list(wind = 0, source = "Forecast unavailable (assumed calm)")
  else list(wind = round(w), source = "Kickoff forecast (Open-Meteo)")
}

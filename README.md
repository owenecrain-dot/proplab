# PropLab: NFL Player Prop Pricer

FIN 2121 final project. An R Shiny app that sets opening lines and odds for NFL player props (passing, rushing and receiving yards, receptions) the way a sportsbook's pricing model does, using only a statistical model with no betting-market inputs.

**User:** a trader at a small sportsbook, prediction market or pick'em operator who must post hundreds of props a week without paying for a licensed odds feed.
**Decision:** what line and price to open each prop at.

## Run locally

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "jsonlite", "nflreadr", "testthat", "renv"))

# 1. Build the data (a few minutes; re-run before the demo to pick up the latest week)
source("data-raw/build_data.R")

# 2. Run the tests
testthat::test_dir("tests/testthat")

# 3. Launch
shiny::runApp()
```

Pin the environment with `renv::init()` and then `renv::snapshot()`, and commit `renv.lock`.

## Deploy

```r
rsconnect::deployApp(appFiles = c("app.R", "R", "data", "methodology.md"))
```

## Weekly auto-update

`.github/workflows/weekly-update.yml` runs every Tuesday morning on GitHub. It pulls the newest week from nflverse, runs the tests, commits the new `data/app_data.rds`, and redeploys the app. The saved backtest is reused unless the model changes (`MODEL_VERSION` in `R/utils.R`), so the weekly run takes only a few minutes.

One-time setup: push the project to GitHub, then add three repository secrets (Settings → Secrets and variables → Actions): `SHINYAPPS_NAME`, `SHINYAPPS_TOKEN` and `SHINYAPPS_SECRET`, from shinyapps.io → Account → Tokens. To test it right away, open Actions → Weekly data update → Run workflow.

To update by hand instead, run `source("data-raw/build_data.R")` and then the `deployApp()` line above.

## Structure

| Path | What it holds |
|---|---|
| `app.R` | UI and server only |
| `R/utils.R` | Prop definitions, constants, helpers |
| `R/data_build.R` | Builds team totals, defense-allowed and point-in-time priors from raw data |
| `R/projection.R` | Point-in-time player projection (usage, team volume, opponent, game script, efficiency, wind) |
| `R/pricing.R` | Monte Carlo simulation, line setting, odds and hold, whole-game pricing |
| `R/weather.R` | Open-Meteo kickoff wind forecast |
| `R/backtest.R` | Walk-forward backtest and calibration |
| `data-raw/build_data.R` | One script that rebuilds `data/app_data.rds` from scratch |
| `tests/testthat/` | Unit tests on core logic, including a no-look-ahead test |
| `methodology.md` | Shown in the app's Methodology tab |

## Data sources

* **nflverse** via `nflreadr`: weekly player stats and schedules (CC-BY 4.0, free).
* **Open-Meteo**: hourly wind forecast for upcoming outdoor games (free, no key).

WRDS requirement waived by the instructor for this non-financial topic.

## Team roles

* _Name_: data pipeline
* _Name_: model and validation
* _Name_: front end and deployment

## AI use

Claude (Anthropic) was used to draft the initial app structure, model functions and tests. Every team member reviewed and can explain the code and modeling choices.

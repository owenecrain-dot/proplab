# PropLab: price NFL player props the way a sportsbook would, from the model alone.
# Functions in R/ are loaded automatically by Shiny.

library(shiny)
library(bslib)
library(plotly)
library(DT)

app_data <- readRDS("data/app_data.rds")
sched <- app_data$schedule
seasons <- sort(unique(sched$season), decreasing = TRUE)
default_season <- max(app_data$weekly$season)

last_t <- max(app_data$weekly$t)
data_note <- sprintf("Data through %d week %d · updated %s", last_t %/% 100, last_t %% 100,
                     format(app_data$built_at, "%b %d, %Y"))

default_week_for <- function(season) {
  s <- sched[sched$season == season, ]
  upcoming <- s$week[is.na(s$home_score)]
  if (length(upcoming)) min(upcoming) else max(s$week)
}

game_choices <- function(ws) {
  if (nrow(ws) == 0) return(character(0))
  ws <- ws[order(ws$gameday, ws$gametime), ]
  setNames(ws$game_id, sprintf("%s @ %s  (%s)", ws$away_team, ws$home_team, ws$gameday))
}

PAL <- list(blue = "#0072B2", orange = "#E69F00", green = "#009E73")  # Okabe-Ito, color-blind safe

info <- function(label, tip) tooltip(span(label, icon("circle-info")), tip)

# ---------------- UI ----------------
ui <- page_navbar(
  title = "PropLab: NFL Player Prop Pricer",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = FALSE,

  nav_panel(
    "Price a prop",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        tags$small(class = "text-muted", data_note),
        selectInput("season", "Season", choices = seasons, selected = default_season),
        selectInput("week", "Week", choices = 1:18, selected = default_week_for(default_season)),
        selectizeInput("game", "Game", choices = NULL),
        selectizeInput("player", "Player", choices = NULL),
        radioButtons("stat", "Prop", choices = stat_choices(names(STAT_SPECS)), selected = "passing_yards"),
        sliderInput("vig", info("Hold (vig), % ", "Total margin built into both sides. 4.8% turns a 50/50 prop into -110 / -110."),
                    min = 0, max = 10, value = 4.8, step = 0.1, post = "%"),
        sliderInput("wind", info("Wind at kickoff, mph ", "Filled in automatically from the recorded or forecast wind. Above 10 mph, passing efficiency is reduced."),
                    min = 0, max = 35, value = 0, step = 1),
        uiOutput("wind_source"),
        selectizeInput("out", info("Teammates ruled out ", "Their share of team volume is redistributed proportionally to everyone else, including this player."),
                       choices = NULL, multiple = TRUE)
      ),
      uiOutput("actual_banner"),
      layout_column_wrap(
        width = 1 / 4, fill = FALSE,
        value_box(title = "Posted line", value = textOutput("line_txt"), p(textOutput("line_sub"))),
        value_box(title = "Over", value = textOutput("over_txt"), p(textOutput("over_sub"))),
        value_box(title = "Under", value = textOutput("under_txt"), p(textOutput("under_sub"))),
        value_box(title = "80% range", value = textOutput("range_txt"), p(textOutput("range_sub")))
      ),
      card(
        card_header(info("Check a line ", "Type any line (for example one you see at a sportsbook) to get the model's probability that the over hits. Add the odds offered to see the edge.")),
        layout_columns(
          col_widths = c(3, 3, 6),
          numericInput("custom_line", "Line", value = NA, min = 0, step = 0.5),
          numericInput("custom_odds", "Odds on the over (optional, e.g. -115)", value = NA, step = 5),
          uiOutput("custom_result")
        )
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Simulated outcomes (10,000 games)"), plotlyOutput("dist", height = "320px")),
        card(card_header(info("Alternate lines ", "How the price moves if the line is set higher or lower. Shows how sensitive the number is.")),
             tableOutput("ladder"))
      ),
      card(card_header("How the number was built"), tableOutput("breakdown"))
    )
  ),

  nav_panel(
    "Price the whole game",
    card(
      card_header("Every main prop for both teams in the selected game"),
      p("Uses the game, hold and wind from the first tab. Takes a few seconds."),
      selectizeInput("slate_out", info("Players ruled out ", "Removed from the board. Their targets, carries and attempts are redistributed to their teammates, and every affected line updates."),
                     choices = NULL, multiple = TRUE, width = "100%",
                     options = list(placeholder = "Type a name to mark a player out")),
      div(
        actionButton("price_game", "Price this game", icon = icon("play"), class = "btn-primary"),
        downloadButton("dl_slate", "Download CSV")
      ),
      DTOutput("slate")
    )
  ),

  nav_panel(
    "Backtest",
    card(card_header("Walk-forward backtest"), uiOutput("bt_intro"), tableOutput("bt_summary")),
    card(
      card_header("How close were the lines? Actual result minus our line"),
      layout_columns(
        col_widths = c(3, 9),
        div(
          selectInput("bt_stat", "Prop", choices = stat_choices(names(STAT_SPECS)), selected = "receiving_yards"),
          uiOutput("miss_text")
        ),
        plotlyOutput("miss_hist", height = "340px")
      )
    ),
    card(card_header("Calibration: predicted vs. actual over rate"), plotlyOutput("bt_calib", height = "380px"))
  ),

  nav_panel(
    "Methodology",
    card(card_body(markdown(paste(readLines("methodology.md", warn = FALSE), collapse = "\n"))))
  )
)

# ---------------- Server ----------------
server <- function(input, output, session) {

  season <- reactive(as.integer(input$season))
  week <- reactive(as.integer(input$week))

  week_sched <- reactive({
    req(input$season, input$week)
    sched[sched$season == season() & sched$week == week(), ]
  })

  observe({
    ch <- game_choices(week_sched())
    updateSelectizeInput(session, "game", choices = ch, selected = if (length(ch)) ch[[1]] else character(0))
  })

  current_game <- reactive({
    req(input$game)
    g <- week_sched()
    g <- g[g$game_id == input$game, ]
    req(nrow(g) == 1)
    g
  })

  roster <- reactive({
    g <- current_game()
    active_players(c(g$away_team, g$home_team), game_t(season(), week()), app_data)
  })

  observe({
    r <- roster()
    ch <- setNames(r$player_id, sprintf("%s (%s, %s)", r$player_name, r$position, r$team))
    updateSelectizeInput(session, "player", choices = ch, selected = if (length(ch)) ch[[1]] else character(0))
  })

  wind_info <- reactive(game_wind(current_game()))
  observe(updateSliderInput(session, "wind", value = wind_info()$wind))
  output$wind_source <- renderUI(tags$small(class = "text-muted", "Source: ", wind_info()$source))

  player_row <- reactive({
    req(input$player)
    r <- roster()
    r <- r[r$player_id == input$player, ]
    req(nrow(r) >= 1)
    r[1, ]
  })

  observe({
    p <- player_row()
    st <- stats_for_position(p$position)
    updateRadioButtons(session, "stat", choices = stat_choices(st), selected = st[1])
    tm <- roster()
    tm <- tm[tm$team == p$team & tm$player_id != p$player_id, ]
    updateSelectizeInput(session, "out", choices = setNames(tm$player_id, tm$player_name), selected = character(0))
  })

  # Core computation (fast: ~0.1s), so it re-runs live on any input change
  result <- reactive({
    p <- player_row()
    req(input$stat)
    validate(need(input$stat %in% stats_for_position(p$position), "Choose a prop that fits this player's position."))
    proj <- project_player(p$player_id, input$stat, season(), week(), app_data,
                           wind = input$wind, teammates_out = input$out %||% character(0))
    validate(need(!is.null(proj), "Not enough history before this week to price this player."))
    sims <- simulate_prop(proj, n_sims = 10000, seed = 2121)
    list(proj = proj, sims = sims, line = make_line(sims), summ = sim_summary(sims))
  })

  priced <- reactive(price_line(result()$sims, result()$line, input$vig / 100))

  actual <- reactive({
    r <- result()
    actual_result(app_data, r$proj$player_id, season(), week(), r$proj$stat)
  })

  output$line_txt <- renderText(sprintf("%.1f", result()$line))
  output$line_sub <- renderText({
    pr <- result()$proj
    sprintf("%s %s vs %s%s", pr$player_name, tolower(pr$label), pr$opponent, if (pr$home) " (home)" else " (away)")
  })
  output$over_txt <- renderText(fmt_odds(priced()$book_over))
  output$over_sub <- renderText(sprintf("Fair %s · %.1f%% chance", fmt_odds(priced()$fair_over), 100 * priced()$p_over))
  output$under_txt <- renderText(fmt_odds(priced()$book_under))
  output$under_sub <- renderText(sprintf("Fair %s · %.1f%% chance", fmt_odds(priced()$fair_under), 100 * priced()$p_under))
  output$range_txt <- renderText(sprintf("%.0f to %.0f", result()$summ$p10, result()$summ$p90))
  output$range_sub <- renderText(sprintf("Median %.1f · mean %.1f", result()$summ$median, result()$summ$mean))

  output$actual_banner <- renderUI({
    a <- actual()
    if (is.na(a)) return(NULL)
    side <- if (a > result()$line) "OVER" else "UNDER"
    div(class = "alert alert-secondary py-2",
        sprintf("This game has been played. Actual result: %s → would have gone %s.", format(a), side))
  })

  output$dist <- renderPlotly({
    r <- result()
    vline <- function(x, col, dash) list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = 1, yref = "paper",
                                         line = list(color = col, dash = dash, width = 2))
    shapes <- list(vline(r$line, PAL$orange, "dash"))
    ann <- list(list(x = r$line, y = 1, yref = "paper", text = paste("Line", r$line),
                     showarrow = FALSE, xanchor = "left", yanchor = "bottom"))
    a <- actual()
    if (!is.na(a)) {
      shapes[[2]] <- vline(a, PAL$green, "solid")
      ann[[2]] <- list(x = a, y = 0.9, yref = "paper", text = paste("Actual", a),
                       showarrow = FALSE, xanchor = "left")
    }
    plot_ly(x = r$sims, type = "histogram", nbinsx = 60, marker = list(color = PAL$blue),
            hovertemplate = "%{x}: %{y} games<extra></extra>") |>
      layout(xaxis = list(title = r$proj$label), yaxis = list(title = "Simulated games"),
             shapes = shapes, annotations = ann, bargap = 0.05) |>
      config(displayModeBar = FALSE)
  })

  output$ladder <- renderTable({
    r <- result()
    al <- alt_lines(r$sims, r$line, STAT_SPECS[[r$proj$stat]]$step, input$vig / 100)
    data.frame(Line = sprintf("%.1f", al$line),
               `P(over)` = sprintf("%.1f%%", 100 * al$p_over),
               Over = fmt_odds(al$book_over), Under = fmt_odds(al$book_under),
               check.names = FALSE)
  }, striped = TRUE, align = "c")

  output$custom_result <- renderUI({
    r <- result()
    l <- input$custom_line
    if (is.null(l) || is.na(l)) {
      return(p(class = "text-muted", sprintf("Enter a line to check it. The model's own line is %.1f.", r$line)))
    }
    if (l < 0) return(p(class = "text-danger", "The line must be 0 or higher."))
    odds <- input$custom_odds %||% NA
    if (!is.na(odds) && abs(odds) < 100) return(p(class = "text-danger", "American odds must be -100 or below, or +100 or above."))
    ck <- check_line(r$sims, l, odds)
    lines <- list(
      tags$h4(sprintf("Over %.1f: %.1f%%", l, 100 * ck$p_over)),
      p(sprintf("Under: %.1f%%%s · Fair price on the over: %s",
                100 * ck$p_under,
                if (ck$p_push > 0.001) sprintf(" · Push: %.1f%%", 100 * ck$p_push) else "",
                fmt_odds(ck$fair_over)))
    )
    if (!is.na(ck$edge)) {
      verdict <- if (ck$edge > 0) "Model sees value on the over" else "No value on the over at this price"
      lines[[3]] <- p(tags$strong(verdict), sprintf(" (book implies %.1f%%, edge %+.1f pts, expected value %+.2f per $100)",
                                                     100 * ck$implied, 100 * ck$edge, ck$ev_per_100))
    }
    tagList(lines)
  })

  output$breakdown <- renderTable(result()$proj$breakdown, striped = TRUE)

  # ---- Whole-game slate ----
  slate <- reactiveVal(NULL)

  # Injury list for the whole game, grouped by team
  observe({
    r <- roster()
    groups <- lapply(split(r, r$team), function(d) setNames(d$player_id, sprintf("%s (%s)", d$player_name, d$position)))
    updateSelectizeInput(session, "slate_out", choices = groups, selected = character(0))
  })
  # Clear an old board when the game or the injury list changes, so it's never stale
  observeEvent(list(input$game, input$slate_out), slate(NULL), ignoreNULL = FALSE)

  compute_slate <- function() {
    g <- current_game()
    withProgress(message = "Pricing every player in the game...", value = 0.3, {
      price_game(season(), week(), c(g$away_team, g$home_team), app_data,
                 vig = input$vig / 100, wind = input$wind, out = input$slate_out %||% character(0))
    })
  }
  observeEvent(input$price_game, slate(compute_slate()))
  output$slate <- renderDT({
    validate(need(!is.null(slate()), "Click 'Price this game' to build the board."))
    datatable(slate(), rownames = FALSE, filter = "top", options = list(pageLength = 25))
  })
  output$dl_slate <- downloadHandler(
    filename = function() paste0("proplab_", input$game, ".csv"),
    content = function(file) {
      d <- slate()
      if (is.null(d)) d <- compute_slate()
      write.csv(d, file, row.names = FALSE)
    }
  )

  # ---- Backtest ----
  bt <- app_data$backtest
  output$bt_intro <- renderUI({
    if (is.null(bt)) return(p("No backtest found. Run data-raw/build_data.R."))
    p(sprintf(paste("Every prop for the %d season (weeks 4 to 18) was priced using only data available before that game,",
                    "then graded against what happened. A well-set line should go over about 50%% of the time.",
                    "\"Naive\" is the player's average over his last 8 games."),
              app_data$backtest_season))
  })
  output$bt_summary <- renderTable(if (!is.null(bt)) backtest_summary(bt), striped = TRUE)
  output$miss_text <- renderUI({
    validate(need(!is.null(bt), ""))
    ms <- miss_summary(bt, input$bt_stat)
    validate(need(ms$n > 0, "No backtested props of this type."))
    unit <- if (STAT_SPECS[[input$bt_stat]]$count_only) "catches" else "yards"
    tagList(
      p(sprintf("%d props graded.", ms$n)),
      p(sprintf("Typical (median) miss: %.1f %s.", ms$median_abs, unit)),
      p(sprintf("Within ±%d %s: %.0f%%", ms$band[1], unit, 100 * ms$within1)),
      p(sprintf("Within ±%d %s: %.0f%%", ms$band[2], unit, 100 * ms$within2)),
      p(class = "text-muted", "Right of zero = went over the line; left = went under.")
    )
  })
  output$miss_hist <- renderPlotly({
    validate(need(!is.null(bt), "No backtest available."))
    ms <- miss_summary(bt, input$bt_stat)
    validate(need(ms$n > 0, "No backtested props of this type."))
    plot_ly(x = ms$miss, type = "histogram", nbinsx = 50, marker = list(color = PAL$blue),
            hovertemplate = "%{x}: %{y} props<extra></extra>") |>
      layout(xaxis = list(title = paste("Actual minus line,", tolower(STAT_SPECS[[input$bt_stat]]$label))),
             yaxis = list(title = "Props"), bargap = 0.05,
             shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = 1, yref = "paper",
                                line = list(color = PAL$orange, dash = "dash", width = 2)))) |>
      config(displayModeBar = FALSE)
  })

  output$bt_calib <- renderPlotly({
    validate(need(!is.null(bt), "No backtest available."))
    ct <- calibration_table(bt)
    plot_ly(ct, x = ~predicted, y = ~observed, type = "scatter", mode = "markers+lines",
            marker = list(color = PAL$blue, size = ~pmin(6 + sqrt(n), 30)),
            text = ~paste0(n, " props"), hovertemplate = "Predicted %{x:.2f}<br>Observed %{y:.2f}<br>%{text}<extra></extra>",
            name = "Model") |>
      add_trace(x = c(0, 1), y = c(0, 1), type = "scatter", mode = "lines", inherit = FALSE,
                line = list(dash = "dash", color = "grey"), hoverinfo = "skip", name = "Perfect calibration") |>
      layout(xaxis = list(title = "Model P(over) at the player's recent-average line", range = c(0, 1)),
             yaxis = list(title = "Actual share that went over", range = c(0, 1)))
  })
}

shinyApp(ui, server)

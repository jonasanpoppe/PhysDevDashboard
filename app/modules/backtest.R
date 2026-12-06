# The forecasts' track record (Analytics › Track record; R/backtest.R): how
# each forecast would have done, refitted from past dates. In the sidebar:
# the overview (every forecast against every horizon, a tile each, coloured
# by skill) or one forecast over time at one horizon, with its target. Below
# the figure the numbers per horizon. A failed check is only shown, the
# forecast's band is not changed. Data: forecast_backtest,
# forecast_track_record, forecast_backtest_series, strength_sessions,
# weight_daily; figures: R/plot_backtest.R.

backtest_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      open = sidebar_open,
      title = "Track record",
      selectInput(ns("view"), "Forecast", choices = NULL),
      conditionalPanel(sprintf("input['%s'] != 'overview'", ns("view")),
                       radioButtons(ns("horizon"), "Weeks ahead", choices = "8", inline = TRUE))   # the build's horizons, from the server
    ),
    card(
      full_screen = TRUE,
      card_body(
        uiOutput(ns("summary")),
        plotOutput(ns("plot"), height = "auto"),
        uiOutput(ns("table"))
      ),
      read_footer(
        "How each forecast would have done: refitted from past dates with only the data up to them, and checked against what happened.",
        paste("Strength: every lift category with a target, on its main lift (a variant on its parent's ceiling,",
              "scaled by its ratio), every round of it fitted from the round's start. The middle aptitude is the",
              "forecast; its band runs from the low to the high aptitude, so about 8 outcomes in 10 should fall",
              "inside. Weight: the recent pace in a straight line, its band the spread of the weekly changes",
              "before (about 7 in 10 inside)."),
        paste("Overview: a tile per forecast and horizon, blue where it beat the naive forecast (the last value",
              "carried forward), bronze where it did worse. One forecast: the grey line is what was measured;",
              "from each date the forecast was made, a line to what it said, the bar its band, the point filled",
              "when the outcome (×) fell inside the band. The dotted line is the target."),
        paste("Off by: the median distance between forecast and outcome. Bias: the median error; for strength",
              "+ means the forecast ran ahead of you, for weight − means it promised a lighter you than happened."),
        paste("No skill: not better than the naive forecast. Band too narrow: the outcome fell inside its band far",
              "less often than the band claims. Too few checks: not enough outcomes yet to say."),
        paste("The history is today's: later exports may have revised past values. A forecast is made from every",
              "week, so the record keeps running, but checks a week apart overlap: far less independent than their",
              "count suggests.")
      )
    )
  )
}

backtest_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ready <- db_has_table("forecast_track_record") && db_has_table("forecast_backtest")
    tr <- if (ready) query("SELECT * FROM forecast_track_record") else NULL
    bt <- if (ready) query("SELECT * FROM forecast_backtest") %>% mutate(origin = as.Date(origin), date = as.Date(date)) else NULL
    series <- if (db_has_table("forecast_backtest_series")) query("SELECT * FROM forecast_backtest_series") else NULL
    # The median miss split by whether the forecast was made in a cut
    # (Milestone 1.6: Target odds, step 3)
    by_phase <- if (db_has_table("forecast_miss_quantiles"))
      query("SELECT forecast, series, phase, horizon_weeks, n, offset FROM forecast_miss_quantiles
             WHERE phase IN ('cut', 'not cut') AND abs(p - 0.5) < 1e-9") else NULL

    # The views: the overview, then each forecast with checks
    key <- function(f, s) paste(f, s, sep = "|")
    shown <- if (ready) distinct(bt, forecast, series) %>% arrange(forecast, series) else NULL
    label <- function(f, s) if (f == "weight") "Weight: the recent pace" else sprintf("Strength: %s", s)
    observe({
      views <- c("Overview: every forecast" = "overview")
      if (!is.null(shown) && nrow(shown)) {
        views <- c(views, setNames(key(shown$forecast, shown$series), mapply(label, shown$forecast, shown$series)))
      }
      updateSelectInput(session, "view", choices = views)
      h <- if (ready) sort(unique(as.integer(bt$horizon_weeks))) else integer()
      updateRadioButtons(session, "horizon", choices = setNames(h, h), selected = if (8 %in% h) 8 else h[1],
                         inline = TRUE)
    })
    picked <- reactive({
      req(input$view, input$view != "overview")
      parts <- strsplit(input$view, "|", fixed = TRUE)[[1]]
      list(forecast = parts[1], series = parts[2])
    })

    output$summary <- renderUI({
      validate(need(ready && nrow(tr) > 0, "No forecast has an outcome to check yet: run just build."))
      none <- if (!is.null(series)) filter(series, checks == 0) else NULL
      if (identical(input$view, "overview")) {
        tagList(
          p(class = "px-1 mb-1", "Every forecast at every horizon: does it beat carrying the last value forward, and does its band hold the outcome as often as it claims?"),
          if (!is.null(none) && nrow(none)) p(class = "px-1 mb-1 small text-muted",
            paste0("Not checked: ", paste(sprintf("%s (%s)", none$series, none$why_none), collapse = "; "), ".")))
      } else {
        sel <- picked()
        s <- if (!is.null(series)) filter(series, forecast == sel$forecast, .data$series == sel$series)
        p(class = "px-1 mb-1", if (sel$forecast == "weight") "The trend weight, and what the recent pace said it would be." else
          sprintf("%s, the category's main lift: its session bests (e1RM), and what the curve said they would be.",
                  s$measure[1] %||% sel$series))
      }
    })

    measured <- reactive({
      sel <- picked()
      if (sel$forecast == "weight") {
        query("SELECT date, trend_kg AS value FROM weight_daily WHERE trend_kg IS NOT NULL ORDER BY date")
      } else {
        lift <- filter(series, forecast == "strength", .data$series == sel$series)$measure[1]
        query("SELECT date, e1rm AS value FROM strength_sessions WHERE lift = ? ORDER BY date", params = list(lift))
      }
    })

    output$plot <- renderPlot({
      req(ready, input$view)
      pal <- ui_palette()
      if (input$view == "overview") return(plot_track_record_grid(tr, pal = pal))
      sel <- picked()
      req(input$horizon)
      rows <- filter(bt, forecast == sel$forecast, series == sel$series, horizon_weeks == as.numeric(input$horizon))
      validate(need(nrow(rows) > 0, "No outcome at this horizon yet."))
      target <- rows$target[1]
      plot_backtest_series(rows, measured(), target = target,
                           ylab = if (sel$forecast == "weight") "Trend weight (kg)" else "e1RM (kg)",
                           target_label = if (!is.na(target)) sprintf("target %s kg%s", fmt_num(target),
                                                                      if (sel$forecast == "strength") " (e1RM)" else ""),
                           pal = pal)
    }, res = 96, height = function() if (identical(input$view, "overview")) 120 + 70 * max(1, length(unique(paste(tr$forecast, tr$series)))) else 420)

    output$table <- renderUI({
      req(ready, input$view, input$view != "overview")
      sel <- picked()
      g <- filter(tr, forecast == sel$forecast, series == sel$series) %>% arrange(horizon_weeks)
      badge <- c("passes" = physdev$cat[[3]], "too few checks" = physdev$fg_muted,
                 "no skill" = physdev$div_low, "band too narrow" = physdev$div_low)
      signed <- function(x) sprintf("%s%.1f kg", if (x > 0) "+" else if (x < 0) "−" else "", abs(x))
      tab <- div(class = "table-responsive", tags$table(class = "table table-sm mt-2 mb-0",
        tags$thead(tags$tr(tags$th("Ahead"), tags$th("Track record"), tags$th(class = "text-end", "Bias"),
                           tags$th("Check"))),
        tags$tbody(lapply(seq_len(nrow(g)), \(i) tags$tr(
          tags$td(sprintf("%d weeks", as.integer(g$horizon_weeks[i]))),
          tags$td(class = "small", sub("^[0-9]+ weeks ahead: ", "", track_record_line(g[i, ]))),
          tags$td(class = "small text-end", signed(g$bias[i])),
          tags$td(span(class = "badge", style = sprintf("background: %s; color: #FFFFFF;", badge[[g$status[i]]]),
                       g$status[i])))))))
      ph <- if (!is.null(by_phase) && sel$forecast == "strength")
        filter(by_phase, forecast == sel$forecast, series == sel$series)
      cell <- function(h, phase) {
        x <- ph[ph$horizon_weeks == h & ph$phase == phase, ]
        if (!nrow(x)) "–" else sprintf("%s (%d)", signed(x$offset[1]), as.integer(x$n[1]))
      }
      tagList(tab, if (!is.null(ph) && nrow(ph)) tagList(
        tags$p(class = "small mt-3 mb-1",
               "In a cut or not: the median miss (outcome − forecast; − means the forecast ran ahead), by whether the trend weight was falling at the cut pace or faster over the weeks before the forecast (config/app.yml, backtest: cut_rate_kg_per_week and rate_weeks). Checks in brackets; few rounds, so a hint, not a finding."),
        tags$table(class = "table table-sm small mb-0",
          tags$thead(tags$tr(tags$th("Ahead"), tags$th(class = "text-end", "In a cut"), tags$th(class = "text-end", "Not in a cut"))),
          tags$tbody(lapply(sort(unique(ph$horizon_weeks)), \(h) tags$tr(
            tags$td(sprintf("%d weeks", as.integer(h))), tags$td(class = "text-end", cell(h, "cut")),
            tags$td(class = "text-end", cell(h, "not cut"))))))))
    })
  })
}

# Year plan: the blocks of the year, the long rides leading up to the goal
# ride, and the km a month beside the plan's guide. Data:
# riding_plan_blocks, riding_plan_months, riding_plan_steps (R/year_plan.R)
# and strava_rides; charts: R/plot_riding.R.

year_plan_controls <- function(id) {
  ns <- NS(id)
  radioButtons(ns("view"), "Show",
               choices = c("Long rides to the goal" = "rides", "Km a month" = "months", "The blocks" = "blocks"))
}

year_plan_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    uiOutput(ns("headline")),
    conditionalPanel("input.view != 'blocks'", ns = ns, plotOutput(ns("plot"), height = "420px")),
    conditionalPanel("input.view == 'blocks'", ns = ns, div(class = "table-responsive", uiOutput(ns("blocks")))),
    read_footer_output(ns("footer"))
  )
}

year_plan_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- function(t) if (db_has_table(t)) query(paste("SELECT * FROM", t)) else NULL
    blocks <- tbl("riding_plan_blocks"); months <- tbl("riding_plan_months"); steps <- tbl("riding_plan_steps")
    rides <- query("SELECT * FROM strava_rides")
    planned <- !is.null(blocks) && nrow(blocks) > 0
    need_plan <- function() validate(need(planned, "No year plan yet: add riding.year_plan to config/goals.yml, then run just build."))

    output$headline <- renderUI({
      need_plan()
      now <- blocks[blocks$state == "current", ]
      nxt <- if (!is.null(steps) && nrow(steps)) year_plan_next(steps) else NULL
      div(class = "px-3 pt-2",
        if (nrow(now)) div(tags$b(sprintf("Now: %s", now$label[1])), sprintf(" (until %s). %s", fmt_day(now$to[1]), now$ride[1])),
        if (!is.null(nxt) && nrow(nxt)) div(tags$b(sprintf("Next long ride: %s", ride_step_text(nxt$km, nxt$gain_m))),
          sprintf(" by %s; longest in %s so far: %s.", fmt_day(nxt$by), format(as.Date(nxt$by), "%Y"),
                  if (is.na(nxt$longest_km)) "none yet" else paste(fmt_num(nxt$longest_km), "km"))))
    })

    output$plot <- renderPlot({
      need_plan()
      pal <- ui_palette()
      if (identical(input$view, "months")) plot_year_plan_months(months, pal = pal)
      else plot_year_plan_rides(rides, blocks, steps, pal = pal)
    }, res = 96) %>%
      bindCache(plot_key(input, "plot"))

    output$blocks <- renderUI({
      need_plan()
      tags$table(class = "table table-sm mb-2",
        tags$thead(tags$tr(lapply(c("When", "Block", "Weekend ride", "Lifting", "Checkpoint"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(blocks)), function(i) {
          b <- blocks[i, ]
          tags$tr(class = if (b$state == "current") "table-active",
                  tags$td(style = "white-space: nowrap;", sprintf("%s to %s", sub(" \\d{4}$", "", fmt_day(b$from)), fmt_day(b$to))),
                  tags$td(tags$b(b$label), if (b$state == "current") " (now)"),
                  tags$td(b$ride), tags$td(b$lifting), tags$td(b$checkpoint))
        })))
    })

    output$footer <- renderUI(switch(input$view %||% "rides",
      rides = read_this("Every ride since the plan began, over the plan's blocks, with the long rides leading up to the goal.",
                        "Dots: rides (Strava, all ride types). Diamonds: the plan's long rides on their day, filled once a ride that year had the distance and the climbing. The dotted line: today."),
      months = read_this("Km ridden each month beside the plan's guide.",
                         "The guide follows from the long rides; it is not a target and nothing is judged by it. This month's bar is the km so far."),
      blocks = read_this("What each block's weekend ride and lifting are for.",
                         "From riding.year_plan in config/goals.yml. The heart-rate bands for zone 2 and the sweet spot are under Plan: time in heart-rate bands.")))
  })
}

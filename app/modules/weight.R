# Weight module: status tiles, then one figure at a time, chosen from a
# dropdown; each figure's own options show only while it is selected.
# Data: R/weight_plan.R; charts: R/plot_weight.R.

weight_figures <- c("Trend weight and goal pace" = "trend",
                    "Week by week against the plan" = "weeks",
                    "Intake and steps" = "intake")

# Each figure's footer: the sentence shown, then the paragraphs folded
# under "How to read this" (read_this(), app/read_this.R)
weight_footers <- list(
  trend = list("Dots are weigh-ins (measurements); the line is MacroFactor's trend weight; dashed is the goal pace.",
               "The trend is a model output that MacroFactor recalculates. The goal pace includes its pause.",
               "Ringed: a weigh-in the data checks flagged (filled while new, hollow once accepted as real)."),
  weeks = list("Each bar is the change in trend weight over a Monday-to-Sunday week; the black tick is the planned change for that week.",
               "Grey: before the plan. Pale: the week isn't over."),
  intake = list("Weekly averages over logged days.",
                "The day of the export is left out: it wasn't finished.",
                "Underreported days (logged at under half the typical intake of the days around them, or nothing logged; Analytics > Data checks) are left out too, unless accepted there as real: a hollow point marks a week's average with them.",
                "Steps are the wrist device's count (Fitbit, then Garmin), not MacroFactor's; a week spanning the switch has none; days the device wasn't worn (Data checks) are left out, a hollow point marks the average with them.")
)

weight_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      open = sidebar_open,   # closed on phones: the figure first
      title = "Weight",
      selectInput(ns("figure"), "Figure", choices = weight_figures),
      conditionalPanel(
        "input.figure == 'trend'", ns = ns,
        radioButtons(ns("period"), "Period",
                     choices = c("Since 90 days before the plan" = "plan", "Everything" = "all"))
      ),
      conditionalPanel(
        "input.figure == 'intake'", ns = ns,
        selectInput(ns("metric"), "Metric",
                    choices = setNames(names(weight_intake_metrics), weight_intake_metrics))
      )
    ),
    uiOutput(ns("tiles")),
    card(
      full_screen = TRUE,
      fill_plot(ns("plot"), min_height = 280),
      uiOutput(ns("flags"), fill = FALSE),
      read_footer_output(ns("footer"))
    )
  )
}

weight_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    daily  <- query("SELECT * FROM weight_daily")
    weekly <- query("SELECT * FROM weight_weekly")
    st     <- query("SELECT * FROM weight_status")
    goal   <- as.list(query("SELECT * FROM weight_goal"))
    flags  <- if (db_has_table("data_flags")) query("SELECT * FROM data_flags") else NULL
    labels <- query("SELECT variable, label FROM analytics_variables")
    trend_from <- reactive(if (identical(input$period, "all")) NULL else as.Date(goal$start_date) - 90)
    # The flags behind the figure shown: weigh-ins on the trend, the intake
    # or step days behind the weekly averages (the weeks: none)
    in_view <- reactive(switch(input$figure %||% "trend",
      trend = flags_in_view(flags, "scale_kg", from = trend_from() %||% min(as.Date(daily$date))),
      intake = flags_in_view(flags, if (identical(input$metric, "steps")) "steps" else "kcal",
                             from = min(as.Date(weekly$week))),
      NULL))

    output$tiles <- renderUI({
      tick <- function(ok) if (is.na(ok)) "" else if (ok) "✓ " else "✕ "
      tile <- function(title, value, note, ok = NA) {
        value_box(
          title = title,
          value = tagList(span(class = if (isTRUE(ok)) "text-success" else if (isFALSE(ok)) "text-danger", tick(ok)), value),
          p(class = "small mb-0", note)
        )
      }
      # Underreported days in the last 7, left out of both intake tiles
      n_out <- st$underreported_7d %||% 0
      left_out <- if (isTRUE(n_out > 0)) sprintf(" (%d underreported day%s left out)", n_out, if (n_out == 1) "" else "s") else ""
      layout_column_wrap(
        width = "150px", fill = FALSE, gap = "0.6rem", class = "mb-3 tiles-compact",
        tile("Trend weight", sprintf("%.1f kg", st$trend_kg), sprintf("On %s (MacroFactor's trend, a model output)", fmt_day(st$date))),
        # The same rate, window and 80% rule as the Scenarios' recent pace
        tile(sprintf("Rate, last %d weeks", st$recent_weeks), sprintf("%+.2f kg/wk", st$rate_recent),
             sprintf("Goal %+.2f a week; met at %+.2f (%d%%)", st$goal_rate, st$goal_rate_met, round(100 * st$adherence)),
             ok = st$rate_recent <= st$goal_rate_met + 1e-9),
        tile("Left to goal", sprintf("%.1f kg", st$left_kg),
             sprintf("From today, pause included: %s at %d%% of the goal pace (Scenarios: on the plan), %s at the full pace",
                     fmt_day(st$eta_met), round(100 * st$adherence), fmt_day(st$eta))),
        # A checkpoint passed: the trend that day, not a projection
        if (isTRUE(st$checkpoint_passed)) {
          tile(sprintf("On %s", fmt_day(st$checkpoint)), sprintf("%.1f kg", st$on_checkpoint),
               "MacroFactor's trend that day")
        } else {
          tile(sprintf("On %s at goal pace", fmt_day(st$checkpoint)), sprintf("%.1f kg", st$on_checkpoint),
               "From today's trend weight")
        },
        tile("Protein, last 7 days", sprintf("%.0f g a day", st$protein_7d),
             paste0(sprintf("Goal: %.0f g", st$protein_goal), left_out),
             ok = st$protein_7d >= st$protein_goal),
        tile("Calories, last 7 days", sprintf("%s kcal a day", format(round(st$kcal_7d), big.mark = ",")),
             paste0(sprintf("Expenditure (MacroFactor estimate): %s kcal", format(round(st$expenditure), big.mark = ",")),
                    left_out)),
        # Met at 80%, as on Home; BJJ counted to today (Strava), lifting to the export's last day
        tile("BJJ a week", sprintf("%.1f", st$bjj_per_week),
             sprintf("Goal %s, met at %s. Last 28 days to %s", st$bjj_goal, format(st$bjj_met_at), fmt_day(st$as_of)),
             ok = st$bjj_per_week >= st$bjj_met_at - 1e-9),
        tile("Lifting a week", sprintf("%.1f", st$lifting_per_week),
             sprintf("Goal %s, met at %s. Last 28 days to %s (the MacroFactor export)", st$lifting_goal,
                     format(st$lifting_met_at), fmt_day(st$lifting_as_of)),
             ok = st$lifting_per_week >= st$lifting_met_at - 1e-9)
      )
    })

    output$plot <- renderPlot({
      pal <- ui_palette()   # this session's look: redrawn when its switch flips
      switch(input$figure,
        trend = plot_weight_trend(daily, goal, from = trend_from(), flags = in_view(), pal = pal),
        weeks = plot_weight_weeks(weekly, pal = pal),
        intake = plot_weight_intake(weekly, input$metric %||% "kcal",
                                    if (identical(input$metric, "protein_g")) st$protein_goal else NULL, pal = pal)
      )
    }, res = 96) %>%
      bindCache(plot_key(input, "plot"))

    output$flags <- renderUI(flag_notes(in_view(), labels))

    output$footer <- renderUI(do.call(read_this, weight_footers[[input$figure %||% "trend"]]))
  })
}

# Vitals module: resting HR, HRV with its band, sleep, breathing rate, SpO2
# and skin temperature, with Fitbit and Garmin as separate series.
# The chart itself is plot_vitals() in R/plot_vitals.R.

vitals_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      open = sidebar_open,   # closed on phones: the figure first
      title = "Vitals",
      radioButtons(
        ns("range"), "Period",
        choices = c("Last 90 days" = "90", "Last year" = "365", "Everything" = "all"),
        selected = "90"
      ),
      checkboxGroupInput(
        ns("metrics"), "Metrics",
        choices = setNames(vitals_panels$metric, vitals_panels$label),
        selected = vitals_panels$metric
      ),
      checkboxInput(ns("points"), "Show nightly values", value = TRUE),
      checkboxInput(ns("homogenised"), "Fitbit on Garmin's scale (homogenised)", value = FALSE)
    ),
    card(
      full_screen = TRUE,
      fill_plot(ns("plot")),
      # Its minimum height follows the number of panel rows (set below)
      uiOutput(ns("plot_min_height"), fill = FALSE),
      uiOutput(ns("flags"), fill = FALSE),
      card_footer(
        class = "small text-muted",
        "Points are nightly values; lines are 7-day means within one device.",
        "HRV band: Garmin's own baseline in the Garmin era; in the Fitbit era a",
        "derived band (mean ± 1 SD of ln RMSSD over the previous 60 nights).",
        "Fitbit skin temperature is a deviation from Fitbit's 30-day baseline",
        "(derived). Devices are never spliced: the dashed line marks the switch.",
        "Ringed: a value the data checks flagged (filled while new, hollow once accepted as real).",
        "Homogenised: the Fitbit era moved by the step estimated at the switch (resting HR, HRV, breathing rate;",
        "Analytics notes each step and its interval), still coloured by device. A model output, not a measurement."
      )
    )
  )
}

vitals_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Read once per session; the build replaces the database, not the app.
    vitals_measured <- query("SELECT * FROM vitals_daily")
    era_steps <- if (db_has_table("vitals_era_steps")) query("SELECT * FROM vitals_era_steps") else NULL
    vitals_moved <- homogenise_vitals_view(vitals_measured, era_steps)
    vitals <- vitals_measured
    switch_date <- vitals_switch_date(vitals)
    last_day <- max(as.Date(vitals$date))
    flags <- if (db_has_table("data_flags")) query("SELECT * FROM data_flags") else NULL
    labels <- query("SELECT variable, label FROM analytics_variables")
    from_day <- reactive(if (input$range == "all") NULL else last_day - as.numeric(input$range) + 1)
    # The flags of the metrics shown, in the period shown
    in_view <- reactive({
      f <- flags_in_view(flags, vitals_check_variable[metrics()], from = from_day())
      if (!isTRUE(input$homogenised)) return(f)
      homogenise_flags_view(f, era_steps, vitals_check_variable, setNames(as.list(vitals_panels$scale), vitals_panels$metric))
    })

    metrics <- reactive({
      validate(need(length(input$metrics) > 0, "Pick at least one metric."))
      input$metrics
    })

    output$plot <- renderPlot({
      pal <- ui_palette()   # this session's look: redrawn when its switch flips
      moved <- isTRUE(input$homogenised)
      plot_vitals(if (moved) vitals_moved else vitals_measured, from = from_day(), switch_date = switch_date,
                  metrics = metrics(), show_points = isTRUE(input$points), flags = in_view(),
                  homogenised = moved, pal = pal)
    }, res = 96) %>%
      bindCache(plot_key(input, "plot"))

    output$flags <- renderUI(flag_notes(in_view(), labels))

    # Fills the card, but never below ~200 px per row of two panels plus
    # room for the legend; past that the card scrolls.
    output$plot_min_height <- renderUI({
      rows <- ceiling(max(length(input$metrics), 1) / 2)
      tags$style(sprintf("#%s { min-height: %dpx !important; }", session$ns("plot"), 60 + 200 * rows))
    })
  })
}

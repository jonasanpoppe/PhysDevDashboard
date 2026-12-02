# Plan: hours per week in the training plan's heart-rate bands (Zone 2,
# sweet spot, above the cap). Chart: plot_plan_bands() in R/plot_riding.R.

plan_controls <- function(id) {
  ns <- NS(id)
  radioButtons(ns("period"), "Period",
               choices = c("Last 6 months" = "6m", "Last year" = "1y", "Everything" = "all"))
}

plan_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    card_header("Time in the plan's heart-rate bands"),
    fill_plot(ns("plot"), min_height = 300),
    read_footer_output(ns("footer"))
  )
}

plan_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    bands <- query("SELECT * FROM strava_plan_bands")
    limits <- query("SELECT * FROM riding_plan_bands")
    last <- max(as.Date(bands$date))
    output$plot <- renderPlot({
      pal <- ui_palette()   # this session's look: redrawn when its switch flips
      from <- switch(input$period %||% "6m", "6m" = last - 182, "1y" = last - 365, all = NULL)
      plot_plan_bands(bands, from, pal = pal)
    }, res = 96) %>%
      bindCache(plot_key(input, "plot"))
    output$footer <- renderUI(read_this(
      "Time in each heart-rate band per week, every ride's seconds summed.",
      sprintf("Zone 2: %s–%s bpm; sweet spot: %s–%s bpm; above the cap: over %s bpm. Judge rides on time in band, not average heart rate.",
              limits$z2_low, limits$z2_high, limits$ss_low, limits$ss_high, limits$cap),
      "The strip under the bars: the week's heart-rate sensor. A wrist sensor matches the chest strap in level but scatters, which moves some zone 2 time into zone 1 (Analytics shows by how much)."))
  })
}

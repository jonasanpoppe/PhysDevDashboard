# Rides: distance against the year's target, month by month, and the best
# rides. Data: strava_rides, riding_targets (R/riding.R); charts:
# R/plot_riding.R. The long rides have their own views (long_rides.R).

rides_controls <- function(id) {
  ns <- NS(id)
  tagList(
    radioButtons(ns("view"), "Show",
                 choices = c("Km so far this year" = "cumulative", "Month by month" = "monthly", "Best rides" = "best")),
    uiOutput(ns("year_filter"))
  )
}

rides_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    conditionalPanel("input.view == 'cumulative' || input.view == 'monthly'", ns = ns,
                     plotOutput(ns("plot"), height = "380px")),
    conditionalPanel("input.view == 'best'", ns = ns, div(class = "table-responsive", uiOutput(ns("best")))),
    read_footer_output(ns("footer"))
  )
}

rides_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rides <- query("SELECT * FROM strava_rides")
    targets <- query("SELECT * FROM riding_targets")
    cumulative <- rides_cumulative(rides)
    years <- sort(unique(rides$year), decreasing = TRUE)

    output$year_filter <- renderUI({
      checkboxGroupInput(ns("years"), "Years", choices = years, selected = head(years, 2), inline = TRUE)
    })
    shown_years <- reactive(as.integer(input$years %||% head(years, 2)))

    output$plot <- renderPlot({
      pal <- ui_palette()   # this session's look: redrawn when its switch flips
      validate(need(length(shown_years()) > 0, "Pick at least one year."))
      if (identical(input$view, "monthly")) plot_rides_monthly(rides, shown_years(), pal = pal)
      else plot_rides_cumulative(cumulative, targets, shown_years(), pal = pal)
    }, res = 96) %>%
      bindCache(plot_key(input, "plot"))

    output$best <- renderUI({
      r <- rides %>% filter(year %in% shown_years())
      row <- function(x) tags$tr(tags$td(format(as.Date(x$date), "%d %b %Y")), tags$td(x$name),
                                 tags$td(class = "text-end", sprintf("%.0f km", x$km)),
                                 tags$td(class = "text-end", sprintf("%.0f m", x$elev_m)),
                                 tags$td(class = "text-end", sprintf("%.1f km/h", x$avg_kmh)))
      table_of <- function(title, d) tagList(
        h6(class = "px-3 pt-3", title),
        tags$table(class = "table table-sm mb-2",
                   tags$thead(tags$tr(tags$th("Date"), tags$th("Ride"), tags$th(class = "text-end", "Distance"),
                                      tags$th(class = "text-end", "Climbing"), tags$th(class = "text-end", "Average"))),
                   tags$tbody(lapply(seq_len(nrow(d)), \(k) row(d[k, ])))))
      tagList(table_of("Longest", r %>% slice_max(km, n = 5)),
              table_of("Most climbing", r %>% slice_max(elev_m, n = 5)))
    })

    output$footer <- renderUI({
      switch(input$view %||% "cumulative",
        cumulative = read_this("Km ridden through each year, moving distance of every Strava ride (all ride types).",
                               "Dashed: an even pace to the year's target from config/goals.yml."),
        monthly = read_this("Km per calendar month, years side by side."),
        best = read_this("The longest rides and the rides with the most climbing in the years picked."))
    })
  })
}

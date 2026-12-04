# Rides: distance against the year's target, month by month, long rides
# (distance and speed over time), and the best rides. Data: strava_rides, riding_targets (R/riding.R); charts:
# R/plot_riding.R.

rides_controls <- function(id) {
  ns <- NS(id)
  tagList(
    radioButtons(ns("view"), "Show",
                 choices = c("Km so far this year" = "cumulative", "Month by month" = "monthly",
                             "Long rides: distance and speed" = "long",
                             "Long rides: speed at the same heart rate" = "efficiency", "Best rides" = "best")),
    uiOutput(ns("year_filter"))
  )
}

rides_ui <- function(id) {
  ns <- NS(id)
  card(
    full_screen = TRUE,
    conditionalPanel("input.view == 'cumulative' || input.view == 'monthly'", ns = ns,
                     plotOutput(ns("plot"), height = "380px")),
    # Two panels: taller, with its table below
    conditionalPanel("input.view == 'long'", ns = ns, plotOutput(ns("long_plot"), height = "560px"),
                     uiOutput(ns("long_table"))),
    conditionalPanel("input.view == 'efficiency'", ns = ns, uiOutput(ns("eff_headline")),
                     plotOutput(ns("eff_plot"), height = "420px")),
    conditionalPanel("input.view == 'best'", ns = ns, div(class = "table-responsive", uiOutput(ns("best")))),
    read_footer_output(ns("footer"))
  )
}

# A long ride: this far or more (km)
long_ride_km <- 50

rides_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rides <- query("SELECT * FROM strava_rides")
    # Long rides at the same heart rate (R/riding.R): an older database has none
    long_hr <- if (db_has_table("strava_long_rides")) query("SELECT * FROM strava_long_rides") else NULL
    long_terms <- if (db_has_table("strava_long_ride_terms")) query("SELECT * FROM strava_long_ride_terms") else NULL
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

    output$long_plot <- renderPlot({
      validate(need(length(shown_years()) > 0, "Pick at least one year."))
      plot_rides_long(rides, shown_years(), min_km = long_ride_km, pal = ui_palette())
    }, res = 96) %>%
      bindCache(plot_key(input, "long_plot"))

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

    output$eff_plot <- renderPlot({
      validate(need(!is.null(long_hr) && nrow(long_hr) > 0, "No long rides with a chest-strap heart rate yet: run just build."),
               need(any(long_hr$year %in% shown_years()), "No long rides with a chest-strap heart rate in the years picked."))
      plot_rides_efficiency(long_hr, shown_years(), pal = ui_palette())
    }, res = 96) %>%
      bindCache(plot_key(input, "eff_plot"))

    # Above it: the last year against the one before at the same heart rate,
    # climbing and distance (the model's year term, with its interval)
    output$eff_headline <- renderUI({
      req(!is.null(long_terms), nrow(long_hr) > 0)
      ys <- sort(unique(long_hr$year))
      if (length(ys) < 2) return(NULL)
      a <- ys[length(ys) - 1]; b <- ys[length(ys)]
      tb <- long_terms[long_terms$term == paste0("season", b), ]
      ta <- long_terms[long_terms$term == paste0("season", a), ]
      if (!nrow(tb)) return(NULL)
      base <- if (nrow(ta)) ta else tibble(estimate = 0, ci_low = 0, ci_high = 0)
      diff <- tb$estimate - base$estimate
      p(class = "px-3 pt-3 mb-0",
        sprintf("At the same heart rate, climbing and distance, %d against %d: %+.1f km/h%s.", b, a, diff,
                if (nrow(ta)) "" else sprintf(" (95%% interval %+.1f to %+.1f)", tb$ci_low, tb$ci_high)),
        if (!nrow(ta) && tb$ci_low < 0 && tb$ci_high > 0)
          span(class = "text-muted", "The interval includes zero: no clear change."))
    })

    # Under the long rides: per year the count, the longest and the median
    # speed and climbing of the rides of long_ride_km or more
    output$long_table <- renderUI({
      r <- rides %>% filter(year %in% shown_years())
      t <- r %>%
        summarise(.by = year, n_long = sum(km >= long_ride_km), n_90 = sum(km >= 90), longest = max(km),
                  kmh = if (any(km >= long_ride_km)) stats::median(avg_kmh[km >= long_ride_km]) else NA_real_,
                  m_per_km = if (any(km >= long_ride_km)) stats::median((elev_m / km)[km >= long_ride_km]) else NA_real_) %>%
        arrange(desc(year))
      f1 <- function(x) ifelse(is.na(x), "–", sprintf("%.1f", x))
      div(class = "table-responsive", tags$table(
        class = "table table-sm small mb-0",
        tags$thead(tags$tr(tags$th("Year"), tags$th(class = "text-end", sprintf("Rides of %g km+", long_ride_km)),
                           tags$th(class = "text-end", "Of 90 km+"), tags$th(class = "text-end", "Longest, km"),
                           tags$th(class = "text-end", "Median km/h"), tags$th(class = "text-end", "Median climbing, m per km"))),
        tags$tbody(lapply(seq_len(nrow(t)), function(i) tags$tr(
          tags$td(t$year[i]), tags$td(class = "text-end", t$n_long[i]), tags$td(class = "text-end", t$n_90[i]),
          tags$td(class = "text-end", sprintf("%.0f", t$longest[i])), tags$td(class = "text-end", f1(t$kmh[i])),
          tags$td(class = "text-end", f1(t$m_per_km[i])))))))
    })

    output$footer <- renderUI({
      switch(input$view %||% "cumulative",
        cumulative = read_this("Km ridden through each year, moving distance of every Strava ride (all ride types).",
                               "Dashed: an even pace to the year's target from config/goals.yml."),
        monthly = read_this("Km per calendar month, years side by side."),
        long = read_this(sprintf("Endurance over time: how long the rides are, and how fast the rides of %g km or more go.", long_ride_km),
                         "Above: every ride's moving distance (faint) and the longest ride of each month (joined; a month without a ride breaks the line); dashed, the long-ride line.",
                         sprintf("Below: each ride of %g km or more, its average moving speed (larger: longer), and each year's median across them. The table: per year how many long rides, the longest, and the median speed and climbing.", long_ride_km),
                         "Speed is not power: wind, climbing (metres per km in the table), the bike and stops all move it. Compare years on the same bike, and long rides with similar climbing."),
        efficiency = {
          hr <- long_terms[long_terms$term == "avg_hr", ]
          read_this(sprintf("Long rides at the same heart rate: more speed per heartbeat sits higher; a line that rises to the right holds up on longer or hillier rides."),
                    sprintf("Each ride of %g km or more with a chest-strap heart rate (wrist rides left out: the sensors read differently), its average speed moved to %s bpm with the slope fitted across them (%s km/h per bpm).",
                            long_ride_km, if (!is.null(long_hr) && nrow(long_hr)) long_hr$ref_hr[1] else "–",
                            if (nrow(hr %||% data.frame())) sprintf("%+.2f", hr$estimate) else "–"),
                    "Left, against the distance; right, against the total climbing of the ride. The lines: a straight-line fit per year (with five rides or more), with its band. The headline: the year's term in a model of speed on heart rate, climbing per km, log distance and year (per km: steepness is what slows a ride, and the distance is already in the model).",
                    "Speed is not power: wind, stops, the road and the bike move it; average heart rate drifts with heat and fatigue. Read it as a trend over many rides.")
        },
        best = read_this("The longest rides and the rides with the most climbing in the years picked."))
    })
  })
}

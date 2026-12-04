# Rides: distance against the year's target, month by month, long rides
# (distance and speed over time, at the same heart rate, their decoupling
# and flat speed), and the best rides. Data: strava_rides, riding_targets
# (R/riding.R), strava_decoupling* (R/decoupling.R); charts: R/plot_riding.R.

rides_controls <- function(id) {
  ns <- NS(id)
  tagList(
    radioButtons(ns("view"), "Show",
                 choices = c("Km so far this year" = "cumulative", "Month by month" = "monthly",
                             "Long rides: distance and speed" = "long",
                             "Long rides: speed at the same heart rate" = "efficiency",
                             "Long rides: decoupling" = "decoupling",
                             "Long rides: flat speed at the same heart rate" = "flat",
                             "Decoupling: the wind fraction" = "wind",
                             "Decoupling: heat and wet roads" = "checks", "Best rides" = "best")),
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
    conditionalPanel("input.view == 'decoupling'", ns = ns, plotOutput(ns("dec_plot"), height = "560px"),
                     uiOutput(ns("dec_left_out"))),
    conditionalPanel("input.view == 'flat'", ns = ns, plotOutput(ns("flat_plot"), height = "400px")),
    conditionalPanel("input.view == 'wind'", ns = ns, plotOutput(ns("wind_plot"), height = "340px")),
    conditionalPanel("input.view == 'checks'", ns = ns, uiOutput(ns("checks_headline")),
                     plotOutput(ns("checks_plot"), height = "400px")),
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
    # Decoupling and flat speed (R/decoupling.R): an older database has none
    dec_tbl <- function(t) if (db_has_table(t)) query(paste("SELECT * FROM", t)) else NULL
    dec <- dec_tbl("strava_decoupling"); dec_seasons <- dec_tbl("strava_decoupling_seasons")
    dec_fractions <- dec_tbl("strava_decoupling_fractions"); dec_checks <- dec_tbl("strava_decoupling_checks")
    dec_used <- function() validate(need(!is.null(dec) && any(dec$used), "No long rides with weather yet: run just fetch-weather, then just build."))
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

    output$dec_plot <- renderPlot({
      dec_used()
      validate(need(any(dec$used & dec$year %in% shown_years()), "No long rides with weather in the years picked."))
      plot_decoupling(dec, dec_seasons, shown_years(), pal = ui_palette())
    }, res = 96) %>%
      bindCache(plot_key(input, "dec_plot"))

    output$flat_plot <- renderPlot({
      dec_used()
      validate(need(any(dec$used & dec$year %in% shown_years() & is.finite(dec$flat_kmh_at_ref)),
                    "No long rides with enough flat stretches in the years picked."))
      plot_flat_speed(dec, dec_seasons, shown_years(), pal = ui_palette())
    }, res = 96) %>%
      bindCache(plot_key(input, "flat_plot"))

    output$wind_plot <- renderPlot({
      dec_used()
      plot_wind_fraction(dec_fractions, dec, pal = ui_palette())
    }, res = 96) %>%
      bindCache(plot_key(input, "wind_plot"))

    output$checks_plot <- renderPlot({
      dec_used()
      plot_decoupling_checks(dec, pal = ui_palette())
    }, res = 96) %>%
      bindCache(plot_key(input, "checks_plot"))

    # Under the decoupling: the long rides left out, and why (the data check)
    output$dec_left_out <- renderUI({
      req(!is.null(dec))
      out <- dec %>% filter(!used, year %in% shown_years()) %>% count(reason)
      if (!nrow(out)) return(NULL)
      p(class = "px-3 small text-muted mb-0",
        "Left out: ", paste(sprintf("%d (%s)", out$n, out$reason), collapse = "; "), ".")
    })

    # Above the checks: each check's slope, interval and p
    output$checks_headline <- renderUI({
      req(!is.null(dec_checks), nrow(dec_checks) > 0)
      c <- dec_checks %>% filter(is.finite(estimate))
      if (!nrow(c)) return(NULL)
      p(class = "px-3 pt-3 mb-0",
        paste(sprintf("%+.1f %s (95%% %+.1f to %+.1f, p = %.2f)", c$estimate, c$label, c$ci_low, c$ci_high, c$p),
              collapse = "; "), ".",
        if (all(c$ci_low < 0 & c$ci_high > 0)) span(class = "text-muted", " Each interval includes zero: no clear effect yet."))
    })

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
        decoupling = read_this(
          "Aerobic decoupling: does a long ride cost more heartbeats per watt in its second half? Under 5% (shaded) is the usual mark of a solid aerobic base.",
          sprintf("Per long ride (%g km or more, chest strap, one bike: decoupling.bike_ids in athlete.yml): estimated power per heartbeat in the first half of the moving time against the second, after a %g-minute warm-up. Each season's line: the median of its rides, with its 95%% interval (bootstrap).",
                  long_ride_km, 10),
          sprintf("Estimated power, not measured (no power meter): from speed, gradient, your weight and the bike, as the climb power model, plus the wind. Above, in still air: a ride out into the wind and home with it reads as decoupled. Below, with the wind along your heading (%s of the wind at 10 m; Decoupling: the wind fraction) and the air density of the hour.",
                  if (!is.null(dec) && nrow(dec)) dec$wind_fraction[1] else "–"),
          "Weather data by Open-Meteo.com (a model, about 10 km grid): shelter, gusts and drafting in a group are not in it."),
        flat = read_this(
          sprintf("Speed on the flat at %s bpm: the same heart rate, more speed is better. Speed, not power: no model, but wind and drafting move it.",
                  if (!is.null(dec) && nrow(dec)) dec$ref_hr[1] else "–"),
          "Per long ride: flat stretches (under 1.5% for the last 30 s, above 15 km/h, after the warm-up), speed against heart rate 20 s later (it lags the effort), in 2-minute blocks; a straight line per ride, read at the reference heart rate of the long rides (Long rides: speed at the same heart rate). Each season's line: the median, with its 95% interval.",
          "Only the bike in decoupling.bike_ids: another bike (heavier, other tyres) rides slower at the same heart rate."),
        wind = read_this(
          "How much of the wind at 10 m you feel on the bike: the fraction that leaves no link between a ride's decoupling and the headwind difference between its halves, and the least spread between rides.",
          "Per fraction: left, the correlation of the rides' decoupling with how much more headwind the second half had; right, the spread (SD) of their decoupling. The line: the fraction set in athlete.yml (decoupling.wind_fraction). If it drifts from where both curves agree, set it there.",
          "Below the textbook 0.6 for open country: hedges, buildings and trees shelter you, and the model's wind runs a little strong. Fitted on these same rides: check it again on next season's."),
        checks = read_this(
          "Does heat, or a wet road, make a ride read more decoupled? Air density is already in the power; this is your body's side.",
          "Left: decoupling against the ride's mean temperature; right: against how much warmer the second half was. A straight line each, with its band; triangles: wet roads (1 mm of rain or more from 3 hours before the start to its end). The headline: each slope with its 95% interval and p.",
          "Weather data by Open-Meteo.com. A slope whose interval includes zero is not a correction yet: more rides may make it one."),
        best = read_this("The longest rides and the rides with the most climbing in the years picked."))
    })
  })
}

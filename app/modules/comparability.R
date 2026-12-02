# Comparability (Analytics › Comparability; R/comparability.R): every series
# that crosses a device, sensor, model or exercise switch, and whether its
# values on either side can be compared: homogenised (with the step),
# comparable as measured (no step found) or not comparable (the reason).
# In the sidebar: the timeline (every series' eras over time, coloured by
# status; R/plot_comparability.R), the table with the reasons, or the
# evidence for heart-rate sensors: the wrist against the chest strap
# (R/wrist_calibration.R). Data: comparability, comparability_eras,
# hr_wrist_*.

comparability_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      open = sidebar_open,
      title = "Comparability",
      selectInput(ns("view"), "Show", choices = c("Timeline: the eras of every series" = "timeline",
                                                  "Table: the reasons" = "table",
                                                  "Heart rate: the wrist against the chest strap" = "wrist"))
    ),
    card(
      full_screen = TRUE,
      card_body(
        conditionalPanel(sprintf("input['%s'] == 'timeline'", ns("view")),
                         plotOutput(ns("timeline"), height = "auto")),
        conditionalPanel(sprintf("input['%s'] == 'table'", ns("view")), uiOutput(ns("table"))),
        conditionalPanel(sprintf("input['%s'] == 'wrist'", ns("view")), uiOutput(ns("wrist")))
      ),
      read_footer(
        "Every series whose values come from more than one device, heart-rate sensor, run of a model or exercise, and whether its sides compare.",
        "Timeline: a row per series, a bar per era over the time it covers, coloured by the series' status; a tick where a new era begins, a gap where there is no data. The table gives the reason for each.",
        "Homogenised: a step (or ratio) estimated at the switch puts both sides on one scale, as a derived series beside the measured one, a model output with its interval.",
        "Comparable as measured: checked, and the step's interval spans zero. Not comparable: shown as measured, coloured by era, with the reason.",
        "The build stops when a series crosses a switch without a status here."
      )
    )
  )
}

comparability_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tab <- if (db_has_table("comparability")) query("SELECT * FROM comparability") else NULL
    zone <- if (db_has_table("hr_wrist_zone_check")) query("SELECT * FROM hr_wrist_zone_check") else NULL
    level <- if (db_has_table("hr_wrist_by_level")) query("SELECT * FROM hr_wrist_by_level") else NULL
    cal <- if (db_has_table("hr_wrist_calibration")) query("SELECT * FROM hr_wrist_calibration") else NULL
    spans <- if (db_has_table("comparability_eras")) query("SELECT * FROM comparability_eras") else NULL

    output$timeline <- renderPlot({
      validate(need(!is.null(tab) && nrow(tab) > 0, "No series crosses a switch."),
               need(!is.null(spans) && nrow(spans) > 0, "No era spans in this database yet: run just build."))
      plot_comparability_timeline(tab, spans, pal = ui_palette())
    }, res = 96, height = function() 110 + 34 * max(1, nrow(tab %||% data.frame())) + 14 * length(unique(tab$group)))

    output$table <- renderUI({
      validate(need(!is.null(tab) && nrow(tab) > 0, "No series crosses a switch."))
      # Series colours of the palette (the same in both looks), white text
      badge <- c("homogenised" = physdev$accent, "comparable as measured" = physdev$cat[[3]],
                 "not comparable" = physdev$div_low)
      groups <- split(tab, factor(tab$status, levels = names(badge)))
      tagList(lapply(names(groups), function(st) {
        g <- groups[[st]]
        if (!nrow(g)) return(NULL)
        tagList(
          h6(class = "pt-2", span(class = "badge", style = sprintf("background: %s; color: #FFFFFF;",
                                                           badge[[st]]), st),
             sprintf(" %d series", nrow(g))),
          div(class = "table-responsive", tags$table(class = "table table-sm mb-3",
            tags$thead(tags$tr(tags$th("Series"), tags$th("Eras"), tags$th("Why"), tags$th("Where to look"))),
            tags$tbody(lapply(seq_len(nrow(g)), \(i) tags$tr(
              tags$td(tags$strong(g$label[i])), tags$td(class = "small", g$eras[i]),
              tags$td(class = "small", g$detail[i]),
              tags$td(class = "small text-muted", if (is.na(g$evidence[i])) "" else g$evidence[i])))))))
      }))
    })

    # The wrist against the strap: time per zone from the same minutes
    output$wrist <- renderUI({
      validate(need(!is.null(zone) && nrow(zone) > 0 && !is.null(cal) && !is.na(cal$offset),
                    "No chest-strap rides to calibrate the wrist on."))
      pct <- function(x) if (is.na(x)) "" else sprintf("%.1f%%", 100 * x)
      num <- function(x) sub("^-", "−", format(round(x, 1), nsmall = 1))
      tagList(
        h6(class = "pt-3", "Heart rate: the wrist against the chest strap"),
        p(class = "small text-muted", sprintf(paste(
          "The watch's all-day readings during %d strap rides (%s to %s, %d readings), each against the strap's mean",
          "over the %d s before it. Offset (wrist − strap): %s bpm, 95%% interval %s to %s (rides resampled); the mean",
          "%s bpm, pulled down by moments the wrist loses contact."),
          cal$n_rides, format(as.Date(cal$first_ride), "%b %Y"), format(as.Date(cal$last_ride), "%b %Y"),
          cal$n_readings, as.integer(cal$strap_window_s), num(cal$offset), num(cal$offset_low),
          num(cal$offset_high), num(cal$mean_offset))),
        div(class = "table-responsive", tags$table(class = "table table-sm mb-2",
          tags$thead(tags$tr(tags$th("Zone"), tags$th(class = "text-end", "Chest strap"),
                             tags$th(class = "text-end", "Wrist as read"),
                             tags$th(class = "text-end", "Wrist moved by the offset"))),
          tags$tbody(lapply(seq_len(nrow(zone)), \(i) tags$tr(
            tags$td(zone$zone[i]), tags$td(class = "text-end", pct(zone$strap[i])),
            tags$td(class = "text-end", pct(zone$wrist[i])), tags$td(class = "text-end", pct(zone$wrist_moved[i]))))))),
        if (!is.null(level) && nrow(level)) p(class = "small text-muted", "By the strap's level, wrist − strap: ",
          paste0(paste(sprintf("%s bpm: %s (%d)", level$level, num(level$median_diff), level$n), collapse = "; "), "."))
      )
    })
  })
}

# Data checks (Analytics > Data checks; R/data_flags.R): every checked
# series in context, one at a time: its values, the band of normal values
# around them, and the flagged days marked. Pick a flag (in the sidebar, or
# a day in the table) to zoom in on the weeks around it. Nothing is dropped
# or edited. Accept a flag as real (with a note) or undo that: the app writes
# config/data_flags_reviewed.csv, never the database; the page shows the
# review at once, the next build counts it. Data: data_check_series,
# data_flags, analytics_variables; chart: R/plot_data_checks.R.

checks_zoom_days <- 45   # a flag's window: this many days either side

# The reviews file (PDD_REVIEWS points elsewhere, for the tests).
# PDD_REVIEWS = "session" (the demo): each visit reviews in a copy of its
# own, started from the database's reviews and gone when the visit ends.
checks_reviews_path <- function() {
  Sys.getenv("PDD_REVIEWS", file.path(project_root, "config", "data_flags_reviewed.csv"))
}
checks_per_visit <- function() identical(checks_reviews_path(), "session")

checks_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      open = sidebar_open,
      title = "Data checks",
      selectInput(ns("series"), "Series", choices = NULL),
      selectInput(ns("flag"), "Flag", choices = NULL),
      # A second series below, on the same dates: does a flag share its day?
      selectInput(ns("other"), "Compare with", choices = NULL),
      checkboxInput(ns("show_reviewed"), "Also the reviewed ones", FALSE)
    ),
    card(
      full_screen = TRUE,
      card_body(
        uiOutput(ns("summary")),
        plotOutput(ns("plot"), height = "auto"),   # a fixed height (renderPlot): the table stays in view
        uiOutput(ns("table"))
      ),
      read_footer_output(ns("footer"))
    )
  )
}

checks_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ready <- db_has_table("data_check_series") && db_has_table("data_flags")
    scored <- if (ready) query("SELECT * FROM data_check_series") %>% mutate(date = as.Date(date)) else NULL
    flags_built <- if (ready) query("SELECT * FROM data_flags ORDER BY date DESC") %>% mutate(date = as.Date(date)) else NULL
    # The reviews: the file as it is now (the build's may be older); a review
    # here changes it, and the flags follow
    reviews_file <- if (checks_per_visit()) {
      f <- tempfile("reviews-", fileext = ".csv")
      if (ready) write_reviewed_flags(flags_built %>% filter(reviewed) %>% select(date, variable, era, note), f)
      session$onSessionEnded(\() unlink(f))
      f
    } else checks_reviews_path()
    reviews <- reactiveVal(read_reviewed_flags(reviews_file))
    flags_now <- reactive({
      req(ready)
      flags_built %>%
        select(-any_of(c("reviewed", "note"))) %>%
        left_join(reviews() %>% mutate(reviewed = TRUE), by = c("date", "variable", "era")) %>%
        mutate(reviewed = coalesce(reviewed, FALSE))
    })
    vars <- query("SELECT variable, label, unit FROM analytics_variables")

    # Each checked series (variable and era) and its label; those with the
    # most flags first
    series <- if (ready) {
      eras <- scored %>% distinct(variable, era) %>% add_count(variable, name = "n_eras")
      eras %>%
        left_join(vars, by = "variable") %>%
        left_join(flags_built %>% summarise(n = n(), .by = c(variable, era)), by = c("variable", "era")) %>%
        mutate(n = coalesce(n, 0L), label = coalesce(label, variable),
               name = if_else(n_eras > 1, paste0(label, " · ", era), label),
               key = paste0(variable, "@", era)) %>%
        arrange(desc(n), name)
    }
    series_of <- function(key) series[series$key == key, ]

    # Any daily series to compare with (checked ones bring their band and
    # flags); the checked one itself left out
    daily <- query("SELECT date, variable, era, value FROM analytics_daily") %>% mutate(date = as.Date(date))
    others <- daily %>% distinct(variable, era) %>% add_count(variable, name = "n_eras") %>%
      left_join(vars, by = "variable") %>%
      mutate(label = coalesce(label, variable),
             name = if_else(n_eras > 1, paste0(label, " · ", era), label),
             key = paste0(variable, "@", era)) %>%
      arrange(name)
    observe({
      req(ready, input$series)
      o <- others[others$key != input$series, ]
      keep <- isolate(input$other)
      updateSelectInput(session, "other", choices = c("Nothing" = "", setNames(o$key, o$name)),
                        selected = if (!is.null(keep) && keep %in% o$key) keep else "")
    })
    panel_name <- function(name, unit) if (!is.na(unit) && nzchar(unit)) paste0(name, ", ", unit) else name

    observe({
      req(ready)
      f <- flags_now()
      if (!isTRUE(input$show_reviewed)) f <- filter(f, !reviewed)
      shown <- vapply(series$key, \(k) sum(paste0(f$variable, "@", f$era) == k), 0L)
      lab <- paste0(series$name, ifelse(shown > 0, sprintf(" (%d)", shown), ""))
      keep <- isolate(input$series)
      updateSelectInput(session, "series", choices = setNames(series$key, lab),
                        selected = if (!is.null(keep) && keep %in% series$key) keep else series$key[1])
    })

    # The series' flags shown (new, or new and reviewed)
    shown_flags <- reactive({
      req(ready, input$series)
      s <- series_of(input$series)
      f <- flags_now() %>% filter(variable == s$variable, era == s$era)
      if (isTRUE(input$show_reviewed)) f else filter(f, !reviewed)
    })

    observe({
      f <- shown_flags()
      days <- format(f$date)
      keep <- isolate(input$flag)
      updateSelectInput(session, "flag",
                        choices = c("The whole series" = "", setNames(days, paste0(fmt_day(f$date),
                                                                                 ifelse(f$reviewed, " ✓", "")))),
                        selected = if (!is.null(keep) && keep %in% days) keep else "")
    })
    # A day clicked in the table
    observeEvent(input$pick, updateSelectInput(session, "flag", selected = input$pick))

    # Accept a flag as real: a note first (in a dialog), then the line in the
    # reviews file. Undo: the line removed. The key: date|variable|era.
    flag_of <- function(key) {
      k <- strsplit(key, "|", fixed = TRUE)[[1]]
      flags_now() %>% filter(date == as.Date(k[1]), variable == k[2], era == k[3])
    }
    pending <- reactiveVal(NULL)
    observeEvent(input$accept, {
      f <- flag_of(input$accept)
      req(nrow(f) == 1)
      pending(f)
      showModal(modalDialog(
        title = paste("Accept as real:", fmt_day(f$date)),
        p(f$detail),
        textInput(session$ns("note"), "Note (optional)", placeholder = "e.g. ill that week, new scale"),
        p(class = "small text-muted", if (checks_per_visit()) "Demo: kept for this visit only." else
          "Written to config/data_flags_reviewed.csv; the next build counts it."),
        footer = tagList(modalButton("Cancel"), actionButton(session$ns("confirm"), "Accept as real")),
        easyClose = TRUE))
    })
    observeEvent(input$confirm, {
      f <- pending(); req(!is.null(f))
      reviews(add_reviewed_flag(reviews_file, f$date, f$variable, f$era, input$note))
      pending(NULL)
      removeModal()
    })
    observeEvent(input$undo, {
      f <- flag_of(input$undo)
      req(nrow(f) == 1)
      reviews(remove_reviewed_flag(reviews_file, f$date, f$variable, f$era))
    })

    output$summary <- renderUI({
      if (!ready) return(div(class = "p-3 text-muted", "No data checks in this database yet: run just build."))
      flags <- flags_now()
      p(class = "px-1 mb-1", sprintf(
        "%d new, %d reviewed, across %d series. A flag is a value far from the days around it: a sensor slip or a real change; nothing is dropped.",
        sum(!flags$reviewed), sum(flags$reviewed), nrow(series)))
    })

    compared <- reactive(nzchar(input$other %||% "") && input$other %in% others$key)
    output$plot <- renderPlot({
      req(ready, input$series)
      pal <- ui_palette()
      s <- series_of(input$series)
      focus <- if (nzchar(input$flag %||% "")) as.Date(input$flag)
      other <- other_flags <- labels <- NULL
      if (compared()) {
        o <- others[others$key == input$other, ]
        checked <- o$key %in% series$key
        other <- if (checked) filter(scored, variable == o$variable, era == o$era) else
          filter(daily, variable == o$variable, era == o$era)
        other_flags <- if (checked) {
          f <- flags_now() %>% filter(variable == o$variable, era == o$era)
          if (isTRUE(input$show_reviewed)) f else filter(f, !reviewed)
        }
        labels <- c(panel_name(s$name, s$unit), panel_name(o$name, o$unit))
      }
      plot_data_check(scored %>% filter(variable == s$variable, era == s$era), shown_flags(),
                      ylab = panel_name(s$name, s$unit),
                      from = if (!is.null(focus)) focus - checks_zoom_days,
                      to = if (!is.null(focus)) focus + checks_zoom_days, focus = focus,
                      other = other, other_flags = other_flags, labels = labels, pal = pal)
    }, res = 96, height = function() if (compared()) 600 else 380)

    output$table <- renderUI({
      f <- shown_flags()
      if (nrow(f) == 0) return(p(class = "px-1 text-muted", "No flags in this series."))
      event <- function(input_id, value, label, cls) {
        tags$a(href = "#", class = cls, label,
               onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;",
                                 session$ns(input_id), value))
      }
      div(class = "table-responsive", tags$table(class = "table table-sm mt-2",
        tags$thead(tags$tr(tags$th("Day"), tags$th("Why"), tags$th("Reviewed"))),
        tags$tbody(lapply(seq_len(nrow(f)), function(i) {
          r <- f[i, ]
          key <- paste(format(r$date), r$variable, r$era, sep = "|")
          tags$tr(tags$td(event("pick", format(r$date), fmt_day(r$date), "")),
                  tags$td(r$detail),
                  tags$td(if (isTRUE(r$reviewed)) {
                    tagList(paste0("\u2713 ", coalesce(r$note, "")), " ", event("undo", key, "Undo", "small"))
                  } else event("accept", key, "Accept as real", "btn btn-sm btn-outline-secondary py-0")))
        }))))
    })

    output$footer <- renderUI(read_this(
      tagList(if (checks_per_visit()) "Demo: try accepting a flag; your reviews last for this visit only. ",
              "Each checked series with its band of normal values; a value outside the band is flagged."),
      "Checked: sensor readings (scale weight, resting HR, HRV, breathing rate, SpO2, skin temperature), each device era on its own; calories eaten; steps and sleep, for days the device wasn't worn.",
      "The band: the median of the days around each day (dashed), ± the threshold in robust SDs (their spread, outliers resisted); a value outside it is flagged.",
      "No band where too few days are around. Pick a flag, or click its day, to see the weeks around it.",
      "Compare with: a second series below, on the same dates; a faint rule marks every flagged day in both.",
      "Accept a flag as real here, or in config/data_flags_reviewed.csv (date, variable, era, note): the page shows it at once, the next build counts it. How sensitive the check is: data_checks in config/app.yml.",
      "Calories eaten: a day logged at under half the typical intake of the days around it (dotted line) is flagged as underreported, 0 kcal as nothing logged; the Weight page leaves them out of its averages, unless accepted as real (from the next build).",
      "Steps and sleep: a day under 1,000 steps, or a night under 2 h, says the device was off, not that you sat still (dotted line; floors in data_checks: not_worn); the Weight page's weekly steps leave those days out."))
  })
}

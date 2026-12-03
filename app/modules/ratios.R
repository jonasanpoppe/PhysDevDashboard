# Variant ratios (Analytics › Variant ratios; R/lift_ratios.R): each lift
# variant against its parent lift, measured from your sessions, beside the
# ratio set in goals.yml. One lift group at a time (config/lifts.csv),
# chosen in the sidebar: its figure and its table. Every other lift of the
# group is measured too, even one not in goals.yml (no ratio set: the
# forecast and Analytics don't use it). Data: strength_variant_ratios,
# strength_ratio_pairs; chart: plot_strength_ratios (R/plot_strength.R).

ratios_ui <- function(id) {
  ns <- NS(id)
  layout_sidebar(
    sidebar = sidebar(
      open = sidebar_open,
      title = "Variant ratios",
      uiOutput(ns("group_select"))
    ),
    card(
      full_screen = TRUE,
      card_body(
        plotOutput(ns("plot"), height = "auto"),
        uiOutput(ns("table"))
      ),
      read_footer_output(ns("footer"))
    )
  )
}

ratios_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # An older database has none
    ratios <- if (db_has_table("strength_variant_ratios")) query("SELECT * FROM strength_variant_ratios") else NULL
    pairs <- if (db_has_table("strength_ratio_pairs")) query("SELECT * FROM strength_ratio_pairs") else NULL
    if (!is.null(ratios) && !"group" %in% names(ratios)) ratios$group <- ratios$lift   # built before the groups
    groups <- unique(ratios$group)

    output$group_select <- renderUI(selectInput(ns("group"), "Lift group", choices = groups))
    rows <- reactive({
      validate(need(length(groups) > 0, "No variants: none in goals.yml (strength_forecast.variants) or lifts.csv."))
      g <- if (isTRUE(input$group %in% groups)) input$group else groups[1]
      ratios[ratios$group == g, ]
    })

    output$plot <- renderPlot({
      r <- rows()
      validate(need(any(r$n_pairs > 0) || any(!is.na(r$configured)),
                    "No variant of this group has a session within the window of its main lift yet."))
      plot_strength_ratios(r, pairs, pal = ui_palette())
    }, res = 96, height = function() 120 + 64 * max(1, nrow(rows())))

    output$table <- renderUI(ratio_table(rows()))

    output$footer <- renderUI(read_this(
      "Each variant of the group against its main lift, measured from your sessions, beside the ratio set in goals.yml.",
      sprintf("Each variant's session best against its parent lift's session nearest in time, at most %d days apart (a pair); the dot is the median of the pairs, the line its 95%% interval (bootstrap), hollow while there are fewer than %d pairs. The tick is the ratio set in goals.yml (dashed: a placeholder, not used yet); it is the one the forecast, Scenarios and Analytics use.",
              ratios$window_days[1] %||% 14L, ratios$min_pairs[1] %||% 8L),
      "Every other lift of the group in lifts.csv is measured too. Without a ratio in goals.yml (strength_forecast.variants) it has no tick and the model leaves it out; the command in the table adds it.",
      "A ratio also reflects which lift was the priority then, and the rep range (variants at higher reps read a few percent low). The build never changes goals.yml: to set a ratio, run the command in the table (it logs the change with your reason), then just build."))
  })
}

# Under the figure: each variant's numbers, and the command that sets a
# measured ratio in goals.yml (python/goals_update.py, logged): ratio-set
# for a variant there, ratio-add for one only measured.
ratio_table <- function(ratios) {
  if (is.null(ratios) || nrow(ratios) == 0) return(NULL)
  f2 <- function(x) ifelse(is.na(x), "–", sprintf("%.2f", x))
  rows <- lapply(seq_len(nrow(ratios)), function(i) {
    r <- ratios[i, ]
    in_model <- !is.na(r$configured)
    already <- in_model && !isTRUE(r$placeholder) && isTRUE(round(r$measured, 2) == round(r$configured, 2))
    cmd <- if (already) NULL else if (isTRUE(r$enough) && in_model) {
      tags$code(sprintf('just ratio-set "%s" %.2f "measured, %d pairs"', r$variant, r$measured, r$n_pairs))
    } else if (isTRUE(r$enough)) {
      tags$code(sprintf('just ratio-add "%s" %s %.2f "measured, %d pairs"', r$variant, r$lift, r$measured, r$n_pairs))
    }
    tags$tr(tags$td(r$variant), tags$td(r$parent),
            tags$td(if (in_model) paste0(f2(r$configured), if (isTRUE(r$placeholder)) " (placeholder)" else "")
                    else "– (not in goals.yml)"),
            tags$td(if (r$n_pairs == 0) "–" else if (is.na(r$low)) f2(r$measured)
                    else sprintf("%s (%s–%s)", f2(r$measured), f2(r$low), f2(r$high))),
            tags$td(if (isTRUE(r$recent_n > 0)) sprintf("%s (%d)", f2(r$recent), as.integer(r$recent_n)) else "–"),
            tags$td(r$n_pairs), tags$td(if (r$n_pairs == 0) "no pairs" else r$status), tags$td(cmd))
  })
  tags$div(class = "table-responsive", tags$table(
    class = "table table-sm small mb-0",
    tags$thead(tags$tr(tags$th("Variant"), tags$th("Of"), tags$th("Set"), tags$th("Measured (95%)"),
                       tags$th("Last year (pairs)"), tags$th("Pairs"), tags$th("Status"), tags$th("To set it"))),
    tags$tbody(rows)))
}

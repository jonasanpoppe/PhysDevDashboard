# Engine: everything on the bike. A pill per group (Climbs, Fitness,
# Riding, Long rides); in each, one view at a time from the group's dropdown
# in its sidebar. Each view is its own module (app/modules/<view>.R):
# <view>_ui is the chart, <view>_controls its options, shown under the
# dropdown. The dropdown switches both (bslib navset_hidden).
#
# Inputs: engine-group (the pill) and engine-view_<group> (its dropdown), so
# a link can open any view: inputs = list(group = "riding", view_riding = "rides").

engine_groups <- list(
  # Climbs first, Power by duration first in it: the view Engine opens on
  climbs = list(label = "Climbs", icon = "⛰️",
                views = c("Power by duration" = "power", "Climb record" = "climbs", "Benchmark" = "benchmark")),
  fitness = list(label = "Fitness", icon = "\U0001F493",
                 views = c("Watts at the same heart rate" = "fitness", "Training load" = "load")),
  riding = list(label = "Riding", icon = "\U0001F6B4",
                views = c("Year plan" = "year_plan", "Distance and best rides" = "rides",
                          "Plan: time in heart-rate bands" = "plan")),
  # One module instance per view (app/modules/long_rides.R), ids long_<view>
  long = list(label = "Long rides", icon = "\U0001F6E3️",
              views = stats::setNames(paste0("long_", c("long", "efficiency", "decoupling", "flat", "wind", "checks")),
                                      c("Distance and speed", "Speed at the same heart rate", "Decoupling",
                                        "Flat speed at the same heart rate", "Decoupling: the wind fraction",
                                        "Decoupling: heat and wet roads")))
)

engine_ui <- function(id) {
  ns <- NS(id)
  # Each view's chart and options. Built here, not at the top: modules are
  # sourced alphabetically, after this file. Views without options of their
  # own show only the dropdown.
  long_ui <- function(v) long_rides_ui(ns(v), sub("^long_", "", v))
  view_ui <- list(power = \() power_ui(ns("power")), climbs = \() climbs_ui(ns("climbs")),
                  benchmark = \() benchmark_ui(ns("benchmark")),
                  fitness = \() fitness_ui(ns("fitness"), "fitness"), load = \() fitness_ui(ns("load"), "load"),
                  year_plan = \() year_plan_ui(ns("year_plan")),
                  rides = \() rides_ui(ns("rides")), plan = \() plan_ui(ns("plan")))
  controls <- list(climbs = climbs_controls, power = power_controls, year_plan = year_plan_controls,
                   rides = rides_controls, plan = plan_controls)
  for (v in engine_groups$long$views) {
    view_ui[[v]] <- local({ w <- v; \() long_ui(w) })
    controls[[v]] <- long_rides_controls
  }

  group_panel <- function(g) {
    views <- unname(engine_groups[[g]]$views)
    hidden <- function(id, f) do.call(navset_hidden, c(list(id = ns(paste0(id, "_", g))), lapply(views, \(v) {
      nav_panel_hidden(v, f(v))
    })))
    nav_panel(look_label(engine_groups[[g]]$icon, engine_groups[[g]]$label), value = g,
      layout_sidebar(
        sidebar = sidebar(
          open = sidebar_open,   # closed on phones: the figure first
          title = engine_groups[[g]]$label,
          selectInput(ns(paste0("view_", g)), "View", choices = engine_groups[[g]]$views, selected = views[1]),
          # The view's own options, under the dropdown (same ids as its module)
          hidden("controls", \(v) if (!is.null(controls[[v]])) controls[[v]](ns(v)))
        ),
        # The group's first view first: shown before the server answers
        hidden("views", \(v) view_ui[[v]]())
      ))
  }
  do.call(navset_pill, c(list(id = ns("group")), lapply(names(engine_groups), group_panel)))
}

engine_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    for (g in names(engine_groups)) local({
      g <- g
      observeEvent(input[[paste0("view_", g)]], {
        nav_select(paste0("views_", g), input[[paste0("view_", g)]])
        nav_select(paste0("controls_", g), input[[paste0("view_", g)]])
      })
    })
    climbs_server("climbs")
    power_server("power")
    benchmark_server("benchmark")
    fitness_server("fitness", "fitness")
    fitness_server("load", "load")
    year_plan_server("year_plan")
    rides_server("rides")
    plan_server("plan")
    for (v in unname(engine_groups$long$views)) long_rides_server(v, sub("^long_", "", v))
  })
}

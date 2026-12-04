# The two looks (R/theme_physdev.R): every function that draws takes its
# palette as `pal`, so the app draws each browser session in its own look.
#   - drawn with the corporate palette, a figure shows none of the oath
#     look's own colours (parchment, ink), in its marks or its theme
#   - no function that draws reads the global palette (`physdev`) itself
#   - every call to a function that takes `pal` passes it, in R/ and in the
#     app: a call without it would fall back to the oath look unnoticed
# The scenario and forecast figures have no fixtures here: the app test
# draws them, and the two checks on the code cover them.

r_file <- function(f) testthat::test_path("..", "..", "R", paste0(f, ".R"))
for (f in c("theme_physdev", "data_flags", "weight_plan", "plot_weight", "plot_vitals", "plot_engine", "analytics",
            "plot_analytics", "plot_fitness", "e1rm", "strength", "plot_strength", "riding",
            "plot_riding", "climb_record", "data_flags", "plot_data_checks")) {
  source(r_file(f))
}

corporate <- physdev_palettes$corporate
# The oath look's own colours: surfaces, ink and lines (the series colours
# are the same in both looks)
oath_own <- toupper(setdiff(unlist(physdev_palettes$oath[c("bg", "bg_card", "fg", "fg_muted", "fg_subtle")]),
                            unlist(corporate)))

# Every colour a figure draws: its layers' colours and fills, and its theme's
figure_colours <- function(p) {
  marks <- unlist(lapply(ggplot2::ggplot_build(p)$data, \(d) c(d$colour, d$fill)))
  theme <- unlist(lapply(p$theme, \(e) if (inherits(e, "element")) c(e$colour, e$fill)))
  toupper(unique(c(marks, theme)))
}

test_that("drawn in the corporate look, no figure shows the oath look's colours", {
  goal <- fake_goal()
  daily <- build_weight_daily(fake_macrofactor_daily(), goal)
  weekly <- build_weight_weekly(daily, tibble::tibble(date = as.Date(character()), kind = character()), goal)
  days <- as.Date("2024-01-01") + 0:99
  vitals <- tibble::tibble(date = days, metric = "hrv", era = ifelse(days < as.Date("2024-03-01"), "fitbit", "garmin"),
                           value = 40, derived = FALSE, mean_7d = 40, band_low = 35, band_high = 45,
                           band_source = "garmin")
  climbs <- fake_climb_tables()$efforts
  ad <- fake_analytics_daily()
  series <- analytics_series(ad, analytics_variables(ad))
  pair <- analytics_pair(ad, series, "scale_kg", "steps", smooth = "7d")
  td <- dplyr::bind_rows(
    smooth_series(dplyr::filter(ad, variable == "scale_kg"), "level", "7d") %>% dplyr::mutate(panel = "A", trend = value),
    smooth_series(dplyr::filter(ad, variable == "steps"), "volume", "7d") %>% dplyr::mutate(panel = "B"))
  fit <- fake_fitness_tables()
  xlim <- fitness_xlim(fit$seasons, fit$load)
  s <- build_strength_sessions(fake_sets(), fake_lifts(), tibble::tibble(date = as.Date("2030-01-01"), trend_kg = 80))
  g <- strength_goal_tables(fake_lifts(), fake_strength_goal())
  rt <- fake_riding_tables()
  rhr <- dplyr::filter(ad, variable == "rhr", era == ad$era[ad$variable == "rhr"][1])
  rhr$value[20] <- rhr$value[20] + 40
  sc <- score_data_checks(rhr, analytics_variables(ad))
  fl <- detect_data_flags(scored = sc)
  fl$reviewed[1] <- TRUE
  fl <- dplyr::bind_rows(fl, dplyr::mutate(fl, reviewed = FALSE, date = date + 1))
  kd <- tibble::tibble(date = as.Date("2030-01-01") + 0:59, variable = "kcal", era = "all",
                       value = c(rep(c(2200, 2400, 2300), 20)[1:30], 500, rep(2300, 29)))
  ksc <- score_data_checks(kd, analytics_variables(ad))

  figures <- list(
    weight_trend = \(pal) plot_weight_trend(daily, goal, pal = pal),
    weight_weeks = \(pal) plot_weight_weeks(weekly, pal = pal),
    weight_intake = \(pal) plot_weight_intake(weekly, "protein_g", goal_value = 140, pal = pal),
    weight_steps_not_worn = \(pal) plot_weight_intake(dplyr::mutate(weekly, steps = 8000, not_worn_days = 1L,
                                                                     steps_all = 7000), "steps", pal = pal),
    weight_intake_underreported = \(pal) plot_weight_intake(dplyr::mutate(weekly, underreported_days = 1L,
                                                                           kcal_all = kcal - 300), "kcal", pal = pal),
    vitals = \(pal) plot_vitals(vitals, pal = pal),
    engine = \(pal) plot_engine(climbs, label_climbs = "Example Berg", pal = pal),
    analytics_time = \(pal) plot_analytics_time(td, detrended = "B", pal = pal),
    analytics_overlay = \(pal) plot_analytics_time(td, overlay = TRUE, pal = pal),
    analytics_scatter = \(pal) plot_analytics_scatter(pair, "X", "Y", pal = pal),
    analytics_loess = \(pal) plot_analytics_scatter(pair, "X", "Y", fit = "loess", pal = pal),
    analytics_matrix = \(pal) plot_analytics_matrix(analytics_matrix(ad, series, smooth = "daily"),
                                                    setNames(series$series_label, series$series), pal = pal),
    fitness_seasons = \(pal) plot_fitness_seasons(fit$seasons, fit$weeks, 150, pal = pal),
    fitness_load = \(pal) plot_fitness_load(fit$load, xlim, pal = pal),
    strength_lifts = \(pal) plot_strength_lifts(s, "Bench", 110, pal = pal),
    strength_targets = \(pal) plot_strength_targets(strength_now(s), g$targets, g$ceilings, pal = pal),
    strength_standards = \(pal) plot_strength_standards(strength_now(s), strength_standards, pal = pal),
    rides_cumulative = \(pal) plot_rides_cumulative(rides_cumulative(rt$rides), rt$targets, pal = pal),
    rides_monthly = \(pal) plot_rides_monthly(rt$rides, pal = pal),
    rides_long = \(pal) plot_rides_long(rt$rides, pal = pal),
    rides_efficiency = \(pal) plot_rides_efficiency(rt$long, pal = pal),
    rides_decoupling = \(pal) plot_decoupling(rt$dec, rt$dec_seasons, pal = pal),
    rides_flat_speed = \(pal) plot_flat_speed(rt$dec, rt$dec_seasons, pal = pal),
    rides_wind_fraction = \(pal) plot_wind_fraction(rt$dec_fractions, rt$dec, pal = pal),
    rides_decoupling_checks = \(pal) plot_decoupling_checks(rt$dec, pal = pal),
    benchmark = \(pal) plot_benchmark(climbs[climbs$climb == "Example Berg", ], pal = pal),
    plan_bands = \(pal) plot_plan_bands(rt$bands, pal = pal),
    data_check = \(pal) plot_data_check(sc, fl, ylab = "RHR", pal = pal),
    data_check_intake = \(pal) plot_data_check(ksc, detect_data_flags(scored = ksc), ylab = "kcal", pal = pal),
    data_check_zoom = \(pal) plot_data_check(sc, fl, from = fl$date[1] - 45, to = fl$date[1] + 45,
                                              focus = fl$date[1], pal = pal),
    data_check_compared = \(pal) plot_data_check(sc, fl, other = dplyr::filter(ad, variable == "steps"),
                                                  labels = c("RHR", "Steps"), pal = pal)
  )
  for (name in names(figures)) {
    # The oath look first: the check sees its colours, so their absence below means something
    expect(length(intersect(figure_colours(figures[[name]](physdev)), oath_own)) > 0,
           sprintf("%s: no oath colours found in the oath look", name))
    found <- intersect(figure_colours(figures[[name]](corporate)), oath_own)
    expect(length(found) == 0,
           sprintf("%s in the corporate look draws oath colours: %s", name, paste(found, collapse = ", ")))
  }
  # Weight's weeks before the plan: the look's grey, not the oath's
  expect_equal(weight_week_colours(corporate)[["Before the plan"]], corporate$fg_subtle)
})

# The files that draw: the theme and every plot_*.R
drawing_files <- c(r_file("theme_physdev"),
                   list.files(testthat::test_path("..", "..", "R"), "^plot_.*\\.R$", full.names = TRUE))

test_that("no function that draws reads the global palette itself", {
  for (f in drawing_files) {
    env <- new.env()
    sys.source(f, envir = env)
    for (name in ls(env)) {
      if (is.function(env[[name]])) {
        expect(!"physdev" %in% all.names(body(env[[name]])),
               sprintf("%s: %s() reads physdev; take `pal` instead", basename(f), name))
      }
    }
  }
})

test_that("every call to a function that takes pal passes it, in R/ and in the app", {
  env <- new.env()
  for (f in drawing_files) sys.source(f, envir = env)
  takes_pal <- Filter(\(n) is.function(env[[n]]) && "pal" %in% names(formals(env[[n]])), ls(env))
  expect_gt(length(takes_pal), 20)
  callers <- c(list.files(testthat::test_path("..", "..", "R"), "\\.R$", full.names = TRUE),
               list.files(testthat::test_path("..", "..", "app"), "\\.R$", full.names = TRUE, recursive = TRUE))
  n_calls <- 0
  for (f in callers) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% takes_pal, ]
    for (i in seq_len(nrow(calls))) {
      call <- pd$parent[pd$id == calls$parent[i]]     # the function's name sits in the call
      passes <- any(pd$token == "SYMBOL_SUB" & pd$text == "pal" & pd$parent == call)
      expect(passes, sprintf("%s:%d: %s() without pal (it would draw in the oath look)",
                             basename(f), calls$line1[i], calls$text[i]))
      n_calls <- n_calls + 1
    }
  }
  expect_gt(n_calls, 50)   # the check found the calls: the plot files' and the modules'
})

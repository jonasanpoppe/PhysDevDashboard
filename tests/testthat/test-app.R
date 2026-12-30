# Loads the app the way runApp() does (shinyAppDir), against a synthetic
# database, and checks that the Vitals plot renders in both ranges. This is
# what caught functions sourced into the wrong environment.

test_that("the app starts and renders the Vitals plot", {
  dir <- withr::local_tempdir()
  fake <- write_fake_app_db(dir)
  oath <- fake$oath
  level <- fake$level
  db <- fake$db
  dir.create(file.path(dir, "relics"))   # an art folder without cards: the note asks for one
  reviews <- file.path(dir, "reviewed.csv")
  withr::local_envvar(PDD_DB = db, PDD_RELIC_ART = file.path(dir, "relics"), PDD_REVIEWS = reviews)
  # Attached after shiny, as Posit Connect's launcher does: its validate()
  # must not replace Shiny's (app.R binds Shiny's)
  withr::local_package("shiny"); withr::local_package("jsonlite")

  pages_file <- normalizePath(testthat::test_path("..", "..", "app", "pages.R"))   # testServer runs in app/
  app <- shiny::shinyAppDir(testthat::test_path("..", "..", "app"))
  shiny::testServer(app, {
    # Home: the oath's copy, the main quest and a card per side quest
    home <- as.character(output$`oath-page`$html)
    expect_match(home, "The Wandering Squire")
    expect_match(home, "Judo now:")
    expect_match(home, sprintf("level %d<", level))
    expect_match(home, "New relic unlocked: [^<]*III")
    # Reliquary: a card per relic, sealed and unlocked, and the level path
    rel <- as.character(output$`reliquary-page`$html)
    expect_equal(lengths(regmatches(rel, gregexpr("class=\"relic-card ", rel))), length(oath$relics))
    expect_match(rel, "relic-card relic-unlocked")
    expect_match(rel, "relic-card relic-sealed")
    expect_match(rel, sprintf("Level %d", level))
    expect_match(rel, "the Chalice")
    # Home: a verdict chip per quest with a scenario
    expect_match(home, "class=\"verdict verdict-")
    # Scenarios: a verdict per quest, a figure per quest kind, live assumptions
    sc_html <- as.character(output$`scenarios-verdicts`$html)
    expect_equal(lengths(regmatches(sc_html, gregexpr("<tr>", sc_html))), length(oath$quests) + 1)
    expect_match(sc_html, "Projections are model outputs")
    # Every quest with a figure gets a card, drawn once it scrolls near (seen_<id>)
    figs <- as.character(output$`scenarios-figures`$html)
    for (q in c("bodyweight", "bench", "squat", "riding")) expect_match(figs, sprintf('data-quest="%s"', q))
    expect_error(output$`scenarios-plot_bench`)                # not seen yet: not drawn
    for (q in c("bodyweight", "bench", "riding")) {
      do.call(session$setInputs, stats::setNames(list(TRUE), paste0("scenarios-seen_", q)))
      expect_gt(nchar(output[[paste0("scenarios-plot_", q)]]$src), 1000)
      expect_gt(nchar(as.character(output[[paste0("scenarios-footer_", q)]]$html)), 50)
    }
    session$setInputs(`scenarios-seen_squat` = TRUE)            # no forecast for this lift in the fixture
    expect_error(output$`scenarios-plot_squat`, "No strength forecast")
    session$setInputs(`scenarios-rate` = 0.2, `scenarios-adherence` = 0.5)
    slow <- as.character(output$`scenarios-verdicts`$html)
    session$setInputs(`scenarios-rate` = 1, `scenarios-adherence` = 1)
    fast <- as.character(output$`scenarios-verdicts`$html)
    expect_false(identical(slow, fast))                     # a slider moves the projection
    # Roadmap: a block per phase, the today line, gates
    road <- as.character(output$`roadmap-page`$html)
    expect_equal(lengths(regmatches(road, gregexpr("class=\"road-phase ", road))), length(oath$roadmap$phases))
    expect_match(road, "road-today")
    expect_match(road, "road-current")
    expect_match(road, "<b>78 kg</b>")
    expect_match(road, "Gates:")
    expect_equal(lengths(regmatches(home, gregexpr("class=\"oath-card( oath-link)?\"", home))), 6)
    expect_equal(lengths(regmatches(home, gregexpr("oath-card oath-link", home))), 5)  # the Ledger has no tab
    expect_match(home, "of the way from")
    # A click on a card opens its tab with the view set
    session$setInputs(`oath-goto` = list(tab = "engine", inputs = list(group = "riding", view_riding = "rides")))
    # Every quest links to a page the app has
    con <- DBI::dbConnect(duckdb::duckdb(), db, read_only = TRUE)
    links <- DBI::dbGetQuery(con, "SELECT link_tab FROM quest_board WHERE link_tab IS NOT NULL")$link_tab
    DBI::dbDisconnect(con, shutdown = TRUE)
    expect_true(length(links) > 0)
    source(pages_file, local = TRUE)
    expect_true(all(links %in% names(app_pages)))
    # Home as the hub: Today (level, phase, next gate), the relic shelf, the
    # links to the full pages; the tenets folded
    expect_match(home, "oath-today")
    expect_match(home, sprintf("Level %d<", level))
    expect_match(home, "Next gate: ")
    expect_equal(lengths(regmatches(home, gregexpr("class=\"shelf-relic ", home))), length(oath$relics))
    for (page in c("roadmap", "scenarios", "reliquary")) expect_match(home, sprintf("tab: (&#39;|')%s", page))
    expect_match(home, "<details class=\"oath-tenets-fold\">")
    # This week (home_week): the week's bar on Weight, sessions and km against
    # the week's goals, a tick per number met, links to Weight and Engine
    expect_match(home, "class=\"oath-strip oath-week\"")
    expect_match(home, "Mon 4 – Sun 10 Feb")
    expect_match(home, "<b>Trend: </b>\\s*-0.6 kg \\(plan -0.6\\)\\s*<span class=\"oath-week-tick\">")
    expect_match(home, "<b>BJJ: </b>\\s*1 of 2\\s*</span>")                 # not met yet: no tick
    expect_match(home, "<b>Lifting: </b>\\s*0 of 3\\s*</span>")
    expect_match(home, "<b>Ridden: </b>\\s*50 of 38 km\\s*<span class=\"oath-week-tick\">")
    expect_match(home, "tab: (&#39;|')weight(&#39;|'), inputs: \\{figure: (&#39;|')weeks")
    expect_match(home, "tab: (&#39;|')engine(&#39;|'), inputs: \\{group: (&#39;|')riding(&#39;|'), view_riding: (&#39;|')rides")
    # The Reliquary's footer no longer carries the card prompt
    expect_no_match(rel, "Card prompt")

    session$setInputs(`vitals-metrics` = "rhr", `vitals-points` = TRUE)
    for (range in c("90", "365", "all")) {
      session$setInputs(`vitals-range` = range)
      expect_gt(nchar(output$`vitals-plot`$src), 1000)
    }
    session$setInputs(`vitals-points` = FALSE)
    expect_gt(nchar(output$`vitals-plot`$src), 1000)
    # No metric picked: a message instead of an error
    session$setInputs(`vitals-metrics` = character(0))
    expect_error(output$`vitals-plot`, "at least one metric")

    # Engine: one view at a time. Climb record: the table and its filters
    session$setInputs(`engine-view_climbs` = "climbs",
                      `engine-climbs-surface` = c("cobbles", "part_cobbles", "asphalt", "unknown"),
                      `engine-climbs-bikes` = c("hybrid", "roadie"), `engine-climbs-scope` = FALSE)
    html <- as.character(output$`engine-climbs-table`$html)
    expect_match(html, "Pinned Muur")
    expect_match(html, "none yet")
    expect_equal(output$`engine-climbs-summary`, "3 climbs \u00B7 5 ascents \u00B7 3 clean")
    session$setInputs(`engine-climbs-scope` = TRUE)
    expect_equal(output$`engine-climbs-summary`, "2 climbs \u00B7 3 ascents \u00B7 2 clean")
    session$setInputs(`engine-climbs-surface` = "asphalt")
    expect_match(as.character(output$`engine-climbs-table`$html), "No ascents with these filters")

    # Power by duration before its year filter is drawn (a phone: the sidebar
    # starts closed): every year, not a blank figure
    session$setInputs(`engine-view_climbs` = "power", `engine-power-range` = TRUE, `engine-power-short` = TRUE)
    expect_gt(nchar(output$`engine-power-plot`$src), 1000)
    # Clean ascents only, filters by year and short efforts
    session$setInputs(`engine-view_climbs` = "power", `engine-power-years` = "2024",
                      `engine-power-range` = TRUE, `engine-power-short` = TRUE)
    expect_gt(nchar(output$`engine-power-plot`$src), 1000)
    expect_equal(output$`engine-power-summary`, "3 ascents \u00B7 2 climbs")
    session$setInputs(`engine-power-range` = FALSE)
    expect_gt(nchar(output$`engine-power-plot`$src), 1000)

    # Benchmark: the attempts on the benchmark climb
    expect_gt(nchar(output$`engine-benchmark-plot`$src), 1000)
    expect_match(output$`engine-benchmark-title`, "Example Berg \u00B7 3 attempts")

    # Watts at the same heart rate: headline and notes follow the numbers
    expect_gt(nchar(output$`engine-fitness-plot`$src), 1000)
    expect_match(as.character(output$`engine-fitness-headline`$html), "340 W in 2031 against 360 W in 2030")
    expect_match(as.character(output$`engine-fitness-headline`$html), "includes zero")
    expect_match(as.character(output$`engine-fitness-footer`$html), "moved to 150 bpm")
    # Training load, with the load check
    expect_gt(nchar(output$`engine-load-plot`$src), 1000)
    expect_match(as.character(output$`engine-load-footer`$html), "No clear effect")

    # Year plan: the long rides, the km a month beside the guide, the blocks
    for (v in c("rides", "months")) {
      session$setInputs(`engine-year_plan-view` = v)
      expect_gt(nchar(output$`engine-year_plan-plot`$src), 1000)
    }
    session$setInputs(`engine-year_plan-view` = "blocks")
    expect_match(as.character(output$`engine-year_plan-blocks`$html), "Winter base")
    expect_match(as.character(output$`engine-year_plan-headline`$html), "Next long ride: 100 km / 800 m")

    # Rides: cumulative, monthly, long rides, best rides
    session$setInputs(`engine-rides-years` = c("2030", "2031"))
    for (v in c("cumulative", "monthly")) {
      session$setInputs(`engine-rides-view` = v)
      expect_gt(nchar(output$`engine-rides-plot`$src), 1000)
    }
    session$setInputs(`engine-rides-view` = "best")
    expect_match(as.character(output$`engine-rides-best`$html), "Longest")

    # Long rides: their own pill in Engine, one module per view (ids long_<view>)
    session$setInputs(`engine-view_long` = "long_long", `engine-long_long-years` = c("2030", "2031"))
    expect_gt(nchar(output$`engine-long_long-long_plot`$src), 1000)
    long <- as.character(output$`engine-long_long-long_table`$html)
    expect_match(long, "Rides of 50 km\\+")
    expect_match(as.character(output$`engine-long_long-footer`$html), "Speed is not power")
    session$setInputs(`engine-view_long` = "long_efficiency", `engine-long_efficiency-years` = c("2030", "2031"))
    expect_gt(nchar(output$`engine-long_efficiency-eff_plot`$src), 1000)
    expect_match(as.character(output$`engine-long_efficiency-eff_headline`$html), "2031 against 2030: \\+0.8 km/h \\(95% interval")
    expect_match(as.character(output$`engine-long_efficiency-eff_headline`$html), "includes zero")
    expect_match(as.character(output$`engine-long_efficiency-footer`$html), "135 bpm")
    # Decoupling: the figure, the rides left out, the flat speed, the wind fraction, the checks
    session$setInputs(`engine-view_long` = "long_decoupling", `engine-long_decoupling-years` = c("2030", "2031"))
    expect_gt(nchar(output$`engine-long_decoupling-dec_plot`$src), 1000)
    expect_match(as.character(output$`engine-long_decoupling-dec_left_out`$html), "1, another bike")
    expect_match(as.character(output$`engine-long_decoupling-footer`$html), "Open-Meteo.com")
    session$setInputs(`engine-view_long` = "long_flat", `engine-long_flat-years` = c("2030", "2031"))
    expect_gt(nchar(output$`engine-long_flat-flat_plot`$src), 1000)
    expect_match(as.character(output$`engine-long_flat-footer`$html), "135 bpm")
    session$setInputs(`engine-view_long` = "long_wind")
    expect_gt(nchar(output$`engine-long_wind-wind_plot`$src), 1000)
    expect_null(output$`engine-long_wind-year_filter`$html)   # every ride: no years to pick
    session$setInputs(`engine-view_long` = "long_checks")
    expect_gt(nchar(output$`engine-long_checks-checks_plot`$src), 1000)
    expect_match(as.character(output$`engine-long_checks-checks_headline`$html), "no clear effect yet")
    # Plan: weekly hours in the bands, the band limits in the footer
    session$setInputs(`engine-plan-period` = "all")
    expect_gt(nchar(output$`engine-plan-plot`$src), 1000)
    expect_match(as.character(output$`engine-plan-footer`$html), "125\u2013135 bpm")

    # Weight tab: tiles judged against the goals, then each figure in turn
    session$setInputs(`weight-figure` = "trend", `weight-period` = "plan", `weight-metric` = "protein_g")
    tiles <- as.character(output$`weight-tiles`$html)
    expect_match(tiles, "Trend weight")
    expect_match(tiles, "Goal: 140 g")
    for (f in c("trend", "weeks", "intake")) {
      session$setInputs(`weight-figure` = f)
      expect_gt(nchar(output$`weight-plot`$src), 1000)
      expect_match(as.character(output$`weight-footer`$html), ".")
    }

    # Strength tab: each figure, summary with the formula
    for (f in c("lifts", "targets", "standards")) {
      session$setInputs(`strength-figure` = f, `strength-group` = "Bench")
      expect_gt(nchar(output$`strength-plot`$src), 1000)
    }
    expect_match(output$`strength-summary`, "3 session bests \u00B7 Wathen formula")
    # Analytics › Variant ratios: a database without the ratio tables says so
    expect_error(output$`ratios-plot`, "No variants")
    expect_match(as.character(output$`strength-footer`$html), "back squat")
    # Forecast: chart, both tables, the start value named in the footer
    session$setInputs(`strength-figure` = "forecast", `strength-fc_lift` = "bench", `strength-fc_aptitude` = 0.8,
                      `strength-fc_period` = "all", `strength-fc_history` = "monthly", `strength-fc_gap` = "14")
    expect_gt(nchar(output$`strength-plot`$src), 1000)
    below <- as.character(output$`strength-below`$html)
    expect_match(below, "Target 100 kg on the bar \\(e1RM 104.2\\)")   # goals.example: 100 on the bar / 0.96
    expect_match(below, "96 kg \\(1.2 × 80 kg\\)")
    expect_match(as.character(output$`strength-footer`$html), "starts at 100 kg")

    # Analytics: scatter with its statistic, over time, the overview matrix
    session$setInputs(`analytics-view` = "scatter", `analytics-x` = "sleep_h",
                      `analytics-y` = "hrv", `analytics-lag` = 0,
                      `analytics-smooth` = "daily", `analytics-period` = "all")
    expect_gt(nchar(output$`analytics-plot`$src), 1000)
    expect_match(as.character(output$`analytics-stat`$html), "Spearman's rho 0\\.[89]")
    expect_match(as.character(output$`analytics-stat`$html), "Straight line: [0-9.]+ ms per h")
    for (f in c("quadratic", "log", "loess")) {
      session$setInputs(`analytics-fit` = f)
      expect_gt(nchar(output$`analytics-plot`$src), 1000)
    }
    expect_match(as.character(output$`analytics-stat`$html), "for the eye only")
    session$setInputs(`analytics-by_year` = TRUE)                 # one line per year, for the eye
    expect_gt(nchar(output$`analytics-plot`$src), 1000)
    expect_match(as.character(output$`analytics-stat`$html), "One line per year")
    session$setInputs(`analytics-by_year` = FALSE)
    session$setInputs(`analytics-fit` = "log")
    expect_match(as.character(output$`analytics-stat`$html), "per doubling of X")
    session$setInputs(`analytics-fit` = "linear")
    session$setInputs(`analytics-x` = "sleep_h", `analytics-y` = "sleep_h")
    expect_error(output$`analytics-plot`, "same quantity")
    # Over time: a variable is one series, its eras joined and coloured, with a note saying so
    session$setInputs(`analytics-view` = "time", `analytics-smooth` = "7d", `analytics-x` = "hrv",
                      `analytics-y` = "rhr")
    expect_gt(nchar(output$`analytics-plot`$src), 1000)
    expect_match(as.character(output$`analytics-stat`$html), "Fitbit, then Garmin")
    session$setInputs(`analytics-view` = "matrix", `analytics-lag` = 3)
    expect_gt(nchar(output$`analytics-plot`$src), 1000)
    expect_match(as.character(output$`analytics-top`$html), "Strongest pairs")
    expect_match(as.character(output$`analytics-footer`$html), "by chance")
    # Data checks, their own page: the series with the flag first, drawn in
    # context; a flag picked zooms in; how to accept one
    expect_match(as.character(output$`checks-summary`$html), "1 new, 0 reviewed")
    session$setInputs(`checks-series` = "rhr@fitbit", `checks-flag` = "", `checks-show_reviewed` = FALSE)
    expect_gt(nchar(output$`checks-plot`$src), 1000)
    table <- as.character(output$`checks-table`$html)
    expect_match(table, "robust SDs above")
    day <- regmatches(table, regexpr("checks-pick&#39;, &#39;[0-9-]+|checks-pick', '[0-9-]+", table))
    expect_length(day, 1)
    session$setInputs(`checks-flag` = sub(".*(&#39;|')", "", day))
    expect_gt(nchar(output$`checks-plot`$src), 1000)
    expect_match(as.character(output$`checks-footer`$html), "data_flags_reviewed.csv")
    # Another series below on the same dates: a checked one (its band and
    # flags) or any daily series
    for (o in c("hrv@garmin", "steps@all")) {
      session$setInputs(`checks-other` = o)
      expect_gt(nchar(output$`checks-plot`$src), 1000)
    }
    session$setInputs(`checks-other` = "")
    # Accept it as real, with a note: written to the reviews file, shown at
    # once; undo removes it again
    flag_day <- sub(".*(&#39;|')", "", day)
    expect_match(table, "Accept as real")
    session$setInputs(`checks-accept` = paste(flag_day, "rhr", "fitbit", sep = "|"))
    session$setInputs(`checks-note` = "ill that week", `checks-confirm` = 1)
    expect_equal(read.csv(reviews)$note, "ill that week")
    expect_match(as.character(output$`checks-summary`$html), "0 new, 1 reviewed")
    session$setInputs(`checks-show_reviewed` = TRUE)
    expect_match(as.character(output$`checks-table`$html), "ill that week")
    session$setInputs(`checks-undo` = paste(flag_day, "rhr", "fitbit", sep = "|"))
    expect_equal(nrow(read.csv(reviews)), 0)
    expect_match(as.character(output$`checks-summary`$html), "1 new, 0 reviewed")

    # Comparability: every series across a switch, grouped by status
    comp <- as.character(output$`comparability-table`$html)
    for (st in c("homogenised", "comparable as measured", "not comparable")) expect_match(comp, st)
    expect_match(comp, "An invented reason")
    expect_error(output$`comparability-wrist`, "No chest-strap rides")   # no wrist calibration in this database
  })
})

test_that("a verdict chip never fails the page, even for a verdict it doesn't know", {
  env <- new.env()
  source(testthat::test_path("..", "..", "R", "scenarios.R"), local = env)
  with(env, library(shiny))
  source(testthat::test_path("..", "..", "app", "modules", "scenarios.R"), local = env)
  expect_match(as.character(env$verdict_chip("met")), "Met")
  chip <- as.character(env$verdict_chip("something_new"))
  expect_match(chip, "something_new")
  expect_match(chip, "verdict-icon\">–<")
})

test_that("PDD_REVIEWS=session (the demo): a visit reviews in its own copy, the shared file untouched", {
  dir <- withr::local_tempdir()
  fake <- write_fake_app_db(dir)
  dir.create(file.path(dir, "relics"))
  withr::local_envvar(PDD_DB = fake$db, PDD_RELIC_ART = file.path(dir, "relics"), PDD_REVIEWS = "session")
  app <- shiny::shinyAppDir(testthat::test_path("..", "..", "app"))
  shiny::testServer(app, {
    expect_match(as.character(output$`checks-footer`$html), "this visit only")
    session$setInputs(`checks-series` = "rhr@fitbit", `checks-flag` = "", `checks-show_reviewed` = FALSE)
    day <- regmatches(output$`checks-table`$html, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}\\|rhr\\|fitbit",
                                                          output$`checks-table`$html))
    session$setInputs(`checks-accept` = day)
    session$setInputs(`checks-note` = "", `checks-confirm` = 1)
    expect_match(as.character(output$`checks-summary`$html), "0 new, 1 reviewed")
  })
  expect_false(file.exists(file.path(dir, "session")))
})

test_that("PDD_LOOK=corporate (the demo): plain words on the oath pages, neutral chart colours", {
  dir <- withr::local_tempdir()
  fake <- write_fake_app_db(dir)
  dir.create(file.path(dir, "relics"))
  withr::local_envvar(PDD_DB = fake$db, PDD_RELIC_ART = file.path(dir, "relics"), PDD_LOOK = "corporate")
  app <- shiny::shinyAppDir(testthat::test_path("..", "..", "app"))
  shiny::testServer(app, {
    home <- as.character(output$`oath-page`$html)
    expect_match(home, "2030 goals")
    expect_match(home, "oath-corporate")
    expect_match(home, "no catch-up after a missed week")   # the rules, not their plain title twice
    expect_match(home, "Example Hill without stopping")
    expect_no_match(home, "The Wandering Squire")
    expect_no_match(home, "level \\d+<")
    rel <- as.character(output$`reliquary-page`$html)
    expect_match(rel, "Milestones")
    expect_no_match(rel, "the Chalice")
    session$setInputs(`vitals-metrics` = "rhr", `vitals-points` = TRUE, `vitals-range` = "all")
    expect_gt(nchar(output$`vitals-plot`$src), 1000)
  })
  # Without it (your app): the oath look
  withr::local_envvar(PDD_LOOK = NA)
  shiny::testServer(shiny::shinyAppDir(testthat::test_path("..", "..", "app")), {
    expect_no_match(as.character(output$`oath-page`$html), "oath-corporate")
  })
})

test_that("lazy module init starts hidden pages only on first visit or quest-card click", {
  dir <- withr::local_tempdir()
  fake <- write_fake_app_db(dir)
  dir.create(file.path(dir, "relics"))
  withr::local_envvar(PDD_DB = fake$db, PDD_RELIC_ART = file.path(dir, "relics"), PDD_LAZY_IN_TEST = "1")
  app <- shiny::shinyAppDir(testthat::test_path("..", "..", "app"))
  shiny::testServer(app, {
    # Home starts immediately; hidden pages are not initialized yet
    expect_match(as.character(output$`oath-page`$html), "The Wandering Squire")
    expect_false(isTRUE(started[["reliquary"]]))
    expect_false(isTRUE(started[["vitals"]]))
    expect_false(isTRUE(started[["checks"]]))

    # Navigating to Body > Vitals starts only vitals
    session$setInputs(main = "body", body_page = "vitals")
    expect_true(isTRUE(started[["vitals"]]))
    expect_false(isTRUE(started[["weight"]]))
    expect_false(isTRUE(started[["checks"]]))
    session$setInputs(`vitals-metrics` = "rhr", `vitals-points` = TRUE, `vitals-range` = "all")
    expect_gt(nchar(output$`vitals-plot`$src), 1000)

    # Clicking a quest card starts its target page before switching
    session$setInputs(`oath-goto` = list(tab = "reliquary", inputs = list()))
    expect_true(isTRUE(started[["reliquary"]]))
    expect_match(as.character(output$`reliquary-page`$html), "the Chalice")
  })
})

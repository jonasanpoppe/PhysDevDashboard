source(testthat::test_path("..", "..", "R", "theme_physdev.R"))   # source_label()
source(testthat::test_path("..", "..", "R", "analytics.R"))
source(testthat::test_path("..", "..", "R", "homogenise.R"))   # sleep_metric_variables
source(testthat::test_path("..", "..", "R", "plot_vitals.R"))   # vitals_panels
source(testthat::test_path("..", "..", "R", "comparability.R"))

# Invented analytics_daily: two device eras, a homogenised series, zone time
# with sensors as source, and a series with one era (never listed).
fake_comparability_daily <- function() {
  d <- function(var, era, days, source = NA_character_) {
    tibble::tibble(date = as.Date("2030-01-01") + days, variable = var, era = era, value = 1, source = source)
  }
  dplyr::bind_rows(
    d("rhr", "fitbit", 0:9), d("rhr", "garmin", 10:19), d("rhr", "homogenised", 0:19),
    d("sleep_h", "fitbit", 0:9), d("sleep_h", "garmin", 10:19),
    d("spo2", "fitbit", 0:9), d("spo2", "garmin", 10:19),
    d("z2_h", "all", 0:4, "wrist"), d("z2_h", "all", 5:9), d("z2_h", "all", 10:19, "chest_strap"),
    d("scale_kg", "all", 0:19)
  )
}

fake_steps <- tibble::tibble(
  metric = c("rhr", "sleep_s", "spo2"), scale = "additive", no_step_ok = c(FALSE, TRUE, FALSE),
  applied = c(TRUE, FALSE, FALSE), step = c(-8, 60, 2), step_low = c(-10, -600, 1), step_high = c(-6, 900, 3),
  why_not = c(NA, "staging differs by device", "the eras are 151 days apart"), window_days = 180L)

test_that("every series across a switch gets its status; one era is never listed", {
  daily <- fake_comparability_daily()
  vars <- analytics_variables(daily)
  cal <- list(calibration = tibble::tibble(n_rides = 12L, offset = -0.5, offset_low = -0.9, offset_high = -0.2,
                                           zone2_read_lower = 0.2))
  t <- build_comparability(daily, vars, steps = fake_steps, calibration = cal)
  expect_setequal(t$variable, c("rhr", "sleep_h", "spo2", "z2_h"))
  st <- setNames(t$status, t$variable)
  expect_equal(unname(st[c("rhr", "sleep_h", "spo2", "z2_h")]),
               c("homogenised", "comparable as measured", "not comparable", "not comparable"))
  expect_match(t$detail[t$variable == "rhr"], "−8 bpm \\(95% interval −10 to −6\\)")
  expect_match(t$detail[t$variable == "sleep_h"], "No step found.*\\+1 min.*spans zero")
  expect_match(t$detail[t$variable == "spo2"], "^The eras are 151 days apart")
  # Body › Vitals only for what it shows
  expect_match(t$evidence[t$variable == "rhr"], "homogenised series and its note; Body › Vitals$")
  expect_no_match(comparability_vitals(dplyr::mutate(fake_steps[1, ], metric = "sleep_rem_s"))$evidence, "Vitals")
  expect_match(t$detail[t$variable == "z2_h"], "12 strap rides.*within 0.9 bpm.*20%")
  # Sources only (the break without one isn't an era), in time order
  expect_match(t$eras[t$variable == "z2_h"], "^Wrist .*; Chest strap ")
  expect_false(grepl("All", t$eras[t$variable == "z2_h"]))
  # Grouped by status, homogenised first
  expect_equal(t$status, sort(factor(t$status, comparability_statuses)) |> as.character())
})

test_that("a step clear of zero where only no step is allowed: not comparable", {
  steps <- fake_steps
  steps$step_low[2] <- 120
  t <- build_comparability(fake_comparability_daily(), analytics_variables(fake_comparability_daily()), steps = steps)
  expect_equal(t$status[t$variable == "sleep_h"], "not comparable")
})

test_that("a series across a switch without a rule stops the build", {
  daily <- dplyr::bind_rows(fake_comparability_daily(),
                            tibble::tibble(date = as.Date("2030-01-01") + 0:1, variable = "hrv",
                                           era = c("fitbit", "garmin"), value = 50, source = NA_character_))
  expect_error(build_comparability(daily, analytics_variables(daily), steps = fake_steps),
               "hrv cross\\(es\\) a switch with no rule")
})

test_that("e1RM: homogenised when a variant is converted, as measured when none is", {
  daily <- dplyr::bind_rows(
    tibble::tibble(date = as.Date("2030-01-01"), variable = "e1rm_bench", era = c("measured", "homogenised"),
                   value = 100, source = NA_character_),
    tibble::tibble(date = as.Date("2030-01-01"), variable = "e1rm_squat", era = c("measured", "homogenised"),
                   value = 140, source = NA_character_))
  vars <- analytics_variables(daily, c("Bench", "Squat"))
  fc <- list(exercises = list(bench = "Bench", squat = "Squat"))
  ratios <- tibble::tibble(variant = c("Close grip", "Front"), lift = c("bench", "squat"), configured = c(0.9, 0.8),
                           placeholder = c(FALSE, TRUE),
                           status = c("set ratio within the interval", "too few pairs"))
  t <- build_comparability(daily, vars, fc = fc, ratios = ratios)
  expect_equal(t$status[t$variable == "e1rm_bench"], "homogenised")
  expect_equal(t$eras[t$variable == "e1rm_bench"], "Bench and its variants: Close grip")
  expect_match(t$detail[t$variable == "e1rm_bench"], "1 variant\\(s\\) converted.*1 within the interval")
  expect_equal(t$status[t$variable == "e1rm_squat"], "comparable as measured")
  expect_match(t$detail[t$variable == "e1rm_squat"], "1 placeholder")
})

test_that("the timeline draws each era of every series, an era beside another thin on top", {
  source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
  source(testthat::test_path("..", "..", "R", "plot_comparability.R"))
  tab <- tibble::tibble(variable = c("a", "b"), label = c("A", "B"), group = "Vitals",
                        status = c("homogenised", "not comparable"))
  spans <- tibble::tibble(variable = c("a", "a", "b", "b"), what = c("Old", "New", "Wrist", "Strap"),
                          first = as.Date(c("2030-01-01", "2031-01-01", "2030-01-01", "2030-06-01")),
                          last = as.Date(c("2030-12-31", "2031-12-31", "2031-12-31", "2030-09-01")))
  p <- plot_comparability_timeline(tab, spans)
  expect_no_error(b <- ggplot2::ggplot_build(p))
  expect_equal(nrow(b$data[[1]]), 3)    # the full bars
  expect_equal(nrow(b$data[[2]]), 1)    # the strap, beside the wrist
  expect_null(plot_comparability_timeline(tab, spans[0, ]))
})

test_that("the spans behind the timeline are the eras the table lists", {
  daily <- fake_comparability_daily()
  sp <- comparability_spans(daily)
  expect_setequal(unique(sp$variable), comparability_crossings(daily)$variable)
  expect_true(all(sp$first <= sp$last))
})

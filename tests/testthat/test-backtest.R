# The forecasts' track record (R/backtest.R), on invented data.
source(file.path(test_path("..", ".."), "R", "forecast.R"))
source(file.path(test_path("..", ".."), "R", "weight_plan.R"))
source(file.path(test_path("..", ".."), "R", "plan_config.R"))
source(file.path(test_path("..", ".."), "R", "backtest.R"))

# One lift on an exact plateau curve (ceiling 120 at the middle aptitude),
# a session a week
plateau_sessions <- function(n = 60) {
  dates <- as.Date("2030-01-07") + 7 * (seq_len(n) - 1)
  t <- training_months(dates, "2030-01-01")
  tibble::tibble(lift = "Invented Press", date = dates, e1rm = plateau_curve(t, 120, 60, 6))
}
plateau_settings <- function() {
  tibble::tibble(lift = "press", exercise = "Invented Press", round_start = as.Date("2030-01-01"),
                 gap_cap_days = 14, min_sessions_fit = 8, horizon = as.Date("2032-12-31"),
                 tau_start = 5, start_date = as.Date(NA), start_e1rm_kg = NA_real_,
                 elite_kg = 150, p10 = 0.7, p50 = 0.8, p90 = 0.9, target = 115)
}
no_weight <- tibble::tibble(date = as.Date(character()), trend_kg = numeric())

test_that("origins step forward and stop where the shortest horizon can still be checked", {
  o <- backtest_origins("2030-01-01", "2030-06-30", 4, 4)
  expect_equal(o[1], as.Date("2030-01-01"))
  expect_true(all(diff(o) == 28))
  expect_true(max(o) <= as.Date("2030-06-30") - 28)
  expect_length(backtest_origins("2030-06-01", "2030-06-10", 4, 4), 0)
})

test_that("the nearest measurement counts only within the tolerance", {
  d <- as.Date(c("2030-01-01", "2030-01-20"))
  expect_equal(nearest_value(d, c(1, 2), as.Date("2030-01-18"), 3), 2)
  expect_true(is.na(nearest_value(d, c(1, 2), as.Date("2030-01-10"), 3)))
})

test_that("a lift on its own plateau curve is forecast well and beats carrying the last value", {
  bt <- build_backtest(plateau_sessions(), plateau_settings(), no_weight)
  expect_true(nrow(bt) > 0)
  expect_true(all(bt$forecast == "strength"))
  expect_true(all(bt$target == 115))                      # the target rides along, for the figure
  expect_true(all(bt$low <= bt$predicted & bt$predicted <= bt$high))
  expect_lt(max(abs(bt$error)), 0.5)                      # the curve is exact: the fit recovers it
  tr <- track_record(bt)
  long <- tr %>% dplyr::filter(series == "press", horizon_weeks == 12)
  expect_gt(long$skill, 0.5)
  expect_equal(long$coverage, 1)
  expect_false("all lifts" %in% tr$series)                # one lift: nothing to pool
  two <- dplyr::bind_rows(bt, dplyr::mutate(bt, series = "pull"))
  expect_true("all lifts" %in% track_record(two)$series)
})

test_that("rounds start after a long break; each fits from its own start, breaks give no origins", {
  expect_equal(round_starts(as.Date(c("2030-01-01", "2030-01-08", "2030-09-01", "2030-09-08")), 90),
               as.Date(c("2030-01-01", "2030-01-01", "2030-09-01", "2030-09-01")))
  first <- plateau_sessions(30)
  second <- dplyr::mutate(plateau_sessions(30), date = date + 600)    # the same curve again after a long break
  bt <- build_backtest(dplyr::bind_rows(first, second), plateau_settings(), no_weight)
  expect_setequal(unique(bt$round_start), as.Date(c("2030-01-07", "2031-08-30")))
  # the second round fitted from its own start (its outcomes are the sessions
  # nearest each horizon date, a few days off it here: off a little)
  expect_lt(median(abs(bt$error[bt$round_start == max(bt$round_start)])), 0.5)
  gap <- bt$origin > max(first$date) & bt$origin < min(second$date)
  expect_false(any(gap))
})

test_that("each category with a target gets its main lift, a variant on its parent's ceiling", {
  settings <- dplyr::mutate(plateau_settings(), lift = "squat", exercise = "Back Squat")
  targets <- tibble::tibble(group = c("Squat", "Pulling"), main_lift = c("Front Squat", "Row"),
                            target_e1rm_kg = c(100, 80))
  goals <- list(strength_forecast = list(exercises = list(squat = "Back Squat"),
                                         variants = list(`Front Squat` = list(lift = "squat", ratio = 0.8))))
  ls <- backtest_lift_settings(settings, targets, goals)
  expect_equal(ls$lift, "Squat")                          # the row has no forecast: left out
  expect_equal(ls$exercise, "Front Squat")
  expect_equal(ls$elite_kg, 150 * 0.8)
  expect_equal(ls$target, 100)

  # Every category is listed for the page, with why it has no checks
  sr <- backtest_series(build_backtest(plateau_sessions(0), ls, no_weight), targets, ls)
  expect_equal(sr$series, c("Squat", "Pulling", "trend weight"))
  expect_match(sr$why_none[1], "never had enough sessions")
  expect_match(sr$why_none[2], "Row has no forecast")
})

test_that("outcomes still in the future are not counted", {
  bt <- build_backtest(plateau_sessions(20), plateau_settings(), no_weight)
  expect_true(all(bt$date <= max(plateau_sessions(20)$date)))   # a date after the data has no outcome yet
})

test_that("weight: a steady loss is forecast by its pace, a trend that turns fails against no change", {
  dates <- as.Date("2030-01-01") + 0:300
  steady <- tibble::tibble(date = dates, trend_kg = 90 - 0.1 * (0:300))
  bt <- build_backtest(plateau_sessions(0), plateau_settings(), steady, weight_target = 80)
  expect_true(all(bt$forecast == "weight"))
  expect_true(all(bt$target == 80))
  expect_lt(max(abs(bt$error)), 1e-6)
  expect_true(all(track_record(bt)$skill > 0.99))

  # Down for 10 weeks, up for 10, again and again: the pace always points the
  # wrong way at the turns, so 12 weeks ahead it does no better than no change
  long <- as.Date("2030-01-01") + 0:700
  zigzag <- tibble::tibble(date = long, trend_kg = 85 + 3 * abs(((0:700) %% 140) - 70) / 70)
  tr <- track_record(build_backtest(plateau_sessions(0), plateau_settings(), zigzag))
  expect_equal(tr$status[tr$horizon_weeks %in% c(8, 12, 26)], rep("no skill", 3))
})

test_that("too few outcomes say so before any verdict", {
  bt <- tibble::tibble(forecast = "weight", series = "trend weight", horizon_weeks = 4, predicted = 80,
                       low = 79, high = 81, naive = 82, actual = 80, nominal = 0.68,
                       error = 0, inside = TRUE)
  expect_equal(track_record(bt)$status, "too few checks")
})

test_that("a band that holds the outcome far less often than it claims is too narrow", {
  bt <- tibble::tibble(forecast = "weight", series = "trend weight", horizon_weeks = 4,
                       predicted = 80, low = 79.9, high = 80.1, naive = 83, actual = 80 + rep(c(0.5, -0.5), 5),
                       nominal = 0.68) %>% dplyr::mutate(error = predicted - actual, inside = actual >= low & actual <= high)
  tr <- track_record(bt)
  expect_equal(tr$status, "band too narrow")
  expect_match(track_record_line(tr), "^4 weeks ahead: off by 0.5 kg typically, inside its band in 0 of 10 checks \\(68% expected\\), beats the naive forecast by 83%$")
})

test_that("the figures draw: the overview grid and one forecast over time with its target", {
  source(file.path(test_path("..", ".."), "R", "theme_physdev.R"))
  source(file.path(test_path("..", ".."), "R", "plot_backtest.R"))
  bt <- build_backtest(plateau_sessions(), plateau_settings(), no_weight)
  g <- plot_track_record_grid(track_record(bt))
  expect_s3_class(g, "ggplot")
  expect_no_error(ggplot2::ggplot_build(g))
  rows <- dplyr::filter(bt, horizon_weeks == 8)
  p <- plot_backtest_series(rows, dplyr::rename(plateau_sessions(), value = e1rm), target = 115, ylab = "e1RM (kg)")
  expect_no_error(b <- ggplot2::ggplot_build(p))
  expect_true(any(vapply(p$layers, \(l) inherits(l$geom, "GeomHline"), logical(1))))   # the target
  expect_null(plot_track_record_grid(track_record(bt[0, ])))
})

test_that("the calibration is the outcome's spread around the forecast, per horizon, from zero now", {
  bt <- tibble::tibble(forecast = "strength", series = "Bench", horizon_weeks = rep(c(4, 8), each = 10),
                       predicted = 100, actual = 100 + c(-5:4, 2 * (-5:4)), nominal = 0.8)
  sr <- tibble::tibble(forecast = "strength", series = "Bench", measure = "Invented Press")
  cal <- forecast_calibration(bt, sr)
  expect_equal(cal$measure, c("Invented Press", "Invented Press"))
  expect_equal(cal$low_offset, unname(c(quantile(-5:4, 0.1), quantile(2 * (-5:4), 0.1))))
  expect_equal(cal$high_offset, unname(c(quantile(-5:4, 0.9), quantile(2 * (-5:4), 0.9))))
  o <- calibrated_offsets(cal, c(0, 2, 4, 6, 8, 20))
  expect_equal(o$low[1], 0)                                   # nothing to widen now
  expect_equal(o$low[2], cal$low_offset[1] / 2)               # halfway to 4 weeks
  expect_equal(o$low[4], mean(cal$low_offset))                # between 4 and 8
  expect_equal(o$low[6], cal$low_offset[2])                   # held beyond the longest horizon
  expect_null(calibration_for(cal, "Nope"))
  # Measured narrower further ahead: held at the shorter horizon's width
  narrow <- tibble::tibble(horizon_weeks = c(4, 8), low_offset = c(-6, -2), high_offset = c(5, 1))
  expect_equal(calibrated_offsets(narrow, 8), list(low = -6, high = 5))
  # Too few checks at a horizon: no calibration there
  expect_equal(nrow(forecast_calibration(bt[1:3, ], sr)), 0)
})

test_that("a calibrated curve reaches a target early on its high edge and late on its low edge", {
  cal <- tibble::tibble(horizon_weeks = 4, low_offset = -10, high_offset = 10)
  curve <- tibble::tibble(date = as.Date("2030-01-01") + 7 * 0:40, e1rm = 100 + 0:40)
  cc <- calibrated_curve(curve, cal)
  r <- calibrated_reach(cc, 112)
  expect_true(r$early < as.Date("2030-01-01") + 7 * 12)       # the curve itself gets there in week 12
  expect_true(r$late > as.Date("2030-01-01") + 7 * 12)
  expect_true(is.na(calibrated_reach(cc, 500)$late))
})

source(testthat::test_path("..", "..", "R", "homogenise.R"))

# Synthetic vitals (invented): Fitbit up to the switch, Garmin from the day
# after, a slow trend through both, and a known device step.
fake_eras <- function(step = -6, scale = "additive", trend_per_year = -2, n = 400, seed = 3,
                      gap = 1L) {
  withr::with_seed(seed, {
    sw <- as.Date("2030-01-01")
    f <- sw - rev(seq_len(n))
    g <- sw + gap - 1L + seq_len(n) - 1L
    t <- as.numeric(c(f, g) - sw) / 365.25
    era <- rep(c("fitbit", "garmin"), each = n)
    base <- 55 + trend_per_year * t + rnorm(2 * n, 0, 1.5)
    value <- if (scale == "log") {
      exp(log(45) + 0.03 * t + rnorm(2 * n, 0, 0.12) - (era == "fitbit") * step)
    } else {
      base - (era == "fitbit") * step
    }
    tibble::tibble(date = c(f, g), era = era, value = value)
  })
}

test_that("the step is recovered, with the trend through the switch not counted as device", {
  d <- fake_eras(step = -6, trend_per_year = -2)
  s <- estimate_era_step(d, "additive", window_days = 180)
  expect_equal(s$step, -6, tolerance = 0.1)
  expect_lt(s$step_low, -6); expect_gt(s$step_high, -6)
  expect_equal(s$slope_per_year, -2, tolerance = 0.5)
  expect_equal(s$gap_days, 1L)
  expect_equal(s$sd_fitbit, 1.5, tolerance = 0.15)
  expect_equal(s$noise_garmin, 1.5, tolerance = 0.15)          # white noise: day-to-day = level SD
})

test_that("log scale: the step is a ratio", {
  d <- fake_eras(step = 0.15, scale = "log")
  s <- estimate_era_step(d, "log", window_days = 180)
  expect_equal(s$step, 0.15, tolerance = 0.2)
  expect_equal(s$sd_fitbit, 0.12, tolerance = 0.15)
})

test_that("one era missing or too short: no step", {
  d <- fake_eras()
  expect_true(is.na(estimate_era_step(dplyr::filter(d, era == "fitbit"))$step))
  short <- dplyr::filter(d, era == "fitbit" | date < as.Date("2030-01-10"))
  expect_true(is.na(estimate_era_step(short)$step))
})

test_that("steps for every metric in the spec; applied only where asked and the eras meet", {
  v <- dplyr::bind_rows(
    dplyr::mutate(fake_eras(), metric = "rhr"),
    dplyr::mutate(fake_eras(scale = "log", step = 0.1), metric = "hrv"),
    dplyr::mutate(fake_eras(gap = 60L), metric = "resp"),
    dplyr::mutate(fake_eras(), metric = "sleep_s")
  )
  s <- estimate_era_steps(v, reps = 100)
  expect_setequal(s$metric, homogenise_spec$metric)
  expect_true(all(s$applied[s$metric %in% c("rhr", "hrv")]))
  expect_false(s$applied[s$metric == "resp"])
  expect_match(s$why_not[s$metric == "resp"], "60 days apart")
  expect_false(s$applied[s$metric == "sleep_s"])
  expect_match(s$why_not[s$metric == "spo2"], "too few days")       # no data at all
  expect_match(s$why_not[s$metric == "sleep_s"], "evaluated only")
})

test_that("homogenised: Fitbit moved by the step, Garmin unchanged, originals untouched", {
  v <- dplyr::bind_rows(
    dplyr::mutate(fake_eras(), metric = "rhr"),
    dplyr::mutate(fake_eras(scale = "log", step = 0.1), metric = "hrv")
  )
  s <- estimate_era_steps(v, reps = 100)
  h <- homogenise_vitals(v, s)
  expect_equal(unique(h$era), "homogenised")
  expect_equal(nrow(h), nrow(v))
  key <- c("date", "metric", "era")
  j <- dplyr::inner_join(h, dplyr::rename(v, source_era = era, original = value),
                         by = c("date", "metric", "source_era"))
  st <- setNames(s$step, s$metric)
  g <- dplyr::filter(j, source_era == "garmin")
  expect_equal(g$value, g$original)
  expect_equal(g$value_low, g$original)
  f_rhr <- dplyr::filter(j, source_era == "fitbit", metric == "rhr")
  expect_equal(f_rhr$value, f_rhr$original + st[["rhr"]])
  f_hrv <- dplyr::filter(j, source_era == "fitbit", metric == "hrv")
  expect_equal(f_hrv$value, f_hrv$original * exp(st[["hrv"]]))
  expect_true(all(f_rhr$value_low <= f_rhr$value & f_rhr$value <= f_rhr$value_high))
})

test_that("the note names the move and its interval", {
  v <- dplyr::mutate(fake_eras(), metric = "rhr")
  s <- estimate_era_steps(v, reps = 100)
  row <- tibble::tibble(variable = "rhr", era = "homogenised", series_label = "Resting HR · homogenised",
                        unit = "bpm")
  expect_match(homogenised_note(row, s), "Fitbit values −[0-9.]+ bpm \\(95% interval")
  expect_null(homogenised_note(dplyr::mutate(row, era = "garmin"), s))
  expect_null(homogenised_note(row, NULL))
})

test_that("steps walked: from device_steps, Fitbit scaled onto Garmin by a ratio", {
  d <- fake_eras(step = -0.25, scale = "log")         # Fitbit counts e^0.25 ≈ 1.28× Garmin
  dev <- dplyr::transmute(d, date, era, steps = value * 150)
  v <- era_series(tibble::tibble(date = as.Date(character()), metric = character(),
                                 era = character(), value = numeric()), dev)
  expect_equal(unique(v$metric), "steps")
  s <- estimate_era_steps(v, reps = 100)
  st <- s[s$metric == "steps", ]
  expect_true(st$applied)
  expect_equal(st$step, -0.25, tolerance = 0.2)       # Garmin minus Fitbit, on the log scale
  h <- homogenise_vitals(v, s)
  f <- dplyr::filter(h, source_era == "fitbit")
  expect_equal(f$value, dev$steps[dev$era == "fitbit"] * exp(st$step))
  expect_equal(h$value[h$source_era == "garmin"], dev$steps[dev$era == "garmin"])   # Garmin as measured
})

test_that("e1RM onto the reference lift: variants divided by their ratio, the lift itself first", {
  fc <- list(exercises = list(bench = "Barbell Bench Press", squat = "Barbell Back Squat"),
             variants = list("Pause Barbell Bench Press" = list(lift = "bench", ratio = 0.9),
                             "Front Squat" = list(lift = "squat", ratio = 0.8, placeholder = TRUE)))
  ss <- tibble::tibble(
    date = as.Date("2030-01-01") + c(0, 0, 1, 2, 3, 3),
    lift = c("Barbell Bench Press", "Pause Barbell Bench Press", "Pause Barbell Bench Press",
             "Front Squat", "Barbell Back Squat", "Hack Squat"),
    e1rm = c(100, 99, 90, 80, 140, 200))
  h <- homogenise_e1rm(ss, fc)
  hb <- h[h$lift == "bench" & h$era == "homogenised", ]
  expect_equal(hb$value, c(100, 100))                    # day 1: the bench itself; day 2: 90 / 0.9
  expect_equal(hb$source, c("Barbell Bench Press", "Pause Barbell Bench Press"))
  expect_equal(h$value[h$lift == "bench" & h$era == "measured"], 100)   # measured: the lift only
  # A placeholder ratio and a variant without one are never converted
  hs <- h[h$lift == "squat", ]
  expect_equal(hs$value, c(140, 140))                    # measured and homogenised, 4 Jan only
  expect_false(any(hs$source %in% c("Front Squat", "Hack Squat")))
  expect_equal(nrow(homogenise_e1rm(ss, list())), 0)
})

test_that("the Vitals page's homogenised view: Fitbit's value, mean and band moved, era kept", {
  v <- tibble::tibble(date = as.Date("2030-01-01") + c(0, 0, 1, 1, 0), metric = c("rhr", "hrv", "rhr", "hrv", "spo2"),
                      era = c("fitbit", "fitbit", "garmin", "garmin", "fitbit"), value = c(60, 40, 50, 50, 95),
                      mean_7d = c(61, 41, 51, 51, 95), band_low = c(NA, 35, NA, 45, NA),
                      band_high = c(NA, 45, NA, 55, NA))
  st <- tibble::tibble(metric = c("rhr", "hrv", "spo2"), scale = c("additive", "log", "additive"),
                       applied = c(TRUE, TRUE, FALSE), step = c(-8, log(1.2), 2))
  h <- homogenise_vitals_view(v, st)
  expect_equal(h$era, v$era)                                   # still coloured by device
  expect_equal(h$value, c(52, 48, 50, 50, 95))                 # spo2: no applied step
  expect_equal(h$mean_7d[1:2], c(53, 41 * 1.2))
  expect_equal(h$band_low[2], 35 * 1.2)
  expect_equal(h$homogenised, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(homogenise_vitals_view(v, NULL)$value, v$value)

  # Flags drawn where the moved value is; sleep in hours moves by its step in hours
  f <- tibble::tibble(date = as.Date("2030-01-01"), variable = c("rhr", "sleep_h", "rhr"),
                      era = c("fitbit", "fitbit", "garmin"), value = c(70, 7, 55))
  st2 <- dplyr::bind_rows(st, tibble::tibble(metric = "sleep_s", scale = "additive", applied = TRUE, step = 1800))
  mf <- homogenise_flags_view(f, st2, c(rhr = "rhr", sleep_s = "sleep_h"), list(sleep_s = 1 / 3600))
  expect_equal(mf$value, c(62, 7.5, 55))
})

test_that("sleep: shares per night, the note in minutes, REM and awake moved", {
  v <- tibble::tibble(date = as.Date("2030-01-01") + c(0, 0, 0, 1, 1), era = "fitbit",
                      metric = c("sleep_s", "sleep_rem_s", "sleep_awake_s", "sleep_s", "sleep_awake_s"),
                      value = c(24000, 6000, 3000, 25200, 1800))
  sh <- sleep_shares(v)
  expect_equal(sh$value[sh$metric == "sleep_rem_pct"], 25)           # one night: the other has no stages
  expect_equal(sh$value[sh$metric == "sleep_awake_pct"], 100 * c(3000 / 27000, 1800 / 27000))
  expect_equal(vitals_metric_of(c("sleep_rem_h", "sleep_rem_pct", "rhr")), c("sleep_rem_s", "sleep_rem_pct", "rhr"))

  d <- dplyr::mutate(fake_eras(step = -0.25, scale = "log"), metric = "sleep_rem_s")   # Garmin scores less REM
  s <- estimate_era_steps(d, reps = 100)
  expect_true(s$applied[s$metric == "sleep_rem_s"])
  expect_true(all(c("sleep_awake_s", "sleep_rem_pct", "sleep_awake_pct") %in% s$metric[homogenise_spec$apply[match(s$metric, homogenise_spec$metric)]]))
  row <- tibble::tibble(variable = "sleep_rem_h", era = "homogenised", series_label = "REM sleep · homogenised", unit = "h")
  expect_match(homogenised_note(row, s), "Fitbit values × 0\\.[0-9]+ \\(95% interval")
  # An additive sleep step is shown in minutes
  s_add <- dplyr::mutate(s, scale = "additive", step = -1140, step_low = -1800, step_high = -600)
  expect_match(homogenised_note(row, s_add), "Fitbit values −19 min \\(95% interval −30 to −10\\)")
})

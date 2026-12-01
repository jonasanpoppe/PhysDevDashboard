# Data checks (R/data_flags.R) on synthetic series: a value far from the
# days around it is flagged with its reason, nothing is dropped.

source(testthat::test_path("..", "..", "R", "analytics.R"))
source(testthat::test_path("..", "..", "R", "data_flags.R"))

days <- as.Date("2030-01-01") + 0:59
series <- function(variable, values, era = "garmin") tibble::tibble(date = days, variable = variable, era = era, value = values)
noisy <- function(mean, sd, seed) withr::with_seed(seed, round(rnorm(length(days), mean, sd), 1))
vars <- tibble::tibble(variable = c("rhr", "steps", "trend_kg", "hrv"), agg = c("level", "level", "level", "level"),
                       kind = c("measurement", "measurement", "model output", "measurement"))

test_that("a spike in a sensor reading is flagged, with its typical value and why", {
  v <- noisy(52, 1.5, 1); v[30] <- 75
  f <- detect_data_flags(series("rhr", v), vars)
  expect_equal(f$date, days[30])
  expect_equal(f$value, 75)
  expect_gt(f$robust_z, 5)
  expect_match(f$detail, "75 against a typical 5[0-9.]+ \\(±14 days\\): [0-9.]+ robust SDs above")
  expect_false(f$reviewed)
})

test_that("noise alone, a few days of data, or a flat series: nothing flagged", {
  expect_equal(nrow(detect_data_flags(series("rhr", noisy(52, 1.5, 2)), vars)), 0)
  short <- series("rhr", noisy(52, 1.5, 3))[1:8, ]; short$value[4] <- 90
  expect_equal(nrow(detect_data_flags(short, vars)), 0)                  # under 10 neighbours: not judged
  expect_equal(nrow(detect_data_flags(series("rhr", rep(50, 60)), vars)), 0)   # flat: nothing far from it
})

test_that("whole-number readings: the spread is at least one step, so their days are judged", {
  expect_equal(reading_resolution(c(14, 15, 15, 16)), 1)
  expect_equal(reading_resolution(c(14.2, 14.5, 15)), 0.1)
  expect_equal(reading_resolution(c(95.83, 96.1)), 0.01)
  expect_equal(reading_resolution(c(1 / 3, 2 / 3)), 0)                    # finer than 3 decimals: no floor
  # Breathing rate read in whole breaths: MAD 0 on most days (14 most of the time)
  v <- rep(14, 60); v[c(5, 18, 41)] <- 15; v[30] <- 21; v[50] <- 16
  sc <- score_data_checks(series("resp", v), tibble::tibble(variable = "resp", agg = "level", kind = "measurement"))
  expect_false(anyNA(sc$robust_z))                                       # every day judged
  expect_true(all(sc$scale >= 1))
  f <- detect_data_flags(series("resp", v), tibble::tibble(variable = "resp", agg = "level", kind = "measurement"))
  expect_equal(f$date, days[30])                                         # 7 steps off: flagged; 2 steps: not
})

test_that("only the configured sensor readings, each era on its own; derived and model series left out", {
  v <- noisy(52, 1.5, 4); v[30] <- 75
  d <- dplyr::bind_rows(series("rhr", v, "homogenised"), series("trend_kg", v, "all"), series("steps", v * 200, "garmin"))
  expect_equal(nrow(detect_data_flags(d, vars)), 0)
  eras <- dplyr::bind_rows(series("rhr", v, "fitbit"), series("rhr", noisy(48, 1.5, 5), "garmin"))
  expect_equal(detect_data_flags(eras, vars)$era, "fitbit")
  s <- utils::modifyList(data_check_defaults, list(variables = "hrv"))
  expect_equal(nrow(detect_data_flags(series("rhr", v), vars, settings = s)), 0)
})

test_that("the scored series carries the band a flag lies outside", {
  v <- noisy(52, 1.5, 7); v[30] <- 75
  sc <- score_data_checks(series("rhr", v), vars)
  expect_equal(nrow(sc), 60)
  day <- sc[sc$date == days[30], ]
  expect_gt(day$value, day$high)
  expect_true(all(sc$low[-30] <= sc$value[-30] & sc$value[-30] <= sc$high[-30], na.rm = TRUE))
  expect_equal(detect_data_flags(scored = sc)$date, days[30])     # flags from the scores alone
  st <- score_data_checks(series("steps", v * 200), vars)              # steps: only the not-worn floor
  expect_equal(unique(st$check), "not_worn")
  expect_equal(nrow(detect_data_flags(scored = st)), 0)
})

test_that("intake: a day under half the typical, and a day with nothing logged, flagged with why; the band one-sided", {
  v <- noisy(2300, 120, 8); v[20] <- 900; v[40] <- 0; v[45] <- 1500   # 1500: about 65%, kept
  d <- series("kcal", v, "all")
  sc <- score_data_checks(d, vars)
  expect_true(all(sc$check == "intake"))
  expect_true(all(is.na(sc$high)))
  f <- detect_data_flags(scored = sc)
  expect_equal(f$date, days[c(40, 20)])
  expect_equal(f$rule, c("nothing logged", "underreported intake"))
  expect_match(f$detail[2], "^900 kcal against a typical 2,[0-9]{3} \\(±14 days\\): [0-9]+% of it, below 50%")
  expect_match(f$detail[1], "nothing logged that day")
  # One function for Data checks and the Weight page
  expect_equal(underreported_intake(d$date, d$value)$underreported, days %in% days[c(20, 40)])
  off <- utils::modifyList(data_check_defaults, list(intake_share = NULL))
  expect_equal(nrow(score_data_checks(d, vars, off)), 0)
  expect_error(data_check_settings(list(data_checks = list(intake_share = 2))), "intake_share")
})

test_that("the device not worn: a day under the steps floor, a night under the sleep floor, each era on its own", {
  st <- noisy(8000, 1500, 9); st[10] <- 300; st[30] <- 1500       # 1500: a quiet day, kept
  sl <- noisy(7.5, 0.6, 10); sl[50] <- 1.2
  d <- dplyr::bind_rows(series("steps", st, "fitbit"), series("sleep_h", sl, "garmin"))
  sc <- score_data_checks(d, vars)
  expect_setequal(unique(sc$check), "not_worn")
  f <- detect_data_flags(scored = sc)
  expect_equal(f$date, days[c(50, 10)])
  expect_equal(unique(f$rule), "device not worn")
  expect_match(f$detail[f$variable == "steps"], "^300 steps, under 1,000: the device was most likely not worn")
  expect_match(f$detail[f$variable == "sleep_h"], "^1.2 h of sleep recorded, under 2.0: most likely a partial record")
  expect_equal(device_not_worn("steps", c(300, 1500, NA)), c(TRUE, FALSE, FALSE))
  # A floor switched off; a floor for a variable without a rule: an error
  s <- utils::modifyList(data_check_defaults, list(not_worn = list(sleep_h = NULL)))
  expect_equal(unique(detect_data_flags(scored = score_data_checks(d, vars, s), settings = s)$variable), "steps")
  expect_error(data_check_settings(list(data_checks = list(not_worn = list(hrv = 20)))), "not_worn")
})

test_that("a reviewed flag stays listed, marked with its note", {
  v <- noisy(52, 1.5, 6); v[30] <- 75
  rv <- tibble::tibble(date = days[30], variable = "rhr", era = "garmin", note = "ill")
  f <- detect_data_flags(series("rhr", v), vars, reviewed = rv)
  expect_true(f$reviewed)
  expect_equal(f$note, "ill")
})

test_that("settings from config/app.yml, checked; the example's reviewed file reads", {
  ex <- yaml::read_yaml(testthat::test_path("..", "..", "config", "app.example.yml"))
  s <- data_check_settings(ex)
  expect_equal(s$robust_z, 5)
  expect_true("rhr" %in% s$variables)
  expect_error(data_check_settings(list(data_checks = list(robust_z = -1))), "robust_z > 0")
  r <- read_reviewed_flags(testthat::test_path("..", "..", "config", "data_flags_reviewed.example.csv"))
  expect_named(r, c("date", "variable", "era", "note"))
  expect_equal(nrow(read_reviewed_flags(file.path(tempdir(), "none.csv"))), 0)
})

test_that("a review from the app adds a line, an undo removes it, the rest stays", {
  path <- file.path(withr::local_tempdir(), "reviewed.csv")
  add_reviewed_flag(path, as.Date("2030-01-05"), "rhr", "garmin", "ill\nthat week")
  add_reviewed_flag(path, "2030-01-09", "hrv", "fitbit")
  r <- read_reviewed_flags(path)
  expect_equal(nrow(r), 2)
  expect_equal(r$note, c("ill that week", NA))
  add_reviewed_flag(path, "2030-01-05", "rhr", "garmin", "a new note")   # once per flag, the newest note
  expect_equal(read_reviewed_flags(path)$note[1], "a new note")
  remove_reviewed_flag(path, "2030-01-05", "rhr", "garmin")
  expect_equal(read_reviewed_flags(path)$variable, "hrv")
  expect_false(file.exists(paste0(path, ".tmp")))
})

test_that("a page's flags: its variables in its period, newest first", {
  f <- tibble::tibble(date = as.Date("2030-01-01") + c(0, 10, 20, 30), variable = c("rhr", "rhr", "hrv", "kcal"),
                      era = "garmin")
  v <- flags_in_view(f, c("rhr", "hrv"), from = as.Date("2030-01-05"))
  expect_equal(v$date, as.Date("2030-01-01") + c(20, 10))
  expect_equal(nrow(flags_in_view(f, "steps")), 0)
  expect_null(flags_in_view(NULL, "rhr"))
})

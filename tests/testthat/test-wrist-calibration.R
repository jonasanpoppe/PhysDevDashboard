source(testthat::test_path("..", "..", "R", "common.R"))
source(testthat::test_path("..", "..", "R", "strava_streams.R"))
source(testthat::test_path("..", "..", "R", "wrist_calibration.R"))

# Invented rides: a strap ride's stream (1 Hz, `hr` bpm) and the watch's
# readings once a minute during it, `wrist_minus` bpm below the strap.
fake_strap_ride <- function(dir, id, start, hr = 140, secs = 1200) {
  jsonlite::write_json(list(time = list(data = 0:(secs - 1)), heartrate = list(data = rep(hr, secs))),
                       file.path(dir, paste0(id, ".json")), auto_unbox = TRUE)
  tibble::tibble(activity_id = id, date = as.Date(start), start_utc = as.POSIXct(start, tz = "UTC"),
                 sport_type = "Ride", device_name = "Bike Computer")
}

eras <- list("Bike Computer" = "chest_strap", "Watch" = "wrist")
settings <- list(reference_era = "chest_strap", calibrated_era = "wrist", strap_window_s = 180)

test_that("pairs: wrist readings inside strap rides, against the strap's trailing mean", {
  dir <- withr::local_tempdir()
  starts <- c("2030-05-01 08:00:00", "2030-05-08 08:00:00", "2030-05-15 08:00:00")
  acts <- purrr::map2(as.character(1:3), starts, \(i, s) fake_strap_ride(dir, i, s, hr = 130 + 5 * as.integer(i))) %>%
    dplyr::bind_rows() %>%
    # A wrist-era ride is never a reference
    dplyr::bind_rows(tibble::tibble(activity_id = "9", date = as.Date("2030-05-02"),
                                    start_utc = as.POSIXct("2030-05-02 08:00:00", tz = "UTC"),
                                    sport_type = "Ride", device_name = "Watch"))
  t0 <- as.numeric(acts$start_utc[1:3])
  wrist <- purrr::map2(t0, 130 + 5 * (1:3), \(t, h) tibble::tibble(time_utc = t + seq(60, 1140, by = 60), hr = h - 2)) %>%
    dplyr::bind_rows()
  p <- wrist_strap_pairs(list.files(dir, full.names = TRUE), acts, wrist, eras, settings)
  # 60 s in: under half the 180 s window; from 120 s on, every reading
  expect_equal(nrow(p), 3 * length(seq(120, 1140, by = 60)))
  expect_equal(unique(p$activity_id), c("1", "2", "3"))
  expect_true(all(p$wrist - p$strap_mean == -2))

  cal <- calibrate_wrist(p, upper = c(132, 147, 154, 164, 168, 173), settings, boot = 200)
  expect_equal(cal$calibration$offset, -2)
  expect_equal(c(cal$calibration$offset_low, cal$calibration$offset_high), c(-2, -2))
  expect_equal(cal$calibration$n_rides, 3L)
  expect_equal(sum(cal$zone_check$strap), 1)
  # Strap 135 and 140 are zone 2; the wrist reads 133 and 138: still zone 2
  expect_equal(cal$calibration$zone2_read_lower, 0)
  expect_equal(cal$zone_check$wrist_moved, cal$zone_check$strap)

  note <- sensor_note(list(series_label = "Time in Zone 2"), cal$calibration)
  expect_match(note, "on 3 rides")
  expect_match(note, "within 2 bpm")
  expect_match(note, "0% of the strap's zone 2 time")
})

test_that("calibration: fewer than three rides gives no offset; no readings, a plain note", {
  p <- tibble::tibble(activity_id = c("1", "2"), date = as.Date("2030-05-01"), time_utc = 1:2,
                      wrist = 120, strap = 125, strap_mean = 125)
  cal <- calibrate_wrist(p, upper = c(132, 147, 154, 164, 168, 173), settings, boot = 50)
  expect_true(is.na(cal$calibration$offset))
  expect_true(all(is.na(cal$zone_check$wrist_moved)))
  expect_match(sensor_note(list(series_label = "Z2"), NULL), "not comparable minute for minute")
})

test_that("monitoring readings: only the named watch, one per second", {
  f <- withr::local_tempfile(fileext = ".csv.gz")
  con <- gzfile(f, "w")
  writeLines(c("time_utc,hr,product", "100,60,watch", "100,60,watch", "160,0,watch", "220,62,bike"), con)
  close(con)
  w <- load_monitoring_hr(f, "watch")
  expect_equal(w$time_utc, 100)
  expect_equal(nrow(load_monitoring_hr(character(), "watch")), 0)
  expect_equal(nrow(load_monitoring_hr(f, NA_character_)), 0)
})

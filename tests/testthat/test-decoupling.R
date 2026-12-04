source(testthat::test_path("..", "..", "R", "power_model.R"))
source(testthat::test_path("..", "..", "R", "assign_bikes.R"))
source(testthat::test_path("..", "..", "R", "decoupling.R"))

# A synthetic ride (invented): 25 km north and back on the flat at a steady
# 200 W and 140 bpm, into a north wind of 6 m/s at 10 m on the way out, of
# which 0.3 reaches the rider. With that fraction, power per beat is the
# same in both halves; in still air, the headwind half reads as less power.
synthetic_ride <- function(dir, id = "1", wind_ms = 6, fraction = 0.3, mass = 95, wind_cells = NULL,
                           wind_value = wind_ms) {
  pw <- power_settings()
  speed_for <- function(hw) stats::uniroot(function(v) 0.97 * 200 - v * (mass * 9.81 * 0.006 +
                                             0.5 * 1.2 * 0.45 * (v + hw)^2), c(1, 20))$root
  v_out <- speed_for(fraction * wind_ms); v_back <- speed_for(-fraction * wind_ms)
  n_out <- round(25000 / v_out); n_back <- round(25000 / v_back)
  v <- c(rep(v_out, n_out), rep(v_back, n_back))
  dist <- cumsum(v)
  lat <- ifelse(seq_along(v) <= n_out, dist, 2 * 25000 - dist) / 111320
  n <- length(v)
  hr <- 140 + withr::with_seed(1, stats::rnorm(n, 0, 2))
  stream <- list(time = list(data = seq_len(n) - 1), latlng = list(data = cbind(lat, 0)),
                 distance = list(data = dist), velocity_smooth = list(data = v), heartrate = list(data = hr),
                 grade_smooth = list(data = rep(0, n)), moving = list(data = rep(TRUE, n)))
  dir.create(file.path(dir, "streams"), showWarnings = FALSE)
  dir.create(file.path(dir, "weather"), showWarnings = FALSE)
  jsonlite::write_json(stream, file.path(dir, "streams", paste0(id, ".json")), digits = NA)
  cells <- wind_cells %||% unique(round(round(lat / 0.1) * 0.1, 4))
  hourly <- list(wind_speed_10m = rep(wind_value, 48), wind_direction_10m = rep(0, 48),
                 temperature_2m = rep(15, 48), surface_pressure = rep(1013.25 * 1.2 / (101325 / (287.05 * 288.15)), 48),
                 precipitation = rep(0, 48))
  weather <- list(cells = lapply(cells, function(la) c(la, 0)), dates = c("2030-06-01", "2030-06-02"),
                  response = lapply(cells, function(la) list(hourly = hourly)))
  jsonlite::write_json(weather, file.path(dir, "weather", paste0(id, ".json")), auto_unbox = TRUE, digits = NA)
  invisible(n)
}

start <- as.POSIXct("2030-06-02 08:00:00", tz = "UTC")

test_that("with the right wind fraction a steady ride doesn't decouple; in still air it does", {
  dir <- withr::local_tempdir()
  synthetic_ride(dir)
  s <- decoupling_settings(list(warmup_min = 0))
  rs <- ride_seconds(file.path(dir, "streams", "1.json"), read_ride_weather(file.path(dir, "weather", "1.json")), start)
  expect_type(rs, "list")
  out <- ride_decoupling(rs, 95, 140, power_settings(), s)
  expect_lt(abs(out$row$decoupling), 1)              # fraction 0.3: steady
  expect_lt(out$row$decoupling_still, -5)            # still air: the headwind half looks weaker
  # Of the fractions, 0.3 decouples least
  f <- out$fractions
  expect_equal(f$fraction[which.min(abs(f$decoupling))], 0.3)
  # The wind turns from head to tail: the second half has less headwind
  expect_lt(out$row$headwind10_rise_ms, -5)
  expect_false(out$row$wet)
  expect_equal(out$row$temp_c, 15)
})

test_that("the data check: no weather, a cell missing, a value out of range", {
  dir <- withr::local_tempdir()
  synthetic_ride(dir, "1")
  expect_equal(ride_seconds(file.path(dir, "streams", "1.json"), NULL, start), "no weather file (just fetch-weather)")
  synthetic_ride(dir, "2", wind_cells = 0)
  expect_equal(ride_seconds(file.path(dir, "streams", "2.json"), read_ride_weather(file.path(dir, "weather", "2.json")), start),
               "weather misses part of the route")
  synthetic_ride(dir, "3", wind_value = 99)
  expect_equal(ride_seconds(file.path(dir, "streams", "3.json"), read_ride_weather(file.path(dir, "weather", "3.json")), start),
               "weather value out of range")
  # A ride after the hours fetched
  late <- as.POSIXct("2030-06-03 20:00:00", tz = "UTC")
  expect_equal(ride_seconds(file.path(dir, "streams", "1.json"), read_ride_weather(file.path(dir, "weather", "1.json")), late),
               "weather misses hours of the ride")
})

test_that("build_decoupling: rides on another bike or without weather are listed with the reason", {
  dir <- withr::local_tempdir()
  synthetic_ride(dir, "1"); synthetic_ride(dir, "2")
  long <- tibble::tibble(activity_id = c("1", "2", "3"), date = as.Date("2030-06-02"), year = 2030L,
                         km = 50, ref_hr = 140)
  acts <- tibble::tibble(activity_id = c("1", "2", "3"), start_utc = start, gear_id = c("g1", "g2", "g1"))
  bikes <- tibble::tibble(bike_id = c("roadie", "crosser"), strava_gear_id = c("g1", "g2"), assign = "gear",
                          valid_from = NA, valid_to = NA, mass_kg = c(8, 12), lowest_gear_m = 2)
  weights <- tibble::tibble(date = as.Date("2030-05-30"), trend_kg = 85)
  s <- decoupling_settings(list(warmup_min = 0), list(bike_ids = "roadie"))
  out <- build_decoupling(long, acts, bikes, NULL, weights, list(), s,
                          stream_dir = file.path(dir, "streams"), weather_dir = file.path(dir, "weather"))
  r <- out$rides
  expect_equal(r$used, c(TRUE, FALSE, FALSE))
  expect_equal(r$reason[2], "another bike (decoupling.bike_ids)")
  expect_equal(r$reason[3], "no stream file")
  expect_lt(abs(r$decoupling[1]), 1)                   # rider 85 + bike 8 + kit 2 = the ride's 95 kg
  expect_equal(nrow(out$fractions), length(s$fractions))
  expect_equal(out$seasons$n, 1L)
  expect_true(all(is.na(out$checks$estimate)))         # too few rides for a check
})

library(dplyr)

# Riding: rides from Strava (the system of record for rides), distance
# against the year's target, and time in the training plan's heart-rate
# bands per ride. Targets: riding in config/goals.yml; bands: plan_bands in
# config/athlete.yml.

build_rides <- function(activities, ride_types = RIDE_TYPES) {
  activities %>%
    filter(sport_type %in% ride_types) %>%
    transmute(activity_id = as.character(activity_id), date = as.Date(date),
              year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m")),
              weekday = as.integer(format(date, "%u")), name, sport_type,
              km = distance_m / 1000, moving_h = moving_s / 3600, elev_m = elev_gain_m,
              avg_kmh = if_else(moving_s > 0, distance_m / moving_s * 3.6, NA_real_)) %>%
    arrange(date)
}

# Cumulative km per year by day of year, and the target's straight pace.
rides_cumulative <- function(rides) {
  rides %>%
    mutate(doy = as.integer(format(date, "%j"))) %>%
    arrange(date) %>%
    mutate(km_cum = cumsum(km), .by = year) %>%
    select(year, date, doy, km_cum)
}

# Seconds per ride in each plan band, from the HR histogram (seconds at each
# bpm). Bands are inclusive ranges; above_cap = above the sweet-spot cap.
# Descriptive zones (hr_zones) are a separate set; never mixed. hr_era: the
# heart-rate sensor era of the recording device (hr_device_eras in
# config/athlete.yml; hr_era_of() in R/fitness_model.R), "unknown" without.
build_plan_bands <- function(histogram, rides, bands, activities = NULL, eras = NULL) {
  inside <- function(hr, r) hr >= r[[1]] & hr <= r[[2]]
  dev <- if (is.null(activities)) tibble(activity_id = character(), device_name = character()) else
    activities %>% transmute(activity_id = as.character(activity_id), device_name)
  histogram %>%
    mutate(activity_id = as.character(activity_id)) %>%
    inner_join(rides %>% transmute(activity_id = as.character(activity_id), date), by = "activity_id") %>%
    left_join(dev, by = "activity_id") %>%
    mutate(hr_era = hr_era_of(device_name, eras %||% list())) %>%
    summarise(
      .by = c(activity_id, date, hr_era),
      z2_s = sum(seconds[inside(hr, bands$z2)]),
      sweet_spot_s = sum(seconds[inside(hr, bands$sweet_spot)]),
      above_cap_s = sum(seconds[hr > bands$sweet_spot_cap]),
      hr_s = sum(seconds)
    ) %>%
    arrange(date)
}

write_riding_tables <- function(rides, plan_bands, goal, bands = NULL, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "strava_rides", rides, overwrite = TRUE)
  DBI::dbWriteTable(con, "strava_plan_bands", plan_bands, overwrite = TRUE)
  targets <- tibble(year = as.integer(names(goal$annual_km %||% list())),
                    target_km = unlist(goal$annual_km %||% list()))
  DBI::dbWriteTable(con, "riding_targets", targets, overwrite = TRUE)
  DBI::dbWriteTable(con, "riding_benchmark",
                    tibble(benchmark_climb = goal$benchmark_climb %||% NA_character_), overwrite = TRUE)
  if (!is.null(bands)) {
    DBI::dbWriteTable(con, "riding_plan_bands", tibble(
      z2_low = bands$z2[[1]], z2_high = bands$z2[[2]], ss_low = bands$sweet_spot[[1]],
      ss_high = bands$sweet_spot[[2]], cap = bands$sweet_spot_cap), overwrite = TRUE)
  }
  message("✓ riding tables written (", nrow(rides), " rides)")
  invisible(TRUE)
}

# Long rides at the same heart rate: is the speed per heartbeat higher, and
# does that hold on longer and hillier rides? Rides of min_km or more with
# an average heart rate, one heart-rate era only (era; the strap by default:
# wrist and strap read differently, eras are never mixed). A model:
#
#   avg_kmh ~ avg_hr + m_per_km + log(km) + year
#
# Per ride, kmh_at_ref: its speed moved to the reference heart rate (the
# median average of these rides, to 5 bpm) with the fitted slope; the
# distance and the climbing (total, elev_m, and per km) are left as they
# were, so a figure can set the speed against them. A model output: speed is not power (wind, stops, the
# bike move it), and the slope is an estimate. terms: the coefficients with
# 95% intervals (year terms against the first year).
long_ride_efficiency <- function(rides, activities, eras, min_km = 50, era = "chest_strap") {
  d <- rides %>%
    inner_join(activities %>% transmute(activity_id = as.character(activity_id), avg_hr, device_name),
               by = "activity_id") %>%
    mutate(hr_era = hr_era_of(device_name, eras %||% list()), m_per_km = elev_m / km) %>%
    filter(km >= min_km, hr_era == era, !is.na(avg_hr), avg_hr > 0, !is.na(avg_kmh))
  empty <- list(rides = tibble(activity_id = character(), date = as.Date(character()), year = integer(),
                               km = numeric(), elev_m = numeric(), m_per_km = numeric(), avg_hr = numeric(), avg_kmh = numeric(),
                               kmh_at_ref = numeric(), ref_hr = numeric(), hr_era = character()),
                terms = tibble(term = character(), estimate = numeric(), ci_low = numeric(), ci_high = numeric()))
  if (nrow(d) < 8) return(empty)
  years <- sort(unique(d$year))
  d <- mutate(d, season = factor(year, levels = years))
  formula <- if (length(years) > 1) avg_kmh ~ avg_hr + m_per_km + log(km) + season
             else avg_kmh ~ avg_hr + m_per_km + log(km)
  fit <- lm(formula, data = d)
  ref <- 5 * round(stats::median(d$avg_hr) / 5)
  ci <- suppressWarnings(stats::confint(fit))
  list(
    rides = d %>%
      transmute(activity_id, date, year, km, elev_m, m_per_km, avg_hr, avg_kmh,
                kmh_at_ref = avg_kmh + coef(fit)[["avg_hr"]] * (ref - avg_hr), ref_hr = ref, hr_era) %>%
      arrange(date),
    terms = tibble(term = names(coef(fit)), estimate = unname(coef(fit)),
                   ci_low = unname(ci[, 1]), ci_high = unname(ci[, 2]))
  )
}

write_long_ride_tables <- function(lr, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "strava_long_rides", lr$rides, overwrite = TRUE)
  DBI::dbWriteTable(con, "strava_long_ride_terms", lr$terms, overwrite = TRUE)
  message("✓ long rides at the same heart rate: ", nrow(lr$rides), " rides")
  invisible(TRUE)
}

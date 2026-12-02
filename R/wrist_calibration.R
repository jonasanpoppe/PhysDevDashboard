library(dplyr)

# Wrist heart rate against the chest strap (Milestone 1.2: Cross-device, A). Time in the
# plan's bands is counted per heart-rate era (build_plan_bands(),
# R/riding.R); a wrist sensor reads differently from a strap, so the eras
# can't be compared as they are.
#
# No ride was recorded by both. But the watch measures wrist heart rate all
# day (its monitoring files, about one reading a minute, extracted from the
# Garmin export by python/extract_garmin_monitoring_hr.py), also while the
# bike computer records a strap ride. Each such reading is set against the
# strap's mean over the `strap_window_s` seconds before it: a monitoring
# reading behaves like an average of the last few minutes, and the strap's
# trailing mean over about three minutes is what it matches best.
#
# The offset is the median of wrist − strap over all readings, with a
# bootstrap interval over rides (readings within a ride aren't independent).
# The median, because a wrist that loses contact reads far too low for a
# moment; the mean is reported beside it.
#
# Not applied. On the owner's data the level agrees (offset under 1 bpm)
# and the difference is scatter: the wrist loses contact now and then and
# reads far low, and wobbles a few bpm otherwise, which moves time between
# zones; an offset can't fix that. So time in the plan's bands stays one
# series, each ride counted as its sensor read it and coloured by its
# heart-rate era (analytics_daily's `source`), with this calibration as the
# reason it isn't comparable minute for minute. The zone check (shares of
# time per zone: strap, wrist, wrist moved by the offset) and the share of
# the strap's zone 2 time the wrist puts lower are the evidence.
#
# These are monitoring readings, not an activity recording, and one watch:
# the other wrist eras (borrowed_by) are assumed to read alike.
#
# settings: hr_calibration in config/athlete.yml.

hr_calibration_defaults <- list(monitoring_product = NA_character_, reference_era = "chest_strap",
                                calibrated_era = NA_character_, borrowed_by = list(),
                                strap_window_s = 180, max_gap_s = 5)

hr_calibration_settings <- function(settings) {
  utils::modifyList(hr_calibration_defaults, settings %||% list())
}

# The watch's readings (time_utc in Unix seconds, hr), from the landing files.
load_monitoring_hr <- function(paths, product) {
  empty <- tibble(time_utc = numeric(), hr = numeric())
  if (!length(paths) || is.na(product)) return(empty)
  purrr::map(paths, \(p) readr::read_csv(p, col_types = "ddc", progress = FALSE)) %>%
    purrr::list_rbind() %>%
    filter(product == !!product, hr > 0) %>%
    distinct(time_utc, .keep_all = TRUE) %>%
    transmute(time_utc, hr) %>%
    arrange(time_utc)
}

# Each wrist reading inside a reference-era ride, beside the strap's value
# then (strap) and its mean over the window before it (strap_mean). A reading
# counts when the strap recorded within max_gap_s of it and over at least
# half the window.
wrist_strap_pairs <- function(stream_paths, activities, wrist, eras, settings = list()) {
  s <- hr_calibration_settings(settings)
  empty <- tibble(activity_id = character(), date = as.Date(character()), time_utc = numeric(),
                  wrist = numeric(), strap = numeric(), strap_mean = numeric())
  if (!nrow(wrist)) return(empty)
  rides <- activities %>%
    filter(sport_type %in% RIDE_TYPES, hr_era_of(device_name, eras %||% list()) == s$reference_era,
           !is.na(start_utc)) %>%
    transmute(activity_id = as.character(activity_id), date = as.Date(date),
              start = as.numeric(as.POSIXct(start_utc, tz = "UTC")))
  paths <- stream_paths[sub("\\.json$", "", basename(stream_paths)) %in% rides$activity_id]
  out <- purrr::map(paths, function(p) {
    st <- jsonlite::read_json(p, simplifyVector = TRUE)
    if (is.null(st$heartrate) || is.null(st$time)) return(NULL)
    r <- rides[rides$activity_id == sub("\\.json$", "", basename(p)), ]
    ok <- !is.na(st$heartrate$data)
    u <- r$start + as.numeric(st$time$data)[ok]
    h <- as.numeric(st$heartrate$data)[ok]
    if (length(u) < 2) return(NULL)
    w <- wrist[wrist$time_utc >= min(u) & wrist$time_utc <= max(u), ]
    if (!nrow(w)) return(NULL)
    cs <- c(0, cumsum(h))
    hi <- findInterval(w$time_utc, u)                     # last strap sample at or before
    lo <- findInterval(w$time_utc - s$strap_window_s, u)
    n <- hi - lo
    keep <- hi > 0 & n >= s$strap_window_s / 2 & (w$time_utc - u[pmax(hi, 1)]) <= s$max_gap_s
    if (!any(keep)) return(NULL)
    tibble(activity_id = r$activity_id, date = r$date, time_utc = w$time_utc[keep], wrist = w$hr[keep],
           strap = h[hi[keep]], strap_mean = (cs[hi[keep] + 1] - cs[lo[keep] + 1]) / n[keep])
  })
  bind_rows(empty, purrr::list_rbind(purrr::compact(out))) %>% arrange(time_utc)
}

# The offset with its interval, the readings by level, and the zone check.
# upper: the upper bounds of zones 1-6 (hr_zones$upper_bpm$ride).
calibrate_wrist <- function(pairs, upper, settings = list(), boot = 2000, seed = 1) {
  s <- hr_calibration_settings(settings)
  p <- mutate(pairs, diff = wrist - strap_mean)
  rides <- unique(p$activity_id)
  enough <- length(rides) >= 3
  ci <- if (!enough) c(NA_real_, NA_real_) else {
    by_ride <- split(p$diff, p$activity_id)
    b <- withr::with_seed(seed, replicate(boot, stats::median(unlist(by_ride[sample(rides, replace = TRUE)]))))
    unname(stats::quantile(b, c(0.025, 0.975)))
  }
  calibration <- tibble(
    product = s$monitoring_product, reference_era = s$reference_era, calibrated_era = s$calibrated_era,
    borrowed_by = paste(unlist(s$borrowed_by), collapse = ", "), strap_window_s = s$strap_window_s,
    n_readings = nrow(p), n_rides = length(rides),
    first_ride = if (nrow(p)) min(p$date) else as.Date(NA), last_ride = if (nrow(p)) max(p$date) else as.Date(NA),
    offset = if (enough) stats::median(p$diff) else NA_real_, offset_low = ci[[1]], offset_high = ci[[2]],
    mean_offset = if (enough) mean(p$diff) else NA_real_,
    sd_reading = if (nrow(p) > 1) stats::sd(p$diff) else NA_real_,
    correlation = if (nrow(p) > 2) stats::cor(p$wrist, p$strap_mean) else NA_real_)

  breaks <- c(-Inf, 110, 130, 150, 170, Inf)
  by_level <- p %>%
    mutate(level = cut(strap_mean, breaks, labels = c("below 110", "110–130", "130–150", "150–170", "above 170"))) %>%
    summarise(.by = level, n = n(), median_diff = stats::median(diff)) %>%
    arrange(level) %>%
    mutate(level = as.character(level))

  zone <- function(hr) findInterval(hr - 1e-9, upper) + 1L
  share <- function(hr) as.numeric(table(factor(zone(hr), seq_len(length(upper) + 1)))) / max(length(hr), 1)
  k <- calibration$offset
  # Of the strap's zone 2 readings, the share the wrist puts in a lower zone
  z2 <- zone(p$strap_mean) == 2
  calibration$zone2_read_lower <- if (enough && any(z2)) mean(zone(p$wrist[z2]) < 2) else NA_real_
  zone_check <- tibble(zone = seq_len(length(upper) + 1), strap = share(p$strap_mean), wrist = share(p$wrist),
                       wrist_moved = if (is.na(k)) NA_real_ else share(p$wrist - k))
  list(calibration = calibration, by_level = by_level, zone_check = zone_check)
}

write_wrist_calibration_tables <- function(calibration, pairs, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "hr_wrist_calibration", calibration$calibration, overwrite = TRUE)
  DBI::dbWriteTable(con, "hr_wrist_by_level", calibration$by_level, overwrite = TRUE)
  DBI::dbWriteTable(con, "hr_wrist_zone_check", calibration$zone_check, overwrite = TRUE)
  DBI::dbWriteTable(con, "hr_wrist_pairs", pairs, overwrite = TRUE)
  cal <- calibration$calibration
  message(sprintf("✓ wrist calibration: %d readings on %d rides, offset %s bpm", cal$n_readings, cal$n_rides,
                  format(round(cal$offset, 1))))
  invisible(TRUE)
}

# One line for the app under a series coloured by sensor: why its sensors
# aren't comparable minute for minute. s: one analytics series row (its
# series_label); cal: hr_wrist_calibration (NULL or empty without the
# watch's readings).
sensor_note <- function(s, cal = NULL) {
  lead <- sprintf("%s: one series, coloured by the heart-rate sensor that recorded each ride.", s$series_label)
  if (is.null(cal) || !nrow(cal) || is.na(cal$offset)) {
    return(paste(lead, "Wrist sensors and the chest strap read differently: not comparable minute for minute."))
  }
  sprintf(paste("%s Checked against the chest strap on %d rides (the watch's all-day readings during them):",
                "the level agrees within %s bpm, but the wrist puts %d%% of the strap's zone 2 time in a lower",
                "zone (it loses contact now and then and scatters otherwise), so wrist and strap aren't comparable",
                "minute for minute. Other wrist sensors are assumed to read alike."),
          lead, cal$n_rides, format(ceiling(max(abs(c(cal$offset, cal$offset_low, cal$offset_high))) * 10) / 10),
          round(100 * cal$zone2_read_lower))
}

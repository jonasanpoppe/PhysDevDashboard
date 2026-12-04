library(dplyr)

# Aerobic decoupling of the long rides, and their flat speed at the same
# heart rate, from the per-second streams and the weather along the ride
# (python/fetch_weather.py, docs/sources.md "Weather").
#
# Decoupling: estimated power per heartbeat in the first half of the moving
# time against the second, after a warm-up:
#
#   decoupling = (P/HR first half - P/HR second half) / (P/HR first half), %
#
# positive: less power per beat later in the ride. Power per second from the
# physics of R/power_model.R (gravity, rolling, air, acceleration), with the
# air speed the ride speed plus the headwind:
#
#   headwind = wind_fraction x wind at 10 m x cos(wind from - heading)
#
# and the air density from the hour's temperature and pressure. Without the
# wind, a ride out into the wind and home with it reads as decoupled; the
# wind at 10 m is stronger than at rider height (hedges, buildings), hence
# wind_fraction. The fractions table holds every ride's decoupling for a
# range of fractions: the one that leaves no link with the headwind
# difference between the halves, and the least spread, is the one to set.
# Estimated power is a model output, not a measurement (no power meter).
#
# Flat speed at the reference heart rate: on flat stretches (|grade| under
# flat_grade_pct over the last smooth_s), speed against heart rate hr_lag_s
# later (it lags the effort), in blocks of block_s, a straight line per
# ride, read at ref_hr (the long rides' reference, R/riding.R). Speed, not
# power: no model, but wind and drafting move it.
#
# The data check: a ride is left out, with its reason, when its weather
# file is missing, misses a cell of the route or an hour of the ride, or
# holds a value outside a physical range. Only the bikes in bike_ids (one
# bike, so mass and position don't vary; the fitness model's by default).

read_ride_weather <- function(path) {
  if (!file.exists(path)) return(NULL)
  w <- jsonlite::read_json(path, simplifyVector = FALSE)
  cells <- vapply(w$cells, function(c) cell_key(c[[1]], c[[2]]), "")
  vars <- c("wind_speed_10m", "wind_direction_10m", "temperature_2m", "surface_pressure", "precipitation")
  hourly <- lapply(w$response, function(r) {
    out <- lapply(vars, function(v) as.numeric(vapply(r$hourly[[v]] %||% list(), function(x) x %||% NA_real_, 0)))
    stats::setNames(out, vars)
  })
  list(cells = cells, t0 = as.POSIXct(paste(w$dates[[1]], "00:00:00"), tz = "UTC"), hourly = hourly)
}

cell_key <- function(lat, lon, deg = 0.1) {
  r <- function(x) sprintf("%.4f", round(x / deg) * deg)
  paste(r(lat), r(lon))
}

# Settings: the decoupling block of config/athlete.yml, defaults below.
decoupling_settings <- function(cfg = list(), fitness = list()) {
  defaults <- list(wind_fraction = 0.3, fractions = seq(0, 0.8, by = 0.1), warmup_min = 10, smooth_s = 30,
                   flat_grade_pct = 1.5, min_kmh = 15, hr_lag_s = 20, block_s = 120, min_blocks = 8,
                   wet_mm = 1, wet_hours_before = 3, bike_ids = fitness$bike_ids)
  s <- utils::modifyList(defaults, cfg %||% list())
  s$fractions <- sort(unique(round(c(unlist(s$fractions), s$wind_fraction), 3)))
  s$bike_ids <- unlist(s$bike_ids)
  s
}

# One ride's seconds with the weather joined, or a string: why not.
ride_seconds <- function(stream_file, weather, start_utc) {
  if (!file.exists(stream_file)) return("no stream file")
  x <- jsonlite::read_json(stream_file, simplifyVector = TRUE)
  if (is.null(x$latlng) || is.null(x$heartrate) || is.null(x$velocity_smooth)) return("no GPS, speed or heart rate in the stream")
  if (is.null(weather)) return("no weather file (just fetch-weather)")
  t <- as.numeric(x$time$data); n <- length(t)
  ll <- x$latlng$data; v <- as.numeric(x$velocity_smooth$data)
  dist <- as.numeric(x$distance$data)
  # Strava's gradient where it gives one, else from altitude over distance
  grade <- if (!is.null(x$grade_smooth)) as.numeric(x$grade_smooth$data) / 100 else {
    alt <- as.numeric(x$altitude$data)
    g <- c(0, diff(alt) / pmax(diff(dist), 1)); g[!is.finite(g)] <- 0; g
  }
  moving <- if (!is.null(x$moving)) as.logical(x$moving$data) else v > 0.5
  ci <- match(cell_key(ll[, 1], ll[, 2]), weather$cells)
  if (anyNA(ci)) return("weather misses part of the route")
  hrs <- as.numeric(difftime(start_utc + t, weather$t0, units = "hours"))
  hour_of <- function(var) {
    out <- numeric(n)
    for (k in unique(ci)) {
      i <- ci == k
      h <- weather$hourly[[k]][[var]]
      if (length(h) < ceiling(max(hrs[i])) + 1 || min(hrs[i]) < 0) return(NULL)
      out[i] <- stats::approx(seq_along(h) - 1, h, hrs[i], rule = 2)$y
    }
    out
  }
  ws <- hour_of("wind_speed_10m"); temp <- hour_of("temperature_2m"); pr <- hour_of("surface_pressure")
  if (is.null(ws) || is.null(temp) || is.null(pr)) return("weather misses hours of the ride")
  # The direction: the nearest hour (no averaging across north)
  wd <- numeric(n)
  for (k in unique(ci)) {
    i <- ci == k
    wd[i] <- weather$hourly[[k]]$wind_direction_10m[pmin(round(hrs[i]), length(weather$hourly[[k]]$wind_direction_10m) - 1) + 1]
  }
  if (anyNA(c(ws, wd, temp, pr)) || any(ws < 0 | ws > 60) || any(temp < -50 | temp > 55) || any(pr < 800 | pr > 1100)) {
    return("weather value out of range")
  }
  # Heading from the track, over the last 10 samples
  dx <- c(diff(ll[, 2]) * cos(ll[-1, 1] * pi / 180), 0); dy <- c(diff(ll[, 1]), 0)
  k <- 10
  heading <- atan2(roll_mean(dx, k), roll_mean(dy, k)); heading[is.na(heading)] <- 0
  # Rain from wet_hours_before the start to the end, mean over the cells ridden
  rain <- function(before) mean(vapply(unique(ci), function(k) {
    p <- weather$hourly[[k]]$precipitation
    h <- max(0, floor(min(hrs)) - before):min(length(p) - 1, ceiling(max(hrs)))
    sum(p[h + 1], na.rm = TRUE)
  }, 0))
  list(
    sec = tibble(t, dt = c(diff(t), stats::median(diff(t))), v, grade, hr = as.numeric(x$heartrate$data), moving,
                 headwind10 = ws * cos(wd * pi / 180 - heading),
                 rho = pr * 100 / (287.05 * (temp + 273.15)), temp, dist),
    rain = rain
  )
}

roll_mean <- function(x, k) as.numeric(stats::filter(x, rep(1 / k, k), sides = 1))

# One ride: decoupling for each wind fraction, flat speed at ref_hr, and the
# weather of its halves. mass_kg: rider + bike + kit.
ride_decoupling <- function(rs, mass_kg, ref_hr, power, s) {
  d <- rs$sec
  step <- stats::median(d$dt)
  k_smooth <- max(1, round(s$smooth_s / step))
  ok <- d$moving & d$dt <= 30 & !is.na(d$hr) & d$hr > 60
  tm <- cumsum(ifelse(ok, d$dt, 0))
  half1 <- tm <= max(tm) / 2
  use <- ok & tm > s$warmup_min * 60
  th <- atan(d$grade)
  a <- c(diff(d$v) / pmax(diff(d$t), 1), 0)
  crr <- power$crr[[power$crr_unknown_surface]]
  power_at <- function(f) {
    air <- pmax(d$v + f * d$headwind10, 0)
    p <- (mass_kg * power$g_ms2 * (sin(th) + crr * cos(th)) * d$v +
          0.5 * d$rho * power$cda_m2 * air^2 * d$v + mass_kg * a * d$v) / power$drivetrain_eff
    p_s <- roll_mean(p, k_smooth); p_s[is.na(p_s)] <- p[is.na(p_s)]
    pmax(p_s, 0)
  }
  ef <- function(p, i) sum(p[i] * d$dt[i]) / sum(d$hr[i] * d$dt[i])
  dec <- function(p) 100 * (ef(p, use & half1) - ef(p, use & !half1)) / ef(p, use & half1)
  wm <- function(x, i) sum(x[i] * d$dt[i]) / sum(d$dt[i])
  fractions <- tibble(fraction = s$fractions, decoupling = vapply(s$fractions, function(f) dec(power_at(f)), 0))

  # Flat speed at ref_hr: heart rate hr_lag_s later, blocks of block_s
  lag <- round(s$hr_lag_s / step)
  hr_later <- c(d$hr[-seq_len(lag)], rep(NA, lag))
  flat <- abs(roll_mean(d$grade, k_smooth)) < s$flat_grade_pct / 100
  base <- use & !is.na(flat) & flat & d$v * 3.6 > s$min_kmh & !is.na(hr_later)
  block <- floor(cumsum(ifelse(base, d$dt, 0)) / s$block_s)
  b <- tibble(block = block[base], v = d$v[base] * 3.6, hr = hr_later[base], dt = d$dt[base]) %>%
    summarise(.by = block, v = sum(v * dt) / sum(dt), hr = sum(hr * dt) / sum(dt), secs = sum(dt)) %>%
    filter(secs >= 0.9 * s$block_s)
  flat_kmh <- if (nrow(b) >= s$min_blocks && stats::sd(b$hr) > 0) {
    fit <- stats::lm(v ~ hr, b); unname(stats::predict(fit, data.frame(hr = ref_hr)))
  } else NA_real_

  list(
    row = tibble(
      decoupling_still = fractions$decoupling[fractions$fraction == 0][1] %||% dec(power_at(0)),
      decoupling = dec(power_at(s$wind_fraction)),
      flat_kmh_at_ref = flat_kmh, flat_blocks = nrow(b),
      temp_c = wm(d$temp, use), temp_rise_c = wm(d$temp, use & !half1) - wm(d$temp, use & half1),
      headwind10_rise_ms = wm(d$headwind10, use & !half1) - wm(d$headwind10, use & half1),
      wind10_ms = wm(abs(d$headwind10), use),
      rain_mm = rs$rain(s$wet_hours_before), wet = rs$rain(s$wet_hours_before) >= s$wet_mm
    ),
    fractions = fractions
  )
}

# All long rides (strava_long_rides' rows, R/riding.R). Returns rides (every
# long ride, used or with its reason), fractions, seasons and checks.
build_decoupling <- function(long_rides, activities, bikes, bike_overrides, weights, power, settings,
                             stream_dir = "data/landing/strava/streams",
                             weather_dir = "data/landing/weather/open_meteo", seed = 1) {
  s <- settings
  pw <- power_settings(power)
  empty_rides <- tibble(activity_id = character(), date = as.Date(character()), year = integer(), km = numeric(),
                        bike_id = character(), used = logical(), reason = character(),
                        decoupling_still = numeric(), decoupling = numeric(), flat_kmh_at_ref = numeric(),
                        flat_blocks = integer(), temp_c = numeric(), temp_rise_c = numeric(),
                        headwind10_rise_ms = numeric(), wind10_ms = numeric(), rain_mm = numeric(), wet = logical(),
                        ref_hr = numeric(), wind_fraction = numeric())
  empty <- list(rides = empty_rides, fractions = tibble(activity_id = character(), fraction = numeric(), decoupling = numeric()))
  if (is.null(long_rides) || nrow(long_rides) == 0) return(finish_decoupling(empty, seed))

  acts <- activities %>% transmute(activity_id = as.character(activity_id), start_utc, gear_id)
  lr <- long_rides %>% mutate(activity_id = as.character(activity_id), date = as.Date(date)) %>%
    inner_join(acts, by = "activity_id")
  bike <- assign_bikes(lr %>% select(activity_id, date, gear_id), bikes, bike_overrides)
  w <- weights %>% transmute(w_date = as.Date(date), rider_kg = trend_kg) %>% filter(!is.na(rider_kg))
  lr <- lr %>% left_join(bike %>% select(activity_id, bike_id, bike_mass_kg), by = "activity_id") %>%
    left_join(w, by = join_by(closest(date >= w_date)))

  res <- lapply(seq_len(nrow(lr)), function(i) {
    r <- lr[i, ]
    base <- tibble(activity_id = r$activity_id, date = r$date, year = r$year, km = r$km, bike_id = r$bike_id,
                   ref_hr = r$ref_hr, wind_fraction = s$wind_fraction)
    why <- if (length(s$bike_ids) && !r$bike_id %in% s$bike_ids) "another bike (decoupling.bike_ids)"
           else if (is.na(r$rider_kg)) "no weight on or before the day"
           else NULL
    rs <- if (is.null(why)) ride_seconds(file.path(stream_dir, paste0(r$activity_id, ".json")),
                                         read_ride_weather(file.path(weather_dir, paste0(r$activity_id, ".json"))),
                                         r$start_utc)
    if (is.null(why) && is.character(rs)) why <- rs
    if (!is.null(why)) return(list(row = mutate(base, used = FALSE, reason = why), fractions = NULL))
    out <- ride_decoupling(rs, r$rider_kg + r$bike_mass_kg + pw$kit_mass_kg, r$ref_hr, pw, s)
    list(row = bind_cols(mutate(base, used = TRUE, reason = NA_character_), out$row),
         fractions = mutate(out$fractions, activity_id = r$activity_id, .before = 1))
  })
  out <- list(rides = bind_rows(empty_rides, bind_rows(lapply(res, `[[`, "row"))) %>% arrange(date),
              fractions = bind_rows(empty$fractions, bind_rows(lapply(res, `[[`, "fractions"))))
  finish_decoupling(out, seed)
}

# Per season: the median of the rides used, with its 95% interval
# (bootstrap of the median); and the checks: decoupling against the ride's
# temperature, its warming from half to half, and wet roads (a straight
# line each, with its 95% interval and p).
finish_decoupling <- function(out, seed = 1) {
  u <- out$rides %>% filter(used)
  boot_median <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 3) return(c(stats::median(x), NA, NA)[seq_len(3)])
    b <- withr::with_seed(seed, replicate(2000, stats::median(sample(x, replace = TRUE))))
    c(stats::median(x), stats::quantile(b, c(0.025, 0.975), names = FALSE))
  }
  out$seasons <- u %>%
    group_by(year) %>%
    group_modify(function(d, ...) {
      a <- boot_median(d$decoupling); b <- boot_median(d$flat_kmh_at_ref)
      tibble(n = nrow(d), decoupling = a[1], decoupling_low = a[2], decoupling_high = a[3],
             n_flat = sum(is.finite(d$flat_kmh_at_ref)), flat_kmh = b[1], flat_low = b[2], flat_high = b[3])
    }) %>% ungroup()
  check <- function(term, label, x) {
    ok <- is.finite(u$decoupling) & !is.na(x)
    if (sum(ok) < 8 || length(unique(x[ok])) < 2) {
      return(tibble(term, label, estimate = NA_real_, ci_low = NA_real_, ci_high = NA_real_, p = NA_real_, n = sum(ok)))
    }
    fit <- stats::lm(u$decoupling[ok] ~ x[ok])
    ci <- suppressWarnings(stats::confint(fit))[2, ]
    tibble(term, label, estimate = unname(stats::coef(fit)[2]), ci_low = ci[[1]], ci_high = ci[[2]],
           p = summary(fit)$coefficients[2, 4], n = sum(ok))
  }
  out$checks <- if (nrow(u) == 0) {
    tibble(term = character(), label = character(), estimate = numeric(), ci_low = numeric(),
           ci_high = numeric(), p = numeric(), n = integer())
  } else bind_rows(
    check("temp_c", "% per °C of the ride's temperature", u$temp_c),
    check("temp_rise_c", "% per °C of warming, 2nd half minus 1st", u$temp_rise_c),
    check("wet", "% on wet roads", as.numeric(u$wet))
  )
  out
}

write_decoupling_tables <- function(out, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "strava_decoupling", out$rides, overwrite = TRUE)
  DBI::dbWriteTable(con, "strava_decoupling_fractions", out$fractions, overwrite = TRUE)
  DBI::dbWriteTable(con, "strava_decoupling_seasons", out$seasons, overwrite = TRUE)
  DBI::dbWriteTable(con, "strava_decoupling_checks", out$checks, overwrite = TRUE)
  message("✓ decoupling: ", sum(out$rides$used), " of ", nrow(out$rides), " long rides")
  invisible(out)
}

library(dplyr)

# Homogenised vitals: the Fitbit era drawn onto the Garmin era's scale, as a
# derived series kept beside the two originals (ROADMAP: no silent splicing).
#
# The two devices never overlap in time, so there is no night measured by both
# to calibrate on. The step is estimated at the switch instead, the way climate
# records are homogenised at a station move: within `window_days` either side
# of the switch, fit
#
#   y = a + step * garmin + slope * t        (t = years from the switch)
#
# and take `step` as the device offset. The common slope keeps a trend that
# runs through the switch (getting fitter) from being counted as device; a
# symmetric window around the switch roughly cancels the season. What remains
# is device plus whatever changed physiologically at that moment, which the
# data cannot separate: the step is an estimate, with a moving-block bootstrap
# interval (blocks resampled within each era).
#
# scale "additive": Fitbit + step (bpm, br/min). scale "log": the step is
# fitted on ln(value) and Fitbit is multiplied by exp(step) (HRV: devices
# differ by a ratio, and its spread grows with its level; steps: devices
# count a different share of the same steps).
#
# Steps come from device_steps (sql/marts/device_steps.sql), not
# vitals_daily; era_series() stacks the two for the estimate. Note the two
# senses of "step": the step at the switch (this file) and steps walked.
#
# Only the location is moved. The spread (SD) is reported, not matched:
# where the eras differ in day-to-day noise it comes from how each device
# smooths or measures, and scaling Fitbit's spread would scale its real
# variation along with it.
#
# Sleep (Milestone 1.2: Cross-device, B): REM and awake time step at the switch, the rest
# of sleep doesn't. Both move on the log scale, minutes and shares alike: a
# device scores a part of the night differently, so its REM or awake time
# is a multiple of the other's (Fitbit counts brief wakings Garmin doesn't,
# about four times the awake time). An additive step would put Fitbit's
# short nights below zero (about 1% of them for REM, 5% for awake). Nights
# with none of the stage at all are left out of the fit and stay at zero.
#
# Evaluated: every metric in homogenise_spec. Applied (a series is made) only
# where `apply` is TRUE and the eras meet within `max_gap_days`.

# no_step_ok: when not applied, the eras count as comparable as measured if
# the step's interval spans zero (no step found); otherwise not comparable
# (R/comparability.R).
homogenise_spec <- tibble::tribble(
  ~metric,          ~scale,      ~apply, ~no_step_ok, ~why_not,
  "rhr",            "additive",  TRUE,   FALSE,       NA,
  "steps",          "log",       TRUE,   FALSE,       NA,
  "hrv",            "log",       TRUE,   FALSE,       NA,
  "resp",           "additive",  TRUE,   FALSE,       NA,
  "spo2",           "additive",  TRUE,   FALSE,       NA,
  "skin_temp_dev",  "additive",  FALSE,  FALSE,       "both are deviations from each device's own baseline: no level to move",
  "sleep_s",        "additive",  FALSE,  TRUE,        "sleep detection and staging differ by device: evaluated only",
  "sleep_deep_s",   "additive",  FALSE,  TRUE,        "sleep detection and staging differ by device: evaluated only",
  "sleep_light_s",  "additive",  FALSE,  TRUE,        "sleep detection and staging differ by device: evaluated only",
  "sleep_rem_s",    "log",       TRUE,   FALSE,       NA,
  "sleep_rem_pct",  "log",       TRUE,   FALSE,       NA,
  "sleep_awake_s",  "log",       TRUE,   FALSE,       NA,
  "sleep_awake_pct", "log",      TRUE,   FALSE,       NA
)

# Sleep: the analytics variable of each duration (seconds here, hours
# there). The shares (sleep_shares()) carry the same name in both.
sleep_metric_variables <- c(sleep_s = "sleep_h", sleep_deep_s = "sleep_deep_h", sleep_light_s = "sleep_light_h",
                            sleep_rem_s = "sleep_rem_h", sleep_awake_s = "sleep_awake_h")

# The vitals metric behind an analytics variable
vitals_metric_of <- function(variable) {
  m <- names(sleep_metric_variables)[match(variable, sleep_metric_variables)]
  ifelse(is.na(m), variable, m)
}

# REM as a share of sleep and awake as a share of time in bed (sleep plus
# awake), in %, per night and device: date, metric, era, value. Nights
# without stages (Fitbit's classic logs) have no REM share.
sleep_shares <- function(vitals_daily) {
  w <- vitals_daily %>%
    filter(metric %in% c("sleep_s", "sleep_rem_s", "sleep_awake_s")) %>%
    select(date, era, metric, value) %>%
    tidyr::pivot_wider(names_from = metric, values_from = value)
  for (m in c("sleep_s", "sleep_rem_s", "sleep_awake_s")) if (!m %in% names(w)) w[[m]] <- NA_real_
  w %>%
    transmute(date, era, sleep_rem_pct = 100 * sleep_rem_s / sleep_s,
              sleep_awake_pct = 100 * sleep_awake_s / (sleep_s + sleep_awake_s)) %>%
    tidyr::pivot_longer(c(sleep_rem_pct, sleep_awake_pct), names_to = "metric", values_to = "value") %>%
    filter(is.finite(value)) %>%
    select(date, metric, era, value)
}

# The step for one metric. d: date, era ("fitbit"/"garmin"), value.
# Returns one row: the switch, the step with its interval, and the spread of
# each era (SD of the residuals around the fit; day-to-day noise as the SD of
# consecutive-day differences / sqrt 2).
estimate_era_step <- function(d, scale = c("additive", "log"), window_days = 180L,
                              block = 14L, reps = 500L, level = 0.95, seed = 1L) {
  scale <- match.arg(scale)
  d <- d %>% filter(era %in% c("fitbit", "garmin"), is.finite(value)) %>%
    mutate(date = as.Date(date))
  if (scale == "log") d <- filter(d, value > 0)
  empty <- tibble(last_fitbit = as.Date(NA), first_garmin = as.Date(NA), gap_days = NA_integer_,
                  window_days = as.integer(window_days), n_fitbit = 0L, n_garmin = 0L,
                  step = NA_real_, step_low = NA_real_, step_high = NA_real_, step_flat = NA_real_,
                  slope_per_year = NA_real_, sd_fitbit = NA_real_, sd_garmin = NA_real_,
                  noise_fitbit = NA_real_, noise_garmin = NA_real_)
  if (!all(c("fitbit", "garmin") %in% d$era)) return(empty)

  last_f <- max(d$date[d$era == "fitbit"]); first_g <- min(d$date[d$era == "garmin"])
  w <- d %>%
    filter((era == "fitbit" & date > last_f - window_days) |
           (era == "garmin" & date < first_g + window_days)) %>%
    arrange(date) %>%
    mutate(g = as.numeric(era == "garmin"),
           t = as.numeric(date - first_g) / 365.25,
           y = if (scale == "log") log(value) else value)
  out <- mutate(empty, last_fitbit = last_f, first_garmin = first_g,
                gap_days = as.integer(first_g - last_f), n_fitbit = sum(w$g == 0), n_garmin = sum(w$g == 1))
  if (min(out$n_fitbit, out$n_garmin) < 20) return(out)

  fit <- function(w) stats::lm.fit(cbind(1, w$g, w$t), w$y)
  m <- fit(w)
  res <- m$residuals
  # Day-to-day noise: consecutive calendar days only
  noise <- function(e) {
    x <- w[w$era == e, ]
    dd <- diff(x$y)[diff(x$date) == 1]
    if (length(dd) < 10) NA_real_ else stats::sd(dd) / sqrt(2)
  }
  # Moving blocks within each era, so a resample keeps both sides
  idx_f <- which(w$g == 0); idx_g <- which(w$g == 1)
  blocks <- function(ii) {
    b <- min(as.integer(block), length(ii))
    st <- sample(seq_len(length(ii) - b + 1L), ceiling(length(ii) / b), replace = TRUE)
    ii[as.vector(outer(0:(b - 1L), st, `+`))][seq_along(ii)]
  }
  boot <- withr::with_seed(seed, vapply(seq_len(reps), \(i) {
    fit(w[c(blocks(idx_f), blocks(idx_g)), ])$coefficients[[2]]
  }, numeric(1)))
  q <- stats::quantile(boot, c((1 - level) / 2, 1 - (1 - level) / 2), names = FALSE, na.rm = TRUE)

  mutate(out,
         step = m$coefficients[[2]], step_low = q[[1]], step_high = q[[2]],
         step_flat = mean(w$y[w$g == 1]) - mean(w$y[w$g == 0]),
         slope_per_year = m$coefficients[[3]],
         sd_fitbit = stats::sd(res[w$g == 0]), sd_garmin = stats::sd(res[w$g == 1]),
         noise_fitbit = noise("fitbit"), noise_garmin = noise("garmin"))
}

# The device series by era, long (date, metric, era, value): the vitals, the
# sleep shares, and steps walked as metric "steps".
era_series <- function(vitals_daily, device_steps = NULL) {
  v <- bind_rows(select(vitals_daily, date, metric, era, value), sleep_shares(vitals_daily))
  if (is.null(device_steps)) return(v)
  bind_rows(v, transmute(device_steps, date = as.Date(date), metric = "steps", era,
                         value = as.numeric(steps)))
}

# Steps for every metric in the spec, with whether a series is made.
# vitals_daily: date, metric, era, value.
estimate_era_steps <- function(vitals_daily, spec = homogenise_spec, window_days = 180L,
                               max_gap_days = 14L, ...) {
  purrr::pmap(spec, \(metric, scale, apply, why_not, no_step_ok = FALSE) {
    estimate_era_step(vitals_daily[vitals_daily$metric == metric, ], scale = scale,
                      window_days = window_days, ...) %>%
      mutate(metric = metric, scale = scale, no_step_ok = no_step_ok, .before = 1) %>%
      mutate(applied = apply & !is.na(step) & gap_days <= max_gap_days,
             why_not = case_when(
               applied ~ NA_character_,
               !apply ~ why_not,
               is.na(step) ~ "too few days on one side of the switch",
               TRUE ~ sprintf("the eras are %d days apart", gap_days)))
  }) %>%
    purrr::list_rbind()
}

# A value moved by a step: Fitbit's onto Garmin's scale, Garmin as it is.
homogenise_move <- function(value, era, scale, k) {
  case_when(era == "garmin" ~ value, scale == "log" ~ value * exp(k), TRUE ~ value + k)
}

# The homogenised series: Fitbit moved by the step, Garmin as measured, under
# era "homogenised". Also returns, per row, the value at both ends of the
# step's interval, so a caller can show how much the choice of step matters.
homogenise_vitals <- function(vitals_daily, steps) {
  move <- homogenise_move
  s <- filter(steps, applied)
  vitals_daily %>%
    select(date, metric, era, value) %>%
    inner_join(select(s, metric, scale, step, step_low, step_high), by = "metric") %>%
    filter(era %in% c("fitbit", "garmin")) %>%
    mutate(
      value_low  = move(value, era, scale, step_low),
      value_high = move(value, era, scale, step_high),
      value      = move(value, era, scale, step),
      source_era = era,
      era = "homogenised"
    ) %>%
    select(date, metric, era, source_era, value, value_low, value_high) %>%
    arrange(metric, date)
}

# vitals_daily for the Vitals page with the Fitbit era moved onto Garmin's
# scale where a step is applied: the value, its 7-day mean and its band (the
# same move as homogenise_vitals()), era kept, so the page still colours by
# device. Metrics without an applied step stay as measured; `homogenised`
# says which were moved.
homogenise_vitals_view <- function(vitals, steps) {
  s <- if (is.null(steps)) NULL else filter(steps, applied)
  if (is.null(s) || !nrow(s)) return(mutate(vitals, homogenised = FALSE))
  vitals %>%
    left_join(select(s, metric, scale, step), by = "metric") %>%
    mutate(homogenised = !is.na(step) & era == "fitbit",
           across(c(value, mean_7d, band_low, band_high),
                  \(x) if_else(homogenised, homogenise_move(x, era, scale, step), x))) %>%
    select(-scale, -step)
}

# Flags (data_flags) of the Fitbit era drawn where the moved value is:
# variables maps each metric to its data-check name (vitals_check_variable),
# scales each metric to the page's units (additive steps are in the
# metric's own units).
homogenise_flags_view <- function(flags, steps, variables, scales = list()) {
  s <- if (is.null(steps)) NULL else filter(steps, applied, metric %in% names(variables))
  if (is.null(flags) || !nrow(flags) || is.null(s) || !nrow(s)) return(flags)
  unit <- unname(vapply(s$metric, \(m) as.numeric(scales[[m]] %||% 1), 0))
  k <- tibble(variable = unname(variables[s$metric]), scale = s$scale,
              step = if_else(s$scale == "log", s$step, s$step * unit))
  flags %>%
    left_join(k, by = "variable") %>%
    mutate(value = if_else(!is.na(step) & era == "fitbit", homogenise_move(value, era, scale, step), value)) %>%
    select(-scale, -step)
}

write_homogenisation_tables <- function(steps, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "vitals_era_steps", steps, overwrite = TRUE)
  message("✓ vitals_era_steps written (", sum(steps$applied), " of ", nrow(steps),
          " metrics homogenised)")
  invisible(TRUE)
}

# One line for the app: how the Fitbit part of a homogenised series was moved.
# s: one analytics series row (variable, era, series_label, unit); steps:
# vitals_era_steps. NULL when the series is not homogenised.
homogenised_note <- function(s, steps) {
  if (s$era != "homogenised") return(NULL)
  if (startsWith(s$variable, "e1rm_")) {
    return(sprintf("%s: every variant of the lift converted onto it by its ratio (strength_forecast variants in config/goals.yml); the lift itself where done that day. A model output on a model output.",
                   s$series_label))
  }
  if (is.null(steps)) return(NULL)
  st <- steps[steps$metric == vitals_metric_of(s$variable), ]
  if (nrow(st) != 1) return(NULL)
  num <- function(v) sub("^-", "−", format(signif(v, 2), trim = TRUE))
  # Sleep durations: the step is in seconds, shown in minutes
  k <- if (st$metric %in% names(sleep_metric_variables)) c(st$step, st$step_low, st$step_high) / 60 else
    c(st$step, st$step_low, st$step_high)
  unit <- if (st$metric %in% names(sleep_metric_variables)) "min" else if (s$unit == "%") "points" else s$unit
  move <- if (st$scale == "log") {
    sprintf("Fitbit values × %s (95%% interval %s to %s)",
            num(exp(st$step)), num(exp(st$step_low)), num(exp(st$step_high)))
  } else {
    sprintf("Fitbit values %s%s %s (95%% interval %s to %s)", if (k[1] >= 0) "+" else "−",
            num(abs(k[1])), unit, num(k[2]), num(k[3]))
  }
  sprintf("%s: %s, estimated from the %d days either side of the switch on %s. A model output, not a measurement.",
          s$series_label, move, st$window_days, format(st$first_garmin))
}

# ── e1RM onto the reference lifts ─────────────────────────────────────────────
#
# One scale per lift family: the reference lift's (strength_forecast$exercises
# in config/goals.yml: back squat, flat bench, conventional deadlift). A
# variant's e1RM is divided by its ratio to the reference
# (strength_forecast$variants: {exercise: {lift, ratio}}; ratio = variant
# e1RM / reference e1RM), so 100 kg of a variant at a ratio of 0.8 reads as
# 125 kg of the reference lift. A variant marked
# placeholder: true is left out until its ratio is settled; variants without
# a ratio are never converted.
#
# Returns date, lift (the key), reference (its exercise), era ("measured":
# the reference itself; "homogenised": the reference where done that day,
# else the best converted variant), value, source (the exercise behind it).
homogenise_e1rm <- function(strength_sessions, fc) {
  refs <- unlist(fc$exercises %||% list())
  empty <- tibble(date = as.Date(character()), lift = character(), reference = character(),
                  era = character(), value = numeric(), source = character())
  if (!length(refs)) return(empty)
  v <- fc$variants %||% list()
  v <- v[vapply(v, \(x) !isTRUE(x$placeholder) && !is.null(x$ratio) && x$lift %in% names(refs), logical(1))]
  map <- bind_rows(
    tibble(lift = names(refs), exercise = unname(refs), ratio = 1),
    tibble(lift = unname(vapply(v, \(x) x$lift, "")), exercise = names(v),
           ratio = unname(vapply(v, \(x) as.numeric(x$ratio), 0)))
  )
  s <- strength_sessions %>%
    transmute(date = as.Date(date), exercise = lift, e1rm = as.numeric(e1rm)) %>%
    filter(is.finite(e1rm)) %>%
    inner_join(map, by = "exercise") %>%
    mutate(reference = unname(refs[lift]), is_ref = exercise == reference, value = e1rm / ratio)
  if (!nrow(s)) return(empty)
  measured <- s %>% filter(is_ref) %>%
    summarise(.by = c(date, lift, reference), value = max(value)) %>%
    mutate(era = "measured", source = reference)
  homogenised <- s %>%
    arrange(date, lift, desc(is_ref), desc(value)) %>%
    distinct(date, lift, .keep_all = TRUE) %>%
    transmute(date, lift, reference, era = "homogenised", value, source = exercise)
  bind_rows(measured, homogenised) %>%
    select(date, lift, reference, era, value, source) %>%
    arrange(lift, era, date)
}

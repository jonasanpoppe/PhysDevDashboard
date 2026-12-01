library(dplyr)

# Analytics: any two daily variables side by side, built from the marts that
# already exist. It describes associations; it cannot show cause.
#
# analytics_daily(date, variable, era, value)
#   - one row per day, variable and era; days without a value are absent,
#     except for volumes (hours, sessions, time in band), which are 0 on days
#     without activity, within the span of their source.
#   - era: the device for vitals ("fitbit", "garmin"), "all" otherwise. A
#     variable from two devices is two series; they are never pooled.
#     "homogenised" is a third, derived series beside them: Fitbit moved onto
#     Garmin's scale at the switch, then Garmin (R/homogenise.R).
#     Expenditure, a model output, has eras too when MacroFactor's estimates
#     from before its reset are backfilled: "before reset" and "since reset"
#     (load_macrofactor_expenditure_backfill(), R/load_macrofactor.R).
#   - source: what recorded the day where that isn't the era: the heart-rate
#     sensor for time in the plan's bands (one era, "all"), the device behind
#     a homogenised value; else NA (the era itself is the source).
#
# Shown as series (analytics_series()): one per variable as measured, its
# eras joined and coloured by era (or source), and the homogenised one
# beside it, coloured by the device each value came from. Eras are never
# pooled in a computation: smoothing and detrending run within each era.
# analytics_variables: the registry below (label, group, unit, kind, agg).
#
# family: variables that are the same quantity or parts of one another
# (scale and trend weight; sleep and its stages; hours and the loads built
# from them). Pairs within a family are never correlated.
#
# agg decides smoothing:
#   level   mean over the window, at least 4 values in 7 days
#   volume  sum over the window (7-day total, weekly total)
#   sparse  mean of whatever falls in the window (e1RM, W/kg)

analytics_registry <- tibble::tribble(
  ~variable,          ~label,                         ~group,             ~unit,       ~kind,          ~agg,  ~family,
  "scale_kg",         "Scale weight",                 "Weight & intake",  "kg",        "measurement",  "level",   "weight",
  "trend_kg",         "Trend weight",                 "Weight & intake",  "kg",        "model output", "level",   "weight",
  "kcal",             "Calories eaten",               "Weight & intake",  "kcal",      "measurement",  "level",   NA,
  "protein_g",        "Protein",                      "Weight & intake",  "g",         "measurement",  "level",   NA,
  "expenditure_kcal", "Expenditure",                  "Weight & intake",  "kcal",      "model output", "level",   NA,
  "rhr",              "Resting HR",                   "Vitals",           "bpm",       "measurement",  "level",   NA,
  "hrv",              "HRV",                          "Vitals",           "ms",        "measurement",  "level",   NA,
  "sleep_h",          "Sleep",                        "Vitals",           "h",         "measurement",  "level",   "sleep",
  "sleep_deep_h",     "Deep sleep",                   "Vitals",           "h",         "measurement",  "level",   "sleep",
  "sleep_light_h",    "Light sleep",                  "Vitals",           "h",         "measurement",  "level",   "sleep",
  "sleep_rem_h",      "REM sleep",                    "Vitals",           "h",         "measurement",  "level",   "sleep",
  "sleep_awake_h",    "Awake in bed",                 "Vitals",           "h",         "measurement",  "level",   "sleep",
  "sleep_rem_pct",    "REM share of sleep",           "Vitals",           "%",         "derived",      "level",   "sleep",
  "sleep_awake_pct",  "Awake share of time in bed",   "Vitals",           "%",         "derived",      "level",   "sleep",
  "resp",             "Breathing rate",               "Vitals",           "br/min",    "measurement",  "level",   NA,
  "spo2",             "SpO2",                         "Vitals",           "%",         "measurement",  "level",   NA,
  "skin_temp_dev",    "Skin temperature (deviation)", "Vitals",           "°C",        "measurement",  "level",   NA,
  "steps",            "Steps",                        "Training",         "steps",     "measurement",  "level",   NA,
  "ride_h",           "Riding",                       "Training",         "h",         "measurement",  "volume",  "hours",
  "run_h",            "Running",                      "Training",         "h",         "measurement",  "volume",  "hours",
  "load_6w_hpw",      "6-week load",                  "Training",         "h/week",    "derived",      "level",   "hours",
  "fitness_h",        "Fitness (42-day EWMA)",        "Training",         "h/day",     "derived",      "level",   "hours",
  "fatigue_h",        "Fatigue (7-day EWMA)",         "Training",         "h/day",     "derived",      "level",   "hours",
  "bjj",              "BJJ sessions",                 "Training",         "sessions",  "measurement",  "volume",  NA,
  "lifting",          "Lifting sessions",             "Training",         "sessions",  "measurement",  "volume",  NA,
  "z2_h",             "Time in Zone 2",               "Training",         "h",         "measurement",  "volume",  "hours",
  "sweet_spot_h",     "Time in sweet spot",           "Training",         "h",         "measurement",  "volume",  "hours",
  "wkg",              "Climb W/kg (best of the day)", "Strength & bike",  "W/kg",      "model output", "sparse", NA
)

# The pairs offered as presets in the app: analytics_presets in
# config/app.yml, one row each (preset, x, y, lag, smooth). `pair: [X, Y]`
# in the file, not x: and y: keys (YAML 1.1 reads a key `y` as TRUE). A
# preset with a missing field, a lag outside 0-14 or an unknown smoothing
# stops the build with its name (check_analytics_presets() adds the
# variables).
analytics_presets_from_config <- function(app_cfg) {
  p <- app_cfg$analytics_presets %||% list()
  if (!is.list(p) || !all(vapply(p, is.list, logical(1)))) {
    stop("config/app.yml: analytics_presets must be a list of {name, pair, lag, smooth}", call. = FALSE)
  }
  field <- function(name) vapply(p, \(x) if (length(x[[name]]) != 1) NA_character_ else as.character(x[[name]]), "")
  pair <- function(i) vapply(p, \(x) if (length(x$pair) != 2) NA_character_ else as.character(x$pair[[i]]), "")
  lag <- suppressWarnings(as.numeric(field("lag")))
  out <- tibble(preset = field("name"), x = pair(1), y = pair(2),
                lag = as.integer(lag), smooth = field("smooth"))
  label <- ifelse(is.na(out$preset), paste0("preset ", seq_len(nrow(out))), out$preset)
  problems <- c(
    sprintf("%s: needs a name and a pair of two variables", label)[is.na(out$preset) | is.na(out$x) | is.na(out$y)],
    sprintf("%s: lag must be a whole number from 0 to 14", label)[is.na(lag) | lag != round(lag) | lag < 0 | lag > 14],
    sprintf("%s: smooth must be daily, 7d or weekly", label)[!out$smooth %in% c("daily", "7d", "weekly")]
  )
  if (length(problems)) stop("config/app.yml, analytics_presets: ", paste(problems, collapse = "; "), call. = FALSE)
  out
}

# The presets against the variables the data has (analytics_variables()):
# one naming anything else stops the build, instead of vanishing from the app
check_analytics_presets <- function(presets, variables) {
  bad <- c(sprintf("%s: no variable %s", presets$preset, presets$x)[!presets$x %in% variables$variable],
           sprintf("%s: no variable %s", presets$preset, presets$y)[!presets$y %in% variables$variable])
  if (length(bad)) stop("config/app.yml, analytics_presets: ", paste(bad, collapse = "; "),
                        ". The variables: analytics_registry in R/analytics.R", call. = FALSE)
  presets
}

# device_steps: steps from the wrist device by era (sql/marts/device_steps.sql),
# never MacroFactor's
# strength_fc: strength_forecast from goals.yml; with it, e1RM is shown per
# reference lift, measured and homogenised (homogenise_e1rm(), R/homogenise.R),
# plus any main lift that isn't one of them; without it, per main-lift group.
build_analytics_daily <- function(weight_daily, vitals_daily, load, sessions, plan_bands,
                                  strength_sessions, climb_efforts, vitals_homogenised = NULL,
                                  device_steps = NULL, strength_fc = NULL, expenditure_backfill = NULL) {
  long <- function(df, cols, era = "all") {
    purrr::imap(cols, \(col, v) tibble(date = as.Date(df$date), variable = v, era = era,
                                       value = as.numeric(df[[col]]))) %>%
      purrr::list_rbind()
  }
  # Volumes: 0 on days without activity, over the span of the source
  fill_days <- function(d, from, to) {
    tidyr::complete(d, date = seq(from, to, by = "day"), variable, era, fill = list(value = 0))
  }

  weight <- long(weight_daily, c(scale_kg = "scale_kg", trend_kg = "trend_kg", kcal = "kcal",
                                 protein_g = "protein_g"))
  # Expenditure: the current estimates, and those from before MacroFactor's
  # reset beside them when backfilled (two runs of a model, never one series)
  backfilled <- !is.null(expenditure_backfill) && nrow(expenditure_backfill) > 0
  expenditure <- bind_rows(
    long(weight_daily, c(expenditure_kcal = "expenditure_kcal"), era = if (backfilled) "since reset" else "all"),
    if (backfilled) long(expenditure_backfill, c(expenditure_kcal = "expenditure_kcal"), era = "before reset"))
  steps <- if (is.null(device_steps)) NULL else
    transmute(device_steps, date = as.Date(date), variable = "steps", era, value = as.numeric(steps))

  sleep_vars <- sleep_metric_variables   # R/homogenise.R
  # A homogenised value keeps the device it came from as its source
  vitals <- vitals_daily %>%
    select(date, metric, era, value) %>%
    bind_rows(sleep_shares(vitals_daily)) %>%
    bind_rows(if (!is.null(vitals_homogenised))
                select(vitals_homogenised, date, metric, era, value, source = source_era)) %>%
    # steps: only the homogenised series comes this way (the eras come from device_steps)
    filter(metric %in% c("rhr", "hrv", "resp", "spo2", "skin_temp_dev", "steps", names(sleep_vars),
                         "sleep_rem_pct", "sleep_awake_pct")) %>%
    transmute(date = as.Date(date),
              variable = if_else(metric %in% names(sleep_vars), unname(sleep_vars[metric]), metric),
              era, value = if_else(metric %in% names(sleep_vars), value / 3600, value),
              source = if ("source" %in% names(.)) source else NA_character_)

  load_d <- load %>% mutate(load_6w_hpw = ride_6w_hpw + run_6w_hpw)
  training <- bind_rows(
    long(load_d, c(ride_h = "ride_h", run_h = "run_h")),
    long(load_d, c(load_6w_hpw = "load_6w_hpw", fitness_h = "fitness_h", fatigue_h = "fatigue_h"))
  )
  span <- range(as.Date(load$date))
  if (nrow(sessions) > 0) span <- range(c(span, as.Date(sessions$date)))
  # Each kind from its first recorded session on: before it the kind wasn't
  # recorded, which is not 0 (BJJ is on Strava only from the Garmin era)
  sess <- sessions %>%
    transmute(date = as.Date(date), variable = kind, era = "all", value = 1) %>%
    distinct() %>%
    { purrr::map(split(., .$variable), \(k) fill_days(k, min(k$date), span[[2]])) } %>%
    purrr::list_rbind()
  # Time in the plan's bands: one series, each ride as its sensor read it.
  # `source` is the day's heart-rate era (hr_era, from the recording device;
  # the one with the most heart-rate time when a day has two), carried
  # over the days without a ride up to 28 days on (a longer break has no
  # sensor: NA, drawn neutral), so the series can be coloured by sensor.
  # Wrist and chest strap differ in scatter, not level (R/wrist_calibration.R).
  has_era <- "hr_era" %in% names(plan_bands)
  bands <- plan_bands %>%
    mutate(source = if (has_era) hr_era else NA_character_,
           hr_s = if ("hr_s" %in% names(plan_bands)) hr_s else 1) %>%
    summarise(.by = c(date, source), z2_s = sum(z2_s), sweet_spot_s = sum(sweet_spot_s), hr_s = sum(hr_s)) %>%
    arrange(date, desc(hr_s)) %>%
    summarise(.by = date, source = first(source), z2_h = sum(z2_s) / 3600, sweet_spot_h = sum(sweet_spot_s) / 3600)
  bands <- if (nrow(bands) == 0) NULL else {
    src <- select(bands, date, source)
    long(bands, c(z2_h = "z2_h", sweet_spot_h = "sweet_spot_h")) %>%
      fill_days(min(bands$date), max(bands$date)) %>%
      left_join(src, by = "date") %>%
      left_join(transmute(src, date, ride_date = date), by = "date") %>%
      arrange(variable, date) %>%
      tidyr::fill(source, ride_date, .by = variable, .direction = "down") %>%
      mutate(source = if_else(has_era & as.numeric(date - ride_date) <= 28, source, NA_character_)) %>%
      select(-ride_date)
  }

  # Best e1RM on lift days (an estimate from a submaximal set)
  e1rm <- if (is.null(strength_fc)) {
    strength_sessions %>%
      filter(as.logical(main)) %>%
      summarise(.by = c(date, group), value = max(e1rm)) %>%
      transmute(date = as.Date(date), variable = e1rm_variable(group), era = "all", value)
  } else {
    h <- homogenise_e1rm(strength_sessions, strength_fc) %>%
      transmute(date, variable = e1rm_variable(reference), era, value)
    # Main lifts that are no reference (e.g. a front squat goal): as measured
    others <- strength_sessions %>%
      filter(as.logical(main), !lift %in% unlist(strength_fc$exercises))
    others <- if (nrow(others) == 0) NULL else others %>%
      summarise(.by = c(date, lift), value = max(e1rm)) %>%
      transmute(date = as.Date(date), variable = e1rm_variable(lift), era = "all", value)
    bind_rows(h, others)
  }

  wkg <- climb_efforts %>%
    filter(status %in% c("clean", "top"), !as.logical(short), !is.na(wkg)) %>%
    summarise(.by = date, value = max(wkg)) %>%
    transmute(date = as.Date(date), variable = "wkg", era = "all", value)

  bind_rows(weight, expenditure, steps, vitals, training, sess, bands, e1rm, wkg) %>%
    mutate(source = if ("source" %in% names(.)) source else NA_character_) %>%
    filter(!is.na(value), is.finite(value)) %>%
    arrange(variable, era, date)
}

e1rm_variable <- function(group) paste0("e1rm_", janitor::make_clean_names(group, allow_dupes = TRUE))

# The names behind the e1RM variables, for their labels: the reference lifts
# and the other main lifts with strength_fc, else the main-lift groups
e1rm_names <- function(strength_sessions, strength_fc = NULL) {
  main <- as.logical(strength_sessions$main)
  if (is.null(strength_fc)) return(unique(strength_sessions$group[main]))
  unique(c(unname(unlist(strength_fc$exercises)), strength_sessions$lift[main]))
}

# Registry plus one row per e1RM name, keeping only variables present.
analytics_variables <- function(daily, e1rm_groups = character()) {
  extra <- tibble(variable = e1rm_variable(e1rm_groups), label = paste0("e1RM: ", e1rm_groups),
                  group = "Strength & bike", unit = "kg", kind = "model output", agg = "sparse",
                  family = NA_character_)
  bind_rows(analytics_registry, extra) %>% semi_join(distinct(daily, variable), by = "variable")
}

# Series: one per variable as measured (key "variable", era "measured": all
# its eras but the homogenised one, joined in time), and the homogenised one
# beside it where it exists (key "variable@homogenised", a model output).
analytics_series <- function(daily, variables) {
  daily %>%
    mutate(era = if_else(era == "homogenised", "homogenised", "measured")) %>%
    summarise(.by = c(variable, era), last_date = max(as.Date(date))) %>%
    inner_join(variables, by = "variable") %>%
    # The Fitbit part of a homogenised series is adjusted by an estimate
    mutate(kind = if_else(era == "homogenised", "model output", kind),
           series = if_else(era == "homogenised", paste0(variable, "@homogenised"), variable),
           series_label = if_else(era == "homogenised", paste0(label, " · homogenised"), label)) %>%
    select(series, series_label, variable, era, label, group, unit, kind, agg, family, last_date) %>%
    arrange(match(group, unique(analytics_registry$group)), match(variable, analytics_registry$variable),
            variable, desc(era == "measured"))
}

# The series for a variable (presets name variables): the homogenised one
# where it exists (one scale across devices, so a pair isn't driven by the
# step at the switch), else as measured.
resolve_series <- function(series, variable) {
  s <- series[series$variable == variable, ]
  if (nrow(s) == 0) return(NA_character_)
  if (any(s$era == "homogenised")) s$series[s$era == "homogenised"][1] else s$series[1]
}

# One line under a series as measured that joins eras: which, and that
# they aren't on one scale. eras: the variable's measured eras, in time order.
analytics_eras_note <- function(s, eras, homogenised = FALSE) {
  if (s$era != "measured" || length(eras) < 2) return(NULL)
  sprintf("%s: %s, each as recorded and in its own colour, joined in time. Values in different colours aren't on one scale%s.",
          s$series_label, paste(source_label(eras), collapse = ", then "),
          if (homogenised) " (the homogenised series puts them on one)" else "")
}

# TRUE where two series are the same variable or the same family.
analytics_same_family <- function(series, x, y) {
  f <- setNames(series$family, series$series); v <- setNames(series$variable, series$series)
  v[x] == v[y] | (!is.na(f[x]) & !is.na(f[y]) & f[x] == f[y])
}

# One series, smoothed. smooth: "daily", "7d" (trailing 7 calendar days) or
# "weekly" (Monday-Sunday, dated by the Monday).
smooth_series <- function(d, agg, smooth = c("7d", "daily", "weekly")) {
  smooth <- match.arg(smooth)
  d <- d %>% select(date, value) %>% arrange(date)
  if (smooth == "daily" || nrow(d) == 0) return(d)
  min_n <- switch(agg, level = 4L, volume = 7L, sparse = 1L)
  stat <- if (agg == "volume") sum else mean
  if (smooth == "weekly") {
    return(d %>%
      mutate(date = date - (as.integer(format(date, "%u")) - 1L)) %>%
      summarise(.by = date, n = n(), value = stat(value)) %>%
      filter(n >= min_n) %>%
      select(date, value))
  }
  # Trailing 7 calendar days, gaps respected
  days <- tibble(date = seq(min(d$date), max(d$date), by = "day")) %>% left_join(d, by = "date")
  v <- days$value
  ok <- !is.na(v)
  cs <- cumsum(ifelse(ok, v, 0)); cn <- cumsum(ok)
  lag7 <- function(x) c(rep(0, 7), head(x, -7))[seq_along(x)]
  s <- cs - lag7(cs); n <- cn - lag7(cn)
  days %>%
    mutate(value = if (agg == "volume") s else s / n, n = n) %>%
    filter(n >= min_n) %>%
    select(date, value)
}

# Detrending, after smoothing, one series (one era) at a time. What remains is
# the departure from the series' own slow course; the trend removed is a model
# output and is returned beside it, so it can be shown.
#   rolling  minus a centred mean of `window` days (whole weeks when weekly);
#            at the ends and beside gaps the window shrinks to what exists;
#            days where either half of the window is under half filled are
#            flagged `edge` (drawn lighter). A day needs at least half its
#            window filled, else no value.
#   loess    minus a LOESS curve (span about 90 days), fitted separately on
#            stretches without a gap over 28 days; 45 days at their ends are
#            `edge`.
#   diff     change from the step (day or week) before; no trend to show.
# Variables with a weekly rhythm (analytics_weekday_vars) lose their weekday
# effect first, when values are daily and a detrend is on. Sparse series
# (e1RM, W/kg) are never detrended: their trend is the signal.
analytics_detrends <- c("None" = "none", "Minus rolling mean" = "rolling",
                        "Minus LOESS trend" = "loess", "Day-to-day change" = "diff")
analytics_detrend_windows <- c(28L, 56L, 91L)
analytics_weekday_vars <- c("steps", "ride_h")

# d: date, value (one value per step, sorted). Returns date, value (what
# remains), raw (value before detrending), trend, edge.
detrend_series <- function(d, method = c("none", "rolling", "loess", "diff"), window = 56L,
                           weekday = FALSE, step = 1L) {
  method <- match.arg(method)
  d <- d %>% select(date, value) %>% arrange(date) %>% mutate(raw = value)
  out <- function(v_out, t_out, e_out) mutate(d, value = v_out, trend = t_out, edge = e_out) %>%
    filter(!is.na(value))
  if (method == "none" || nrow(d) == 0) return(out(d$value, NA_real_, FALSE))
  v <- d$value
  if (weekday && step == 1L) {
    wd <- format(d$date, "%u")
    v <- v - stats::ave(v, wd) + mean(v)
  }
  if (method == "diff") {
    prev <- v[match(d$date - step, d$date)]
    return(out(v - prev, NA_real_, FALSE))
  }
  if (method == "rolling") {
    grid <- seq(min(d$date), max(d$date), by = step)
    g <- v[match(grid, d$date)]
    N <- length(grid)
    half <- max(1L, as.integer(round(window / step))) %/% 2L
    i <- seq_len(N)
    lo <- pmax(1L, i - half); hi <- pmin(N, i + half)
    ok <- !is.na(g)
    cs <- c(0, cumsum(ifelse(ok, g, 0))); cn <- c(0, cumsum(ok))
    n <- cn[hi + 1] - cn[lo]
    trend <- ifelse(n >= (hi - lo + 1) / 2, (cs[hi + 1] - cs[lo]) / n, NA_real_)
    # One-sided: either half of the window under half filled (the ends of
    # the data, and the days beside a gap)
    left <- cn[i] - cn[lo]; right <- cn[hi + 1] - cn[i + 1]   # the day itself in neither
    edge <- pmin(left, right) < half / 2
    k <- match(d$date, grid)
    return(out(v - trend[k], trend[k], edge[k]))
  }
  # loess
  x <- as.numeric(d$date)
  stretch <- cumsum(c(TRUE, diff(x) > 28))
  trend <- rep(NA_real_, length(v)); edge <- rep(FALSE, length(v))
  for (st in unique(stretch)) {
    k <- which(stretch == st)
    if (length(k) < 10) next
    span <- min(1, max(90 / (diff(range(x[k])) + 1), 6 / length(k)))
    fit <- stats::loess(v[k] ~ x[k], span = span, degree = 1)
    trend[k] <- stats::fitted(fit)
    edge[k] <- x[k] - min(x[k]) < 45 | max(x[k]) - x[k] < 45
  }
  out(v - trend, trend, edge)
}

# The name of what a detrend removes, for titles and notes.
analytics_detrend_name <- function(detrend, window = 56L, smooth = "7d") {
  switch(detrend, none = "", rolling = sprintf("%d-day mean", window), loess = "LOESS trend",
         diff = if (smooth == "weekly") "change from the week before" else "change from the day before")
}

# Suffix for a series' label: what was removed from it ("" when nothing).
analytics_detrend_label <- function(s, detrend, window = 56L, smooth = "7d") {
  if (detrend == "none" || s$agg == "sparse") return("")
  wk <- if (smooth == "daily" && s$variable %in% analytics_weekday_vars) " \u2212 weekday effect" else ""
  if (detrend == "diff") paste0(wk, ", ", analytics_detrend_name(detrend, window, smooth))
  else paste0(wk, " \u2212 ", analytics_detrend_name(detrend, window, smooth))
}

# One series (a row of analytics_series), smoothed, then detrended. Returns
# date, value, raw, trend, edge. Every view gets its values from here.
analytics_values <- function(daily, s, smooth = "7d", detrend = "none", window = 56L) {
  rows <- daily %>% filter(variable == s$variable)
  if (!"source" %in% names(rows)) rows$source <- NA_character_
  rows <- if (s$era == "homogenised") filter(rows, era == "homogenised") else
    filter(rows, era != "homogenised") %>%
      # The era is the source unless the row names its own (one era, "all")
      mutate(source = if (n_distinct(era) > 1) coalesce(source, era) else source)
  if (s$agg == "sparse") detrend <- "none"
  # Within each era: a device's step never enters a mean or a trend
  # (a homogenised series is one era)
  by_era <- split(rows, rows$era)
  purrr::map(by_era, \(r) {
    smooth_series(r, s$agg, smooth) %>%
      detrend_series(detrend, window, weekday = s$variable %in% analytics_weekday_vars,
                     step = if (smooth == "weekly") 7L else 1L) %>%
      analytics_add_source(r, smooth)
  }) %>%
    purrr::list_rbind() %>%
    arrange(date)
}

# The source of each smoothed value (see analytics_daily): the day's own, or
# a week's most frequent. NA throughout when the series has none.
analytics_add_source <- function(v, rows, smooth = "7d") {
  if (!"source" %in% names(rows) || all(is.na(rows$source))) return(mutate(v, source = NA_character_))
  src <- rows %>% filter(!is.na(source)) %>% select(date, source)
  if (smooth == "weekly") {
    src <- src %>%
      mutate(date = date - (as.integer(format(date, "%u")) - 1L)) %>%
      count(date, source) %>%
      arrange(date, desc(n), source) %>%
      distinct(date, .keep_all = TRUE) %>%
      select(date, source)
  }
  left_join(v, src, by = "date")
}

# Standardised: SDs from the mean (for the overlay of several series).
analytics_z <- function(v) (v - mean(v, na.rm = TRUE)) / stats::sd(v, na.rm = TRUE)

# X and Y paired: Y `lag` days after X (whole weeks when weekly). Returns
# date (of X), x, y, year. Detrending comes before the lag shift.
analytics_pair <- function(daily, series, x, y, lag = 0L, smooth = "7d", from = NULL,
                           detrend = "none", window = 56L) {
  get <- function(key) {
    s <- series[series$series == key, ]
    if (nrow(s) != 1) stop("analytics: unknown series ", key)
    analytics_values(daily, s, smooth, detrend, window) %>% select(date, value)
  }
  shift <- if (smooth == "weekly") 7L * as.integer(round(lag / 7)) else as.integer(lag)
  out <- get(x) %>% rename(x = value) %>%
    inner_join(get(y) %>% transmute(date = date - shift, y = value), by = "date") %>%
    mutate(year = as.integer(format(date, "%Y")))
  if (!is.null(from)) out <- filter(out, date >= from)
  out
}

# Fits offered in the scatter. LOESS is drawn for the eye only: it has no
# single number to report.
analytics_fits <- c("Straight line" = "linear", "Quadratic" = "quadratic",
                    "Log of X" = "log", "LOESS (for the eye)" = "loess")

analytics_fit_formula <- function(fit) {
  switch(fit, linear = y ~ x, quadratic = y ~ x + I(x^2), log = y ~ log(x), loess = y ~ x)
}

# The numbers for a pair, with moving-block bootstrap intervals:
#   rho     Spearman's rank correlation (any steady rise or fall), every fit
#   effect  linear: change in Y per unit of X (the slope)
#           log: change in Y per doubling of X (b * ln 2, for y = a + b ln x)
#           quadratic, loess: NA
#   r2      share of Y's variance the fitted curve explains (not for loess)
#   turn    quadratic only: X where the curve turns, if inside the data
# Rows are taken in date order; blocks keep neighbouring (autocorrelated)
# days together, so the intervals are wider than naive ones, as they should
# be. rho and effect come from the same resamples.
analytics_fit_stats <- function(x, y, fit = "linear", block = 14L, reps = 1000L, level = 0.95,
                                seed = 1L) {
  fit <- match.arg(fit, unname(analytics_fits))
  n <- length(x)
  empty <- tibble(fit = fit, rho = NA_real_, rho_low = NA_real_, rho_high = NA_real_,
                  effect = NA_real_, effect_low = NA_real_, effect_high = NA_real_,
                  r2 = NA_real_, turn = NA_real_, n = n, block = as.integer(block), note = NA_character_)
  if (fit == "log" && any(x <= 0)) {
    return(mutate(empty, note = "The log fit needs X above 0 on every day."))
  }
  effect_of <- function(x, y) {
    if (stats::var(x) == 0 || stats::var(y) == 0) return(c(NA_real_, NA_real_))
    e <- switch(fit,
      linear = stats::cor(x, y) * stats::sd(y) / stats::sd(x),
      log    = { lx <- log(x); stats::cov(lx, y) / stats::var(lx) * log(2) },
      NA_real_)
    c(stats::cor(x, y, method = "spearman"), e)
  }
  if (n < 3) return(empty)
  est <- effect_of(x, y)
  out <- mutate(empty, rho = est[[1]], effect = est[[2]])
  if (fit != "loess" && n > 3) {
    m <- stats::lm(analytics_fit_formula(fit), data = tibble(x = x, y = y))
    out$r2 <- 1 - sum(stats::residuals(m)^2) / sum((y - mean(y))^2)
    if (fit == "quadratic") {
      b <- stats::coef(m)
      t <- -b[[2]] / (2 * b[[3]])
      if (is.finite(t) && t > min(x) && t < max(x)) out$turn <- t
    }
  }
  if (n < 10 || is.na(est[[1]])) return(out)
  block <- min(as.integer(block), max(1L, n %/% 3L))
  starts <- seq_len(n - block + 1L)
  k <- ceiling(n / block)
  boot <- withr::with_seed(seed, vapply(seq_len(reps), \(i) {
    idx <- as.vector(outer(0:(block - 1L), sample(starts, k, replace = TRUE), `+`))[seq_len(n)]
    effect_of(x[idx], y[idx])
  }, numeric(2)))
  probs <- c((1 - level) / 2, 1 - (1 - level) / 2)
  q <- function(v) if (all(is.na(v))) c(NA_real_, NA_real_) else
    stats::quantile(v, probs, na.rm = TRUE, names = FALSE)
  qr <- q(boot[1, ]); qe <- q(boot[2, ])
  mutate(out, rho_low = qr[[1]], rho_high = qr[[2]], effect_low = qe[[1]], effect_high = qe[[2]],
         block = block)
}

analytics_block_len <- function(smooth) if (smooth == "weekly") 3L else 14L

# All series against all series at one lag: Spearman's rho and the number of
# paired days. Cells under min_n pairs are NA.
analytics_matrix <- function(daily, series, lag = 0L, smooth = "7d", from = NULL, min_n = NULL,
                             detrend = "none", window = 56L) {
  min_n <- min_n %||% if (smooth == "weekly") 10L else 30L
  step <- if (smooth == "weekly") "week" else "day"
  rows <- if (smooth == "weekly") as.integer(round(lag / 7)) else as.integer(lag)
  wide <- lapply(seq_len(nrow(series)), \(i) {
    analytics_values(daily, series[i, ], smooth, detrend, window) %>%
      transmute(date, value, series = series$series[i])
  }) %>%
    purrr::list_rbind() %>%
    tidyr::pivot_wider(names_from = series, values_from = value)
  keys <- intersect(series$series, names(wide))
  wide <- tibble(date = seq(min(wide$date), max(wide$date), by = step)) %>% left_join(wide, by = "date")
  X <- as.matrix(wide[keys])
  # Y one step per lag later: row i of Y holds day i + rows
  rows <- min(rows, nrow(X))
  Y <- if (rows == 0) X else rbind(X[-seq_len(rows), , drop = FALSE], matrix(NA_real_, rows, ncol(X)))
  keep <- if (is.null(from)) rep(TRUE, nrow(X)) else wide$date >= from
  X <- X[keep, , drop = FALSE]; Y <- Y[keep, , drop = FALSE]
  n <- crossprod(!is.na(X), !is.na(Y))
  rho <- suppressWarnings(stats::cor(X, Y, use = "pairwise.complete.obs", method = "spearman"))
  rho[n < min_n] <- NA
  tidyr::expand_grid(x = keys, y = keys) %>%
    mutate(rho = rho[cbind(x, y)], n = n[cbind(x, y)],
           same = unname(analytics_same_family(series, x, y)),
           rho = if_else(same, NA_real_, rho)) %>%
    select(-same)
}

# presets: analytics_presets_from_config(); checked against the variables
# before anything is written
write_analytics_tables <- function(daily, e1rm_groups = character(), presets = NULL, db_path = "db/health.db") {
  variables <- analytics_variables(daily, e1rm_groups)
  if (!is.null(presets)) presets <- check_analytics_presets(presets, variables)
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "analytics_daily", daily, overwrite = TRUE)
  DBI::dbWriteTable(con, "analytics_variables", variables, overwrite = TRUE)
  if (!is.null(presets)) DBI::dbWriteTable(con, "analytics_presets", presets, overwrite = TRUE)
  message("✓ analytics_daily written (", nrow(daily), " rows, ",
          n_distinct(daily$variable), " variables)")
  invisible(TRUE)
}

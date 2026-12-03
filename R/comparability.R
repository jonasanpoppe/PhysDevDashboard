library(dplyr)

# Comparability (Milestone 1.2: Cross-device, D): every series that crosses a device,
# sensor, model or exercise switch, and whether its values on either side
# can be compared. Shown in Analytics › Comparability; the build stops when a
# series crosses a switch and no rule here covers it, so the list can't go
# stale.
#
# Status, one of:
#   homogenised             a step (or ratio) estimated at the switch puts the
#                           eras on one scale: a derived series, with its interval
#   comparable as measured  checked, no step found (its interval spans zero)
#   not comparable          a difference no correction fixes, or none can be
#                           estimated: the reason
#
# Where each comes from:
#   vitals and steps        vitals_era_steps (R/homogenise.R): applied →
#                           homogenised; not applied → comparable as measured
#                           when the spec allows it and the interval spans
#                           zero, else not comparable with why_not
#   time in the plan's      the wrist calibration (R/wrist_calibration.R):
#   bands                   not comparable minute for minute
#   e1RM per lift           variants converted by their ratio (goals.yml):
#                           homogenised, with how the ratios set compare with
#                           those measured (R/lift_ratios.R)
#   expenditure             two runs of MacroFactor's model (before and since
#                           its reset): not comparable
#
# A series crosses a switch when it has more than one era (the homogenised
# one aside), more than one source (analytics_daily's source), or a
# homogenised era (e1RM: the variants).

comparability_statuses <- c("homogenised", "comparable as measured", "not comparable")

# Reasons for switches with no estimate behind them, by variable
comparability_fixed <- tibble::tribble(
  ~variable,          ~status,           ~detail,
  "expenditure_kcal", "not comparable",  "Two runs of MacroFactor's expenditure model, before and since its reset: each its own estimate, not one series re-estimated."
)

# A number for the table: three significant digits, no trailing zeros
comparability_num <- function(v) format(signif(v, 3), trim = TRUE, drop0trailing = TRUE)

# Each era (or source) of every series that crosses a switch, with its span:
# variable, what, first, last, in time order. daily: analytics_daily. Also
# the timeline on Analytics › Comparability (table comparability_eras).
comparability_spans <- function(daily) {
  if (!"source" %in% names(daily)) daily$source <- NA_character_
  # A series with sources: its sources only (a long break without rides has none)
  m <- daily %>% filter(era != "homogenised") %>%
    filter(!(variable %in% variable[!is.na(source)] & is.na(source))) %>%
    mutate(what = coalesce(source, era), date = as.Date(date))
  hom <- unique(daily$variable[daily$era == "homogenised"])
  m %>%
    summarise(.by = c(variable, what), first = min(date), last = max(date)) %>%
    mutate(n = n(), .by = variable) %>%
    filter(n > 1 | variable %in% hom) %>%
    select(-n) %>%
    arrange(variable, first)
}

# The series that cross a switch: variable, their eras (or sources) in time
# order with their spans. daily: analytics_daily.
comparability_crossings <- function(daily) {
  comparability_spans(daily) %>%
    summarise(.by = variable,
              eras = paste(sprintf("%s %s – %s", source_label(what), format(first, "%b %Y"), format(last, "%b %Y")),
                           collapse = "; "),
              first_switch = if (n() > 1) sort(first)[2] else as.Date(NA))
}

# Vitals and steps: from the steps at the switch
comparability_vitals <- function(steps) {
  if (is.null(steps) || !nrow(steps)) return(NULL)
  duration <- function(metric) metric %in% names(sleep_metric_variables)   # seconds
  unit_of <- function(metric, scale) {
    if (scale == "log") return("")
    if (duration(metric)) return(" min")
    if (endsWith(metric, "_pct")) return(" points")
    switch(metric, rhr = " bpm", resp = " br/min", spo2 = " %", skin_temp_dev = " °C", "")
  }
  fmt_step <- function(metric, scale, k, unit = TRUE) {
    if (scale == "log") return(paste0("× ", comparability_num(exp(k))))
    if (duration(metric)) k <- k / 60
    paste0(if (k >= 0) "+" else "−", comparability_num(abs(k)), if (unit) unit_of(metric, scale) else "")
  }
  purrr::pmap(steps, function(metric, scale, applied, step, step_low, step_high, why_not, window_days,
                              no_step_ok = FALSE, ...) {
    has_step <- !is.na(step)
    interval <- if (!has_step) "" else
      sprintf("%s (95%% interval %s to %s)", fmt_step(metric, scale, step), fmt_step(metric, scale, step_low, FALSE),
              fmt_step(metric, scale, step_high, FALSE))
    spans_zero <- has_step && step_low <= 0 && step_high >= 0
    status <- if (applied) "homogenised" else if (isTRUE(no_step_ok) && spans_zero) "comparable as measured" else
      "not comparable"
    detail <- switch(status,
      "homogenised" = sprintf("Step at the switch %s, from the %d days either side; Fitbit moved by it in the homogenised series.",
                              interval, window_days),
      "comparable as measured" = sprintf("No step found at the switch: %s spans zero.", interval),
      "not comparable" = paste0(toupper(substr(why_not, 1, 1)), substring(why_not, 2),
                                if (has_step) sprintf(" (step at the switch %s).", interval) else "."))
    tibble(variable = unname(c(sleep_metric_variables, setNames(metric, metric))[metric]),
           status = status, detail = detail,
           # Body › Vitals shows sleep, but not its stages or shares
           evidence = paste0(if (applied) "Analytics › Compare: the homogenised series and its note"
                             else "Analytics › Compare: the series coloured by device",
                             if (metric %in% vitals_panels$metric) "; Body › Vitals" else ""))   # R/plot_vitals.R
  }) %>%
    purrr::list_rbind()
}

# Time in the plan's bands across heart-rate sensors
comparability_zone_time <- function(variables, calibration) {
  cal <- calibration$calibration
  detail <- if (is.null(cal) || !nrow(cal) || is.na(cal$offset)) {
    "Wrist sensors and the chest strap read differently, and no calibration was possible (the watch's all-day readings are missing)."
  } else {
    sprintf(paste("Checked on %d strap rides against the watch's readings during them: level within %s bpm, but the",
                  "wrist puts %d%% of the strap's zone 2 time in a lower zone (contact losses, scatter). An offset",
                  "doesn't fix that: one series, coloured by sensor."),
            cal$n_rides, comparability_num(max(abs(c(cal$offset_low, cal$offset_high)))),
            round(100 * cal$zone2_read_lower))
  }
  tibble(variable = variables, status = "not comparable", detail = detail,
         evidence = "Below: the zone check; Analytics › Compare: the series coloured by sensor")
}

# e1RM per lift: variants by their ratio
comparability_e1rm <- function(variables, fc, ratios) {
  refs <- unlist(fc$exercises %||% list())
  purrr::map(variables, function(v) {
    key <- names(refs)[e1rm_variable(unname(refs)) == v]
    # The variants with a ratio set (those only measured convert nothing)
    r <- if (is.null(ratios) || !length(key)) NULL else ratios[ratios$lift == key[1] & !is.na(ratios$configured), ]
    used <- if (is.null(r)) 0 else sum(!r$placeholder & !is.na(r$configured))
    check <- if (is.null(r) || !nrow(r)) "" else {
      n <- function(st) sum(r$status == st & !r$placeholder)
      sprintf(" Measured from your sessions: %d within the interval, %d outside, %d with too few pairs%s.",
              n("set ratio within the interval"), n("set ratio outside the interval"), n("too few pairs"),
              if (any(r$placeholder)) sprintf("; %d placeholder(s) left out", sum(r$placeholder)) else "")
    }
    names_used <- if (is.null(r)) character() else r$variant[!r$placeholder & !is.na(r$configured)]
    tibble(variable = v,
           eras = paste0(refs[[key[1]]], if (length(names_used)) paste0(" and its variants: ", paste(names_used, collapse = ", ")) else ""),
           status = if (used > 0) "homogenised" else "comparable as measured",
           detail = if (used > 0) sprintf("%d variant(s) converted onto the lift by the ratio set in goals.yml.%s", used, check)
                    else sprintf("Only the lift itself: no variant converted.%s", check),
           evidence = "Analytics › Variant ratios: measured and set")
  }) %>%
    purrr::list_rbind()
}

# The table. daily: analytics_daily; variables: analytics_variables; steps:
# vitals_era_steps; calibration: calibrate_wrist()'s list; fc:
# strength_forecast (goals.yml); ratios: measure_lift_ratios()$ratios.
build_comparability <- function(daily, variables, steps = NULL, calibration = NULL, fc = NULL, ratios = NULL) {
  if (!"source" %in% names(daily)) daily$source <- NA_character_
  crossing <- comparability_crossings(daily)
  sourced <- unique(daily$variable[daily$era != "homogenised" & !is.na(daily$source)])
  rules <- bind_rows(
    comparability_vitals(steps),
    if (length(sourced)) comparability_zone_time(sourced, calibration),
    comparability_e1rm(grep("^e1rm_", crossing$variable, value = TRUE), fc %||% list(), ratios),
    mutate(comparability_fixed, evidence = NA_character_)
  ) %>%
    distinct(variable, .keep_all = TRUE)
  missing <- setdiff(crossing$variable, rules$variable)
  if (length(missing)) {
    stop("Comparability: ", paste(missing, collapse = ", "), " cross(es) a switch with no rule in ",
         "R/comparability.R; add one (homogenised, comparable as measured or not comparable, with the reason).",
         call. = FALSE)
  }
  out <- crossing %>%
    inner_join(rules, by = "variable", suffix = c("", "_rule")) %>%
    mutate(eras = if ("eras_rule" %in% names(.)) coalesce(eras_rule, eras) else eras) %>%
    left_join(select(variables, variable, label, group), by = "variable") %>%
    mutate(status = factor(status, levels = comparability_statuses)) %>%
    arrange(status, match(group, unique(analytics_registry$group)), label) %>%
    mutate(status = as.character(status)) %>%
    select(variable, label, group, eras, first_switch, status, detail, evidence)
  stopifnot(all(out$status %in% comparability_statuses))
  out
}

# spans: comparability_spans() (the timeline), optional
write_comparability_tables <- function(comparability, spans = NULL, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "comparability", comparability, overwrite = TRUE)
  if (!is.null(spans)) {
    DBI::dbWriteTable(con, "comparability_eras",
                      spans %>% filter(variable %in% comparability$variable) %>% mutate(what = source_label(what)),
                      overwrite = TRUE)
  }
  message(sprintf("✓ comparability: %d series across a switch (%s)", nrow(comparability),
                  paste(sprintf("%d %s", as.integer(table(factor(comparability$status, comparability_statuses))),
                                comparability_statuses), collapse = ", ")))
  invisible(TRUE)
}

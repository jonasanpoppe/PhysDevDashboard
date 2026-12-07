library(dplyr)

# The forecasts' track record (Milestone 1.3: Backtest, step 0): each forecast
# refitted from past dates (origins) with only the data up to them, its
# prediction at each horizon checked against what happened. Per forecast and
# horizon: the typical error, the bias, how often the outcome fell inside the
# band (against the band's nominal coverage), and the skill against a naive
# forecast. Plain functions; the build writes forecast_backtest and
# forecast_track_record, Analytics › Track record shows them.
#
#   strength  every lift category with a target (strength_targets), on its
#             main lift: the plateau curve (R/forecast.R, forecast_lift()),
#             with the main lift's own ceiling, or its parent's scaled by the
#             variant ratio (the front squat on the squat's), the p50
#             aptitude as the prediction, p10-p90 as the band (nominal 80%);
#             naive: the last session best carried forward. Every round in
#             the history counts (a round starts after a break of more than
#             round_gap_days), each fitted from its own start; origins whose
#             round has too few sessions to fit, or no session in the 4
#             weeks before, are left out. Outcome: the session best nearest
#             the horizon date, within tolerance_days (none for a date after
#             the last session: it hasn't happened yet). The target (as e1RM)
#             rides along, for the figure.
#   weight    the recent pace (trend_rate(), the same as the Weight tab and
#             the Scenarios) extrapolated in a straight line, the band
#             ± the spread of the weekly changes before the origin grown
#             with the square root of the weeks ahead (nominal 68%); naive:
#             no change. Outcome: the trend weight nearest the horizon date.
#
# The history is today's: a later export may have revised past values (the
# trend weight is a model output), so this is what the model would have
# said on the data as it stands, not what it said then. Overlapping windows
# (an origin every week, horizons up to 26: a running estimate) make the
# checks far less independent than their count suggests.

BACKTEST_DEFAULTS <- list(horizons_weeks = c(4, 8, 12, 26), step_weeks = 1, tolerance_days = 14,
                          weight_tolerance_days = 3, rate_weeks = 8, min_checks = 5,
                          coverage_slack = 0.15, round_gap_days = 90, cut_rate_kg_per_week = -0.15)

# The shares at which the misses are kept (forecast_miss_quantiles()): the
# odds of a number by a date read between them, so they run from 5% to 95%
# and say no more than that at the ends.
ODDS_PROBS <- seq(0.05, 0.95, by = 0.05)

backtest_settings <- function(app_config) {
  s <- utils::modifyList(BACKTEST_DEFAULTS, app_config$backtest %||% list())
  s$horizons_weeks <- sort(unlist(s$horizons_weeks))
  s
}

# Origins every step_weeks from `first`, while at least the shortest horizon
# can still be checked before `last`.
backtest_origins <- function(first, last, step_weeks, min_horizon_weeks) {
  first <- as.Date(first); last <- as.Date(last) - 7 * min_horizon_weeks
  if (is.na(first) || is.na(last) || first > last) return(as.Date(character()))
  seq(first, last, by = 7 * step_weeks)
}

# The measured value nearest `date` within tol days (NA if none).
nearest_value <- function(dates, values, date, tol) {
  d <- abs(as.numeric(as.Date(dates) - as.Date(date)))
  if (!length(d) || min(d) > tol) return(NA_real_)
  values[which.min(d)]
}

# ── Strength ───────────────────────────────────────────────────────────────────

# Where each session's round starts: the first session after a break of
# more than gap_days.
round_starts <- function(dates, gap_days) {
  dates <- as.Date(dates)
  new <- c(TRUE, diff(dates) > gap_days)
  dates[new][cumsum(new)]
}

# One lift category: st is a row in forecast_lift()'s shape for its main
# lift (backtest_lift_settings()); target its target as e1RM.
backtest_strength_lift <- function(sessions, st, target = NA_real_, s = BACKTEST_DEFAULTS) {
  all <- sessions %>% filter(lift == st$exercise) %>% transmute(date = as.Date(date), e1rm) %>% arrange(date)
  if (nrow(all) < st$min_sessions_fit) return(NULL)
  all$round_start <- round_starts(all$date, s$round_gap_days)
  origins <- backtest_origins(all$date[st$min_sessions_fit], max(all$date), s$step_weeks,
                              min(s$horizons_weeks))
  purrr::map(origins, \(origin) {
    before <- all[all$date <= origin, ]
    last <- utils::tail(before, 1)
    if (!nrow(last) || last$date < origin - 28) return(NULL)            # in a break: nothing to forecast from
    if (sum(before$round_start == last$round_start) < st$min_sessions_fit) return(NULL)
    st$round_start <- last$round_start
    upto <- sessions %>% filter(as.Date(date) <= origin)
    fl <- tryCatch(forecast_lift(upto, st), error = function(e) NULL)
    if (is.null(fl) || !fl$fitted || !all(fl$params$fitted)) return(NULL)   # a failed fit falls back
    p <- fl$params
    at <- function(band, when) {
      q <- p[p$band == band, ]
      plateau_curve(fl$t_now + as.numeric(when - fl$from) / MONTH_DAYS, q$c, q$y0, q$tau)
    }
    when <- origin + 7 * s$horizons_weeks
    tibble(forecast = "strength", series = st$lift, origin = origin, horizon_weeks = s$horizons_weeks,
           date = when,
           predicted = at("p50", when), low = at("p10", when), high = at("p90", when),
           naive = last$e1rm,
           actual = purrr::map_dbl(when, \(d) if (d > max(all$date)) NA_real_   # not happened yet
                                    else nearest_value(all$date, all$e1rm, d, s$tolerance_days)),
           nominal = 0.8, target = target, round_start = last$round_start)
  }) %>% purrr::list_rbind()
}

# forecast_lift()'s settings for each category with a target: its main lift
# with the ceiling of the lift the forecast covers (strength_forecast
# exercises), or of its parent scaled by the variant ratio (variants).
# settings: strength_forecast$settings; targets: strength_targets (group,
# main_lift, target_e1rm_kg); goals: goals.yml (resolved). Categories whose
# main lift has no forecast are left out.
backtest_lift_settings <- function(settings, targets, goals) {
  purrr::map(seq_len(nrow(targets)), \(i) {
    t <- targets[i, ]
    f <- if (!is.na(t$main_lift)) forecast_for(t$main_lift, goals)
    base <- if (!is.null(f)) settings[settings$lift == f$lift, ]
    if (is.null(base) || !nrow(base)) return(NULL)
    base %>% mutate(lift = t$group, exercise = t$main_lift, elite_kg = elite_kg * (f$variant_ratio %||% 1),
                    start_date = as.Date(NA), start_e1rm_kg = NA_real_, target = t$target_e1rm_kg)
  }) %>% purrr::list_rbind()
}

backtest_strength <- function(sessions, lift_settings, s = BACKTEST_DEFAULTS) {
  if (is.null(lift_settings) || !nrow(lift_settings)) return(NULL)
  purrr::map(seq_len(nrow(lift_settings)), \(i) {
    st <- lift_settings[i, ]
    backtest_strength_lift(sessions, st, st$target, s)
  }) %>% purrr::list_rbind()
}

# ── Weight ─────────────────────────────────────────────────────────────────────

# daily: weight_daily (date, trend_kg). An origin counts when the trend has
# a value within a week before it and trend_rate() has enough days.
backtest_weight <- function(daily, target = NA_real_, s = BACKTEST_DEFAULTS) {
  d <- daily %>% filter(!is.na(trend_kg)) %>% transmute(date = as.Date(date), trend_kg) %>% arrange(date)
  if (nrow(d) < 14) return(NULL)
  origins <- backtest_origins(min(d$date) + 7 * s$rate_weeks, max(d$date), s$step_weeks,
                              min(s$horizons_weeks))
  purrr::map(origins, \(origin) {
    w <- d %>% filter(date <= origin)
    if (!nrow(w) || max(w$date) < origin - 7) return(NULL)
    rate <- trend_rate(w, s$rate_weeks)
    if (is.na(rate)) return(NULL)
    now_kg <- utils::tail(w$trend_kg, 1)
    now <- max(w$date)
    # The weekly changes before the origin: their spread is the band's
    weekly <- purrr::map_dbl(0:s$rate_weeks, \(k) nearest_value(w$date, w$trend_kg, now - 7 * k, 1))
    if (sum(!is.na(diff(weekly))) < 4) return(NULL)
    sd_week <- stats::sd(diff(weekly), na.rm = TRUE)
    when <- origin + 7 * s$horizons_weeks
    weeks_ahead <- as.numeric(when - now) / 7
    pred <- now_kg + rate * weeks_ahead
    tibble(forecast = "weight", series = "trend weight", origin = origin, horizon_weeks = s$horizons_weeks,
           date = when, predicted = pred, low = pred - sd_week * sqrt(weeks_ahead),
           high = pred + sd_week * sqrt(weeks_ahead), naive = now_kg,
           actual = purrr::map_dbl(when, \(x) if (x > max(d$date)) NA_real_   # not happened yet
                                    else nearest_value(d$date, d$trend_kg, x, s$weight_tolerance_days)),
           nominal = 0.68, target = target, round_start = as.Date(NA))
  }) %>% purrr::list_rbind()
}

# ── Both, and the summary ──────────────────────────────────────────────────────

BACKTEST_COLUMNS <- tibble(forecast = character(), series = character(), origin = as.Date(character()),
                           horizon_weeks = numeric(), date = as.Date(character()), predicted = numeric(),
                           low = numeric(), high = numeric(), naive = numeric(), actual = numeric(),
                           nominal = numeric(), target = numeric(), round_start = as.Date(character()))

# Whether each origin lay in a cut (Milestone 1.6: Target odds, step 3): the
# trend weight's pace over the rate_weeks before it (trend_rate(), as the
# Weight tab), a cut at cut_rate_kg_per_week or faster. "no weight" before
# the weight data starts or in a gap of more than a week.
backtest_phase <- function(bt, daily, s = BACKTEST_DEFAULTS) {
  d <- daily %>% filter(!is.na(trend_kg)) %>% transmute(date = as.Date(date), trend_kg) %>% arrange(date)
  origins <- unique(bt$origin)
  rate <- vapply(origins, \(o) {
    w <- d[d$date <= o, ]
    if (!nrow(w) || max(w$date) < o - 7 || min(w$date) > o - 7 * s$rate_weeks) return(NA_real_)
    trend_rate(w, s$rate_weeks)
  }, numeric(1))
  bt %>% left_join(tibble(origin = origins, origin_rate = rate), by = "origin") %>%
    mutate(phase = case_when(is.na(origin_rate) ~ "no weight",
                             origin_rate <= s$cut_rate_kg_per_week ~ "cut", TRUE ~ "not cut"))
}

# Every check with an outcome; the outcomes still in the future (or without a
# measurement near the date) dropped. lift_settings: backtest_lift_settings();
# weight_target: the weight goal's target (kg).
build_backtest <- function(sessions, lift_settings, daily, weight_target = NA_real_, s = BACKTEST_DEFAULTS) {
  bind_rows(BACKTEST_COLUMNS, backtest_strength(sessions, lift_settings, s), backtest_weight(daily, weight_target, s)) %>%
    filter(!is.na(actual)) %>%
    backtest_phase(daily, s) %>%
    mutate(error = predicted - actual, inside = actual >= low & actual <= high) %>%
    arrange(forecast, series, horizon_weeks, origin)
}

# Per forecast, series and horizon (strength also pooled over its lifts as
# "all lifts", when there are two or more): n, the median absolute error and the naive one, the bias
# (median error; for strength + is optimistic, for weight - is: the
# prediction lighter than the outcome), coverage against nominal, skill
# (1 - error / naive error) and a status. A failed check only says so.
track_record <- function(bt, s = BACKTEST_DEFAULTS) {
  lifts <- bt %>% filter(forecast == "strength")
  pooled <- if (n_distinct(lifts$series) >= 2) mutate(lifts, series = "all lifts")
  bind_rows(bt, pooled) %>%
    summarise(n = n(), mae = stats::median(abs(error)), naive_mae = stats::median(abs(naive - actual)),
              bias = stats::median(error), coverage = mean(inside), nominal = first(nominal),
              .by = c(forecast, series, horizon_weeks)) %>%
    mutate(skill = if_else(naive_mae > 0, 1 - mae / naive_mae, NA_real_),
           status = case_when(n < s$min_checks ~ "too few checks",
                              is.na(skill) | skill <= 0 ~ "no skill",
                              coverage < nominal - s$coverage_slack ~ "band too narrow",
                              TRUE ~ "passes")) %>%
    arrange(forecast, series == "all lifts", series, horizon_weeks)
}

# One line per row, for the page: "12 weeks ahead: off by 2.1 kg typically,
# inside its band in 7 of 10 checks (80% expected), beats the naive forecast
# by 30%"
track_record_line <- function(tr) {
  beats <- case_when(is.na(tr$skill) ~ "no naive error to compare",
                     tr$skill > 0 ~ sprintf("beats the naive forecast by %d%%", round(100 * tr$skill)),
                     TRUE ~ sprintf("worse than the naive forecast by %d%%", round(-100 * tr$skill)))
  sprintf("%d weeks ahead: off by %.1f kg typically, inside its band in %d of %d checks (%d%% expected), %s",
          as.integer(tr$horizon_weeks), tr$mae, as.integer(round(tr$n * tr$coverage)), tr$n,
          as.integer(round(100 * tr$nominal)), beats)
}

# Every forecast the page can show, so one without checks says why: each
# category with a target (its main lift, its target as e1RM) and the
# weight. targets: strength_targets; lift_settings: backtest_lift_settings().
backtest_series <- function(bt, targets, lift_settings, weight_target = NA_real_) {
  n <- function(f, x) sum(bt$forecast == f & bt$series == x & bt$horizon_weeks == min(bt$horizon_weeks, Inf))
  strength <- targets %>%
    transmute(forecast = "strength", series = group, measure = main_lift, target = target_e1rm_kg) %>%
    mutate(checks = vapply(series, \(x) n("strength", x), integer(1)),
           why_none = case_when(checks > 0 ~ NA_character_,
                                !series %in% (lift_settings$lift %||% character()) ~
                                  sprintf("%s has no forecast (strength_forecast exercises or variants)", measure),
                                TRUE ~ sprintf("%s never had enough sessions in one round to fit the curve", measure)))
  weight <- tibble(forecast = "weight", series = "trend weight", measure = "trend weight", target = weight_target,
                   checks = n("weight", "trend weight"),
                   why_none = if (n("weight", "trend weight") > 0) NA_character_ else "too little trend weight history")
  bind_rows(strength, weight)
}

# ── Calibrated bands ───────────────────────────────────────────────────────────

# How far the outcome fell from the forecast, per forecast, series (with its
# measure: the exercise, or "trend weight") and horizon: the quantiles of
# actual − predicted that make the band hold its nominal share (strength
# 80%: 10th–90th; weight 68%: 16th–84th), and the median miss (Milestone
# 1.6: Target odds): the curve plus it is the corrected forecast, the middle
# an honest 50% needs. A model output, labelled "calibrated by the backtest"
# wherever it is shown. series: backtest_series().
forecast_calibration <- function(bt, series = NULL, min_checks = BACKTEST_DEFAULTS$min_checks) {
  if (is.null(bt) || !nrow(bt)) {
    return(tibble(forecast = character(), series = character(), measure = character(), horizon_weeks = numeric(),
                  n = integer(), low_offset = numeric(), median_offset = numeric(), high_offset = numeric(),
                  nominal = numeric()))
  }
  out <- bt %>%
    mutate(off = actual - predicted) %>%
    summarise(n = n(), nominal = first(nominal),
              low_offset = stats::quantile(off, (1 - nominal) / 2, names = FALSE),
              median_offset = stats::median(off),
              high_offset = stats::quantile(off, 1 - (1 - nominal) / 2, names = FALSE),
              .by = c(forecast, series, horizon_weeks)) %>%
    filter(n >= min_checks)
  measures <- if (!is.null(series)) distinct(series, forecast, series, measure) else
    distinct(out, forecast, series) %>% mutate(measure = series)
  out %>% left_join(measures, by = c("forecast", "series")) %>%
    select(forecast, series, measure, horizon_weeks, n, low_offset, median_offset, high_offset, nominal) %>%
    arrange(forecast, series, horizon_weeks)
}

# The misses as quantiles (actual − predicted at each share in probs), per
# forecast, series, horizon and phase: "all" (what the odds use) and, where
# there are min_checks, "cut" and "not cut" (backtest_phase()), to compare.
# The odds of a number by a date and its inverse read from these.
forecast_miss_quantiles <- function(bt, series = NULL, min_checks = BACKTEST_DEFAULTS$min_checks,
                                    probs = ODDS_PROBS) {
  empty <- tibble(forecast = character(), series = character(), measure = character(), phase = character(),
                  horizon_weeks = numeric(), n = integer(), p = numeric(), miss = numeric())
  if (is.null(bt) || !nrow(bt)) return(empty)
  bt <- mutate(bt, off = actual - predicted)
  phased <- if ("phase" %in% names(bt)) filter(bt, phase %in% c("cut", "not cut"))
  out <- bind_rows(mutate(bt, phase = "all"), phased) %>%
    summarise(n = n(), p = list(probs), miss = list(stats::quantile(off, probs, names = FALSE)),
              .by = c(forecast, series, phase, horizon_weeks)) %>%
    filter(n >= min_checks) %>%
    tidyr::unnest(c(p, miss))
  measures <- if (!is.null(series)) distinct(series, forecast, series, measure) else
    distinct(out, forecast, series) %>% mutate(measure = series)
  bind_rows(empty, out %>% left_join(measures, by = c("forecast", "series"))) %>%
    select(names(empty)) %>%
    arrange(forecast, series, phase, horizon_weeks, p)
}

# The median miss in a cut and outside one, for Track record. A constant so
# the tests run the page's own query (the column is `miss`: OFFSET is a
# reserved word in SQL).
MISS_BY_PHASE_SQL <- "SELECT forecast, series, phase, horizon_weeks, n, miss FROM forecast_miss_quantiles
                      WHERE phase IN ('cut', 'not cut') AND abs(p - 0.5) < 1e-9"

# The misses for one measure and phase (default "all"); NULL when none
miss_quantiles_for <- function(mq, measure, phase = "all") {
  if (is.null(mq) || !nrow(mq)) return(NULL)
  out <- mq[mq$measure == measure & mq$phase == phase, ]
  if (nrow(out)) out else NULL
}

# The miss at each share, `weeks` ahead: interpolated between the horizons
# from 0 at 0 weeks, held beyond the longest (as calibrated_offsets()).
# Interpolating each share alike keeps them in order. Named by share.
miss_at <- function(mq, weeks) {
  by_p <- split(mq, mq$p)
  vapply(by_p, \(x) {
    x <- arrange(x, horizon_weeks)
    stats::approx(c(0, x$horizon_weeks), c(0, x$miss), xout = max(weeks, 0), rule = 2)$y
  }, numeric(1))
}

# The odds of reaching `target` by `date`, and what is likely then, from a
# forecast curve (date, value: the p50 curve) and its misses (one measure
# and phase of forecast_miss_quantiles()). The weeks ahead count from the
# curve's first date (as calibrated_curve()). scale: from the curve's unit to
# the target's (the single ratio for kg on the bar). The same function for
# Strength and the Scenarios. direction: "up" (a lift: reaching means at
# least the target) or "down" (the weight: at most).
#   odds     P(outcome ≥ target), or ≤ for "down", read between the kept
#            shares: 0.05 and 0.95 mean "at most" and "at least" (edge TRUE)
#   middle   the corrected forecast that day: the curve plus the median miss
#   number(share)  the inverse: the value reached with that probability
target_odds <- function(curve, mq, target, date, scale = 1, direction = c("up", "down")) {
  direction <- match.arg(direction)
  none <- list(odds = NA_real_, edge = NA, middle = NA_real_, predicted = NA_real_, weeks = NA_real_,
               number = function(share) NA_real_)
  if (is.null(mq) || is.null(curve) || !nrow(curve) || is.na(date)) return(none)
  curve <- arrange(curve, date)
  date <- as.Date(date)
  weeks <- as.numeric(date - min(as.Date(curve$date))) / 7
  if (weeks < 0) return(none)
  predicted <- stats::approx(as.numeric(as.Date(curve$date)), curve$value, xout = as.numeric(date), rule = 2)$y * scale
  off <- miss_at(mq, weeks) * scale
  probs <- as.numeric(names(off))
  values <- predicted + off
  # Reached with probability `share`: at least it (up) or at most it (down)
  number <- function(share) predicted +
    stats::approx(probs, off, xout = if (direction == "up") 1 - share else share, rule = 2)$y
  below <- if (is.na(target)) NA_real_ else stats::approx(values, probs, xout = target, rule = 2, ties = mean)$y
  odds <- if (direction == "up") 1 - below else below
  list(odds = odds, edge = !is.na(odds) && (odds <= min(probs) + 1e-9 || odds >= max(probs) - 1e-9),
       middle = number(0.5), predicted = predicted, weeks = weeks, number = number)
}

# "34%", "at most 5%", "at least 95%"
fmt_odds <- function(odds, edge = FALSE) {
  if (is.na(odds)) return("–")
  if (isTRUE(edge)) return(if (odds < 0.5) sprintf("at most %d%%", round(100 * odds)) else
    sprintf("at least %d%%", round(100 * odds)))
  sprintf("%d%%", round(100 * odds))
}

# The calibrated band's offsets `weeks` ahead (vectors): interpolated between
# the horizons, from 0 at 0 weeks; beyond the longest horizon held at its
# value (no evidence further out). The band never narrows further ahead: a
# horizon measured narrower than a shorter one (fewer, overlapping checks)
# keeps the shorter one's width. cal: the rows of forecast_calibration for
# one forecast and series. NULL when there are none.
calibrated_offsets <- function(cal, weeks) {
  if (is.null(cal) || !nrow(cal)) return(NULL)
  cal <- arrange(cal, horizon_weeks)
  h <- c(0, cal$horizon_weeks)
  at <- function(v) stats::approx(h, v, xout = pmax(weeks, 0), rule = 2)$y
  list(low = at(cummin(c(0, cal$low_offset))), high = at(cummax(c(0, cal$high_offset))),
       mid = if ("median_offset" %in% names(cal)) at(c(0, cal$median_offset)) else 0 * weeks)
}

# The calibration for an exercise (strength) or the weight
calibration_for <- function(calibration, measure) {
  if (is.null(calibration) || !nrow(calibration)) return(NULL)
  out <- calibration[calibration$measure == measure, ]
  if (nrow(out)) out else NULL
}

# A forecast curve's calibrated band: curve (date, e1rm) from its first date
# on, plus the offsets that far ahead, and the corrected middle (the curve
# plus the median miss). NULL without a calibration.
calibrated_curve <- function(curve, cal) {
  if (is.null(cal) || is.null(curve) || !nrow(curve)) return(NULL)
  curve <- arrange(curve, date)
  o <- calibrated_offsets(cal, as.numeric(as.Date(curve$date) - min(as.Date(curve$date))) / 7)
  tibble(date = as.Date(curve$date), mid = curve$e1rm, low = curve$e1rm + o$low, high = curve$e1rm + o$high,
         corrected = curve$e1rm + o$mid)
}

# When the calibrated band's edges reach `target`: early (the high edge) and
# late (the low edge); NA when not within the curve
calibrated_reach <- function(cc, target) {
  first <- function(v) { i <- which(v >= target - 1e-9); if (length(i)) cc$date[i[1]] else as.Date(NA) }
  if (is.null(cc) || is.na(target)) return(list(early = as.Date(NA), late = as.Date(NA)))
  list(early = first(cc$high), late = first(cc$low))
}

# The odds of each strength target by its date, on the bar: the p50 curve of
# the lift's forecast (strength_forecast curve) and its misses ("all"). One
# row per forecast lift with a target. settings: strength_forecast settings;
# targets: strength_targets (main_lift, target_kg on the bar, target_date).
strength_target_odds <- function(settings, curve, targets, mq) {
  empty <- tibble(lift = character(), exercise = character(), target_kg = numeric(), date = as.Date(character()),
                  odds = numeric(), edge = logical(), middle_kg = numeric(), weeks = numeric())
  out <- purrr::map(seq_len(nrow(settings)), \(i) {
    st <- settings[i, ]
    t <- targets[targets$main_lift %in% st$exercise, ]
    if (!nrow(t) || is.na(t$target_kg[1])) return(NULL)
    cv <- curve %>% filter(lift == st$lift, band == "p50") %>% transmute(date = as.Date(date), value = e1rm)
    o <- target_odds(cv, miss_quantiles_for(mq, st$exercise), t$target_kg[1], t$target_date[1], scale = st$single_ratio)
    tibble(lift = st$lift, exercise = st$exercise, target_kg = t$target_kg[1], date = as.Date(t$target_date[1]),
           odds = o$odds, edge = o$edge, middle_kg = o$middle, weeks = o$weeks)
  })
  bind_rows(empty, purrr::list_rbind(purrr::compact(out)))
}

write_strength_target_odds <- function(odds, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "strength_target_odds", odds, overwrite = TRUE)
  message("✓ strength_target_odds written (", nrow(odds), " targets)")
  invisible(odds)
}

write_backtest_tables <- function(bt, series = NULL, s = BACKTEST_DEFAULTS, db_path = "db/health.db") {
  tr <- track_record(bt, s)
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "forecast_backtest", bt, overwrite = TRUE)
  DBI::dbWriteTable(con, "forecast_track_record", tr, overwrite = TRUE)
  if (!is.null(series)) DBI::dbWriteTable(con, "forecast_backtest_series", series, overwrite = TRUE)
  cal <- forecast_calibration(bt, series, s$min_checks)
  DBI::dbWriteTable(con, "forecast_calibration", cal, overwrite = TRUE)
  mq <- forecast_miss_quantiles(bt, series, s$min_checks)
  DBI::dbWriteTable(con, "forecast_miss_quantiles", mq, overwrite = TRUE)
  failed <- tr %>% filter(status %in% c("no skill", "band too narrow"))
  message("✓ forecast_backtest written (", nrow(bt), " checks)",
          if (nrow(failed)) paste0("; ", nrow(failed), " forecast/horizon pairs fail their check (Analytics › Track record)"))
  invisible(list(backtest = bt, track_record = tr, calibration = cal, miss_quantiles = mq))
}

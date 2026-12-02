library(dplyr)

# Data checks against your own history (Milestone 1.1: Clean inputs): a measured daily
# value far from the days around it is flagged, with the reason; nothing is
# dropped or edited. Runs on analytics_daily, which holds every daily
# variable per device era in one shape (R/analytics.R), so one rule covers
# weight, vitals, intake and steps.
#
# The rule: for each series (variable and era), a day's value against the
# median of the days within `window_days` before and after it (the day
# itself left out), scaled by their MAD (x 1.4826, an SD for normal data):
# a robust z of `robust_z` or more is flagged. The scale is never smaller
# than the series' reading resolution (reading_resolution(): 1 for whole
# numbers, 0.1 for one decimal): a device that reads in whole breaths or
# percent gives a MAD of 0 on most days, which would leave them unjudged,
# and a spread finer than the device reads isn't real. At least
# `min_neighbours` values around it, or the day isn't judged. Checked: `variables`, the
# sensor readings by default (scale weight, resting HR, HRV, breathing
# rate, SpO2, skin temperature), each device era on its own. Not this rule:
# behaviour (steps, sleep length, intake: a spike there is mostly real;
# their own rules: a day the device wasn't worn, underreported intake),
# model outputs, and the homogenised series (derived from the eras).
#
# Intake has a rule of its own (underreported_intake()): a day logged at
# less than `intake_share` of the typical intake of the days around it
# (their median, the same window) was most likely not logged in full, and a
# day of 0 kcal had nothing logged. Flagged, never dropped; the Weight
# page's averages leave them out and show what they would be with them.
#
# The device not worn (device_not_worn()): steps and sleep are behaviour,
# but a day under a floor (`not_worn`: steps, hours of sleep) says the
# device was off most of the day or night, not that you sat still: far
# under any day it records while worn. Each device era on its own; the
# Weight page's weekly steps leave those days out, with their effect shown.
#
# Settings: data_checks in config/app.yml (defaults below; intake_share:
# null switches the intake rule off; a not_worn floor set to null switches
# that variable's rule off). Reviewed flags:
# config/data_flags_reviewed.csv (date, variable, era, note): reviewed and
# accepted as real; they stay listed, marked as such.

data_check_defaults <- list(window_days = 14L, robust_z = 5, min_neighbours = 10L,
                            variables = c("scale_kg", "rhr", "hrv", "resp", "spo2", "skin_temp_dev"),
                            intake_share = 0.5,
                            not_worn = list(steps = 1000, sleep_h = 2))

data_check_settings <- function(app_cfg) {
  s <- utils::modifyList(data_check_defaults, app_cfg$data_checks %||% list())
  ok <- is.numeric(s$window_days) && s$window_days >= 3 && is.numeric(s$robust_z) && s$robust_z > 0 &&
    is.numeric(s$min_neighbours) && s$min_neighbours >= 3 &&
    (is.null(s$intake_share) || (is.numeric(s$intake_share) && s$intake_share > 0 && s$intake_share < 1)) &&
    all(vapply(s$not_worn %||% list(), \(x) is.numeric(x) && length(x) == 1 && x > 0, logical(1))) &&
    all(names(s$not_worn) %in% names(not_worn_text))
  if (!ok) stop("config/app.yml, data_checks: window_days >= 3, robust_z > 0, min_neighbours >= 3, ",
                "intake_share between 0 and 1 (or null), not_worn floors > 0 for ",
                paste(names(not_worn_text), collapse = " and "), call. = FALSE)
  s
}

# One series (date, value; sorted or not): each day's median and robust
# scale of its neighbours, the robust z
robust_z_series <- function(date, value, window_days = 14L, min_neighbours = 10L, min_scale = 0) {
  o <- order(date); d <- as.numeric(as.Date(date)[o]); v <- value[o]
  lo <- findInterval(d - window_days, d, left.open = TRUE) + 1L
  hi <- findInterval(d + window_days, d)
  res <- vapply(seq_along(d), function(i) {
    idx <- setdiff(lo[i]:hi[i], i)
    nb <- v[idx]; nb <- nb[!is.na(nb)]
    if (length(nb) < min_neighbours || is.na(v[i])) return(c(NA_real_, NA_real_, NA_real_))
    m <- stats::median(nb); s <- max(stats::mad(nb), min_scale)   # mad() is already x 1.4826
    c(m, s, if (s > 0) (v[i] - m) / s else NA_real_)
  }, numeric(3))
  out <- tibble(median = res[1, ], scale = res[2, ], z = res[3, ])
  out[order(o), ]
}

# Underreported intake: each day's calories against the typical intake of
# the days around it (their median, the day itself left out). Below
# intake_share of it: underreported (0 kcal: nothing logged). One function
# for the Data checks page and the Weight page's averages
# (build_weight_daily()), so the two flag the same days.
underreported_intake <- function(date, kcal, settings = data_check_defaults) {
  share <- settings$intake_share
  z <- robust_z_series(date, kcal, settings$window_days, settings$min_neighbours)
  low <- if (is.null(share)) rep(NA_real_, length(kcal)) else share * z$median
  tibble(date = as.Date(date), kcal = kcal, typical = z$median, low = low,
         underreported = !is.na(kcal) & !is.na(low) & kcal < low)
}

# The device not worn: a day under its variable's floor (not_worn). One
# function for Data checks and the Weight page's weekly steps. What a day
# under the floor means, per variable:
not_worn_text <- list(
  steps = list(fmt = \(v) format(round(v), big.mark = ","), unit = "steps",
               why = "the device was most likely not worn most of the day"),
  sleep_h = list(fmt = \(v) sprintf("%.1f", v), unit = "h of sleep recorded",
                 why = "most likely a partial record (the device taken off, or flat)")
)
device_not_worn <- function(variable, value, settings = data_check_defaults) {
  floor <- settings$not_worn[[variable]]
  if (is.null(floor)) return(rep(FALSE, length(value)))
  !is.na(value) & value < floor
}

# The step a series is read in: 10^-k for the fewest decimals k (0 to 3)
# that hold 95% of its values; 0 (no floor) for finer readings
reading_resolution <- function(value) {
  v <- value[is.finite(value)]
  if (length(v) == 0) return(0)
  for (k in 0:3) if (mean(abs(v * 10^k - round(v * 10^k)) < 1e-6) >= 0.95) return(10^-k)
  0
}

# The checked series, every day scored: its value, the typical value of the
# days around it (median), their robust scale, the robust z, and the normal
# range (typical ± robust_z scales; outside it is flagged). daily:
# analytics_daily (date, variable, era, value); variables: the registry rows
# (analytics_variables()).
score_data_checks <- function(daily, variables, settings = data_check_defaults) {
  checked <- intersect(unlist(settings$variables),
                       variables$variable[variables$agg == "level" & variables$kind == "measurement"])
  d <- daily %>% filter(variable %in% checked, era != "homogenised", !is.na(value))
  empty <- tibble(date = as.Date(character()), variable = character(), era = character(), value = numeric(),
                  typical = numeric(), scale = numeric(), robust_z = numeric(), low = numeric(),
                  high = numeric(), check = character())
  sensors <- if (nrow(d) == 0) empty else d %>%
    select(date, variable, era, value) %>%
    group_by(variable, era) %>%
    group_modify(\(s, k) bind_cols(s, robust_z_series(s$date, s$value, settings$window_days,
                                                      settings$min_neighbours,
                                                      min_scale = reading_resolution(s$value)))) %>%
    ungroup() %>%
    transmute(date = as.Date(date), variable, era, value, typical = median, scale, robust_z = z,
              low = median - settings$robust_z * scale, high = median + settings$robust_z * scale,
              check = "sensor")
  # Intake: one-sided (only a low day is suspect), no robust z
  k <- daily %>% filter(variable == "kcal", era != "homogenised", !is.na(value))
  intake <- if (is.null(settings$intake_share) || nrow(k) == 0) empty else k %>%
    group_by(era) %>%
    group_modify(\(s, g) {
      u <- underreported_intake(s$date, s$value, settings)
      tibble(date = u$date, value = s$value, typical = u$typical, low = u$low)
    }) %>%
    ungroup() %>%
    transmute(date, variable = "kcal", era, value, typical, scale = NA_real_, robust_z = NA_real_, low,
              high = NA_real_, check = "intake")
  # The device not worn: a floor per variable (the typical value for context)
  nw <- daily %>% filter(variable %in% names(settings$not_worn %||% list()), era != "homogenised", !is.na(value))
  not_worn <- if (nrow(nw) == 0) empty else nw %>%
    group_by(variable, era) %>%
    group_modify(\(s, g) {
      z <- robust_z_series(s$date, s$value, settings$window_days, settings$min_neighbours)
      tibble(date = as.Date(s$date), value = s$value, typical = z$median,
             low = settings$not_worn[[g$variable]])
    }) %>%
    ungroup() %>%
    transmute(date, variable, era, value, typical, scale = NA_real_, robust_z = NA_real_, low,
              high = NA_real_, check = "not_worn")
  bind_rows(sensors, intake, not_worn) %>% arrange(variable, era, date)
}

# The flags: the scored days at robust_z or beyond, with the reason and
# whether they were reviewed (read_reviewed_flags()). scored:
# score_data_checks(), or computed from daily and variables.
detect_data_flags <- function(daily, variables, settings = data_check_defaults, reviewed = NULL,
                              scored = score_data_checks(daily, variables, settings)) {
  empty <- tibble(date = as.Date(character()), variable = character(), era = character(), value = numeric(),
                  typical = numeric(), robust_z = numeric(), rule = character(), detail = character(),
                  reviewed = logical(), note = character())
  if (!"check" %in% names(scored)) scored$check <- "sensor"
  sensor <- scored %>%
    filter(check == "sensor", !is.na(robust_z), abs(robust_z) >= settings$robust_z) %>%
    transmute(date, variable, era, value, typical, robust_z,
              rule = "far from the days around it",
              detail = sprintf("%s against a typical %s (±%d days): %.1f robust SDs %s", signif(value, 4),
                               signif(typical, 4), as.integer(settings$window_days), abs(robust_z),
                               ifelse(robust_z > 0, "above", "below")))
  intake <- scored %>%
    filter(check == "intake", !is.na(low), value < low) %>%
    transmute(date, variable, era, value, typical, robust_z,
              rule = if_else(value == 0, "nothing logged", "underreported intake"),   # if_else: typed when empty
              detail = if_else(value == 0,
                              sprintf("0 kcal logged against a typical %s (±%d days): nothing logged that day",
                                      format(round(typical), big.mark = ","), as.integer(settings$window_days)),
                              sprintf("%s kcal against a typical %s (±%d days): %.0f%% of it, below %.0f%%",
                                      format(round(value), big.mark = ","), format(round(typical), big.mark = ","),
                                      as.integer(settings$window_days), 100 * value / typical,
                                      100 * (settings$intake_share %||% NA))))
  nw <- scored %>% filter(check == "not_worn", value < low)
  not_worn <- if (nrow(nw) == 0) NULL else nw %>%
    rowwise() %>%
    mutate(rule = "device not worn",
           detail = sprintf("%s %s, under %s: %s", not_worn_text[[variable]]$fmt(value), not_worn_text[[variable]]$unit,
                            not_worn_text[[variable]]$fmt(low), not_worn_text[[variable]]$why)) %>%
    ungroup() %>%
    select(date, variable, era, value, typical, robust_z, rule, detail)
  flags <- bind_rows(sensor, intake, not_worn)
  if (nrow(flags) == 0) return(empty)
  rv <- reviewed %||% read_reviewed_flags(NULL)
  flags %>%
    left_join(rv %>% mutate(reviewed = TRUE), by = c("date", "variable", "era")) %>%
    mutate(reviewed = coalesce(reviewed, FALSE)) %>%
    arrange(desc(date), variable, era)
}

reviewed_none <- function() tibble(date = as.Date(character()), variable = character(), era = character(),
                                   note = character())

# The reviewed flags (optional file: none reviewed yet)
read_reviewed_flags <- function(path = "config/data_flags_reviewed.csv") {
  empty <- tibble(date = as.Date(character()), variable = character(), era = character(), note = character())
  if (is.null(path) || !file.exists(path)) return(empty)
  r <- readr::read_csv(path, col_types = readr::cols(date = "D", variable = "c", era = "c", note = "c"))
  if (nrow(r) == 0) empty else distinct(r, date, variable, era, .keep_all = TRUE)
}

# Reviews from the app (Analytics > Data checks): a flag accepted as real is
# a line in the reviewed file, and undoing it removes the line. The file is
# rewritten whole, through a temporary file, so a half-written one is never
# read. The database is untouched; the next build marks the flag reviewed.
# The app is the only writer of the file besides a hand edit.
write_reviewed_flags <- function(r, path) {
  tmp <- paste0(path, ".tmp")
  readr::write_csv(r %>% arrange(date, variable, era) %>% mutate(date = format(date)), tmp, na = "")
  file.rename(tmp, path)
  invisible(r)
}

add_reviewed_flag <- function(path, date, variable, era, note = "") {
  key <- tibble(date = as.Date(date), variable = variable, era = era)
  r <- read_reviewed_flags(path) %>% anti_join(key, by = c("date", "variable", "era"))
  note <- gsub("[\r\n]+", " ", trimws(note %||% ""))
  write_reviewed_flags(bind_rows(r, mutate(key, note = if (nzchar(note)) note else NA_character_)), path)
}

remove_reviewed_flag <- function(path, date, variable, era) {
  key <- tibble(date = as.Date(date), variable = variable, era = era)
  write_reviewed_flags(read_reviewed_flags(path) %>% anti_join(key, by = c("date", "variable", "era")), path)
}

# The flags, and the scored series they came from (shown around each flag
# on Analytics > Data checks)
write_data_flags <- function(flags, scored = NULL, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "data_flags", flags, overwrite = TRUE)
  if (!is.null(scored)) DBI::dbWriteTable(con, "data_check_series", scored, overwrite = TRUE)
  new <- sum(!flags$reviewed)
  message(if (new > 0) sprintf("! data checks: %d new flag%s, %d reviewed (Analytics > Data checks)", new,
                               if (new == 1) "" else "s", sum(flags$reviewed))
          else sprintf("✓ data checks: no new flags (%d reviewed)", sum(flags$reviewed)))
  invisible(TRUE)
}

# The flags a page shows beside its own figure (the "done when" of
# Milestone 1.1: Clean inputs, a flagged value says why where it is shown):
# those of `variables` from `from` to `to`, newest first. flags: data_flags (the
# build's reviews; a review in the app counts on the next build, as on Data
# checks). Old databases without the table: none.
flags_in_view <- function(flags, variables, from = NULL, to = NULL) {
  if (is.null(flags) || nrow(flags) == 0) return(flags)
  f <- flags %>% mutate(date = as.Date(date)) %>% filter(variable %in% variables)
  if (!is.null(from)) f <- filter(f, date >= as.Date(from))
  if (!is.null(to)) f <- filter(f, date <= as.Date(to))
  arrange(f, desc(date), variable, era)
}

library(dplyr)

# Data checks against your own history (milestone 11): a measured daily
# value far from the days around it is flagged, with the reason; nothing is
# dropped or edited. Runs on analytics_daily, which holds every daily
# variable per device era in one shape (R/analytics.R), so one rule covers
# weight, vitals, intake and steps.
#
# The rule: for each series (variable and era), a day's value against the
# median of the days within `window_days` before and after it (the day
# itself left out), scaled by their MAD (x 1.4826, an SD for normal data):
# a robust z of `robust_z` or more is flagged. At least `min_neighbours`
# values around it, or the day isn't judged. Checked: `variables`, the
# sensor readings by default (scale weight, resting HR, HRV, breathing
# rate, SpO2, skin temperature), each device era on its own. Not this rule:
# behaviour (steps, sleep length, intake: a spike there is mostly real;
# their own rules: a day the device wasn't worn, underreported intake),
# model outputs, and the homogenised series (derived from the eras).
#
# Settings: data_checks in config/app.yml (defaults below). Reviewed flags:
# config/data_flags_reviewed.csv (date, variable, era, note): reviewed and
# accepted as real; they stay listed, marked as such.

data_check_defaults <- list(window_days = 14L, robust_z = 5, min_neighbours = 10L,
                            variables = c("scale_kg", "rhr", "hrv", "resp", "spo2", "skin_temp_dev"))

data_check_settings <- function(app_cfg) {
  s <- utils::modifyList(data_check_defaults, app_cfg$data_checks %||% list())
  ok <- is.numeric(s$window_days) && s$window_days >= 3 && is.numeric(s$robust_z) && s$robust_z > 0 &&
    is.numeric(s$min_neighbours) && s$min_neighbours >= 3
  if (!ok) stop("config/app.yml, data_checks: window_days >= 3, robust_z > 0, min_neighbours >= 3", call. = FALSE)
  s
}

# One series (date, value; sorted or not): each day's median and robust
# scale of its neighbours, the robust z
robust_z_series <- function(date, value, window_days = 14L, min_neighbours = 10L) {
  o <- order(date); d <- as.numeric(as.Date(date)[o]); v <- value[o]
  lo <- findInterval(d - window_days, d, left.open = TRUE) + 1L
  hi <- findInterval(d + window_days, d)
  res <- vapply(seq_along(d), function(i) {
    idx <- setdiff(lo[i]:hi[i], i)
    nb <- v[idx]; nb <- nb[!is.na(nb)]
    if (length(nb) < min_neighbours || is.na(v[i])) return(c(NA_real_, NA_real_, NA_real_))
    m <- stats::median(nb); s <- stats::mad(nb)        # mad() is already x 1.4826
    c(m, s, if (s > 0) (v[i] - m) / s else NA_real_)
  }, numeric(3))
  out <- tibble(median = res[1, ], scale = res[2, ], z = res[3, ])
  out[order(o), ]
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
  if (nrow(d) == 0) {
    return(tibble(date = as.Date(character()), variable = character(), era = character(), value = numeric(),
                  typical = numeric(), scale = numeric(), robust_z = numeric(), low = numeric(), high = numeric()))
  }
  d %>%
    select(date, variable, era, value) %>%
    group_by(variable, era) %>%
    group_modify(\(s, k) bind_cols(s, robust_z_series(s$date, s$value, settings$window_days,
                                                      settings$min_neighbours))) %>%
    ungroup() %>%
    transmute(date = as.Date(date), variable, era, value, typical = median, scale, robust_z = z,
              low = median - settings$robust_z * scale, high = median + settings$robust_z * scale) %>%
    arrange(variable, era, date)
}

# The flags: the scored days at robust_z or beyond, with the reason and
# whether they were reviewed (read_reviewed_flags()). scored:
# score_data_checks(), or computed from daily and variables.
detect_data_flags <- function(daily, variables, settings = data_check_defaults, reviewed = NULL,
                              scored = score_data_checks(daily, variables, settings)) {
  empty <- tibble(date = as.Date(character()), variable = character(), era = character(), value = numeric(),
                  typical = numeric(), robust_z = numeric(), rule = character(), detail = character(),
                  reviewed = logical(), note = character())
  flags <- scored %>%
    filter(!is.na(robust_z), abs(robust_z) >= settings$robust_z) %>%
    transmute(date, variable, era, value, typical, robust_z,
              rule = "far from the days around it",
              detail = sprintf("%s against a typical %s (±%d days): %.1f robust SDs %s", signif(value, 4),
                               signif(typical, 4), as.integer(settings$window_days), abs(robust_z),
                               ifelse(robust_z > 0, "above", "below")))
  if (nrow(flags) == 0) return(empty)
  rv <- reviewed %||% read_reviewed_flags(NULL)
  flags %>%
    left_join(rv %>% mutate(reviewed = TRUE), by = c("date", "variable", "era")) %>%
    mutate(reviewed = coalesce(reviewed, FALSE)) %>%
    arrange(desc(date), variable, era)
}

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

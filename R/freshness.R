library(dplyr)

# Freshness: how current each source's data is. One function judges it
# (source_freshness()) for every place that says so: Home's Sources strip,
# the stamp on each page, and a quest card's "Provisional" tag.
#
# Two dates per source, both from the build:
#   refreshed_on  the day the source was last refreshed (export or fetch),
#                 from its newest raw file's name; staleness is judged on it
#   last_day      the newest day with data in its table (shown, not judged:
#                 no ride for a week is not stale data)
# The age is counted on the day the page is viewed, so a build from last
# week reads stale today without a rebuild.

# The sources, in the order Home lists them, and their names on the page
freshness_labels <- c(macrofactor = "MacroFactor", lifting = "Lifting log",
                      garmin = "Garmin", strava = "Strava")

# The day each source was last refreshed, from its newest raw file's name:
#   MacroFactor-<YYYYMMDDhhmmss>.*                  (summary; workout log for lifting)
#   <from>_<to>_garmin_api.json                     (the fetch's last day)
#   <YYYY-MM-DD>T<hhmmss>Z_strava_activities.json
landing_refreshed <- function(macrofactor_files = character(), strava_files = character(),
                              workout_files = character(), garmin_files = character()) {
  newest <- function(x, pattern, fmt) {
    d <- regmatches(basename(x), regexpr(pattern, basename(x), perl = TRUE))
    if (length(d)) max(as.Date(d, fmt)) else as.Date(NA)
  }
  mf <- "(?<=MacroFactor-)[0-9]{8}"
  list(macrofactor = newest(macrofactor_files, mf, "%Y%m%d"),
       lifting = newest(workout_files, mf, "%Y%m%d"),
       garmin = newest(garmin_files, "(?<=_)[0-9]{4}-[0-9]{2}-[0-9]{2}(?=_garmin_api\\.json$)", "%Y-%m-%d"),
       strava = newest(strava_files, "^[0-9]{4}-[0-9]{2}-[0-9]{2}", "%Y-%m-%d"))
}

# The days after which each source reads stale (config/app.yml, freshness).
# Stops on a source without one: every source needs its threshold.
freshness_settings <- function(app_config) {
  days <- app_config$freshness$stale_after_days
  missing <- setdiff(names(freshness_labels), names(days))
  if (length(missing)) {
    stop("config/app.yml: freshness: stale_after_days needs a value for ", paste(missing, collapse = ", "),
         " (see config/app.example.yml)")
  }
  vapply(names(freshness_labels), \(s) as.numeric(days[[s]]), numeric(1))
}

# One row per source, for the database (table data_freshness). refreshed:
# landing_refreshed(); last_days: a named list of each source's newest day
# with data; stale_after: freshness_settings().
freshness_table <- function(refreshed, last_days, stale_after) {
  s <- names(freshness_labels)
  pick <- function(x) as.Date(vapply(s, \(k) as.character(as.Date(x[[k]] %||% NA)), character(1)))
  tibble::tibble(source = s, label = unname(freshness_labels), refreshed_on = pick(refreshed),
                 last_day = pick(last_days), stale_after_days = unname(stale_after[s]))
}

# The table judged on `today`: age_days since the refresh (NA when unknown;
# 0 when the build is dated after today, as the demo is) and stale (TRUE
# once the age passes the source's threshold; NA when unknown).
source_freshness <- function(fr, today = Sys.Date()) {
  age <- pmax(as.numeric(as.Date(today) - as.Date(fr$refreshed_on)), 0)
  fr %>% mutate(age_days = age, stale = age > stale_after_days)
}

# The words for one source: "Garmin: data to 30 Nov 2026" and, when stale,
# how long since its refresh
freshness_text <- function(row) {
  data_to <- if (is.na(row$last_day)) "no data" else paste("data to", fmt_day(row$last_day))
  stale <- if (isTRUE(row$stale)) sprintf(" (stale: refreshed %d days ago)", as.integer(row$age_days)) else ""
  paste0(row$label, ": ", data_to, stale)
}

write_freshness <- function(fr, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "data_freshness", fr, overwrite = TRUE)
  invisible(TRUE)
}

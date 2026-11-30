library(dplyr)

# Home's weekly check, its This week strip: this calendar week, Monday to
# Sunday (the one holding as_of), as on Weight's week by week. Each number
# from its one source:
#   - the week's change in trend weight and its planned change: the week's
#     row of weight_weekly, the same bar as on Weight, with its verdict
#     (`met`); none while the MacroFactor export ends before the week
#   - BJJ: sessions this week up to as_of (Strava); lifting: up to the
#     export's last day (the set log comes with the export), as the Weight
#     tiles count them; met at `adherence` x the week's goal (oath.yml
#     adherence_met), as the tiles and Home's cards judge
#   - km: rides this week up to as_of (Strava), against the year's target as
#     an even pace (km a year / 52, as Engine's pace line); none for a year
#     without a target
# R/consistency.R checks the numbers that Weight and Engine show too.
home_week <- function(weekly, daily, sessions, rides, sessions_cfg, annual_km, adherence, as_of) {
  as_of <- as.Date(as_of)
  week <- as_of - (as.integer(format(as_of, "%u")) - 1L)
  export_day <- max(as.Date(daily$date))
  w <- weekly %>% mutate(week = as.Date(week)) %>% filter(week == !!week)
  in_week <- function(dates, to) {
    d <- as.Date(dates)
    d >= week & d <= to
  }
  goal <- function(kind) as.numeric(sessions_cfg[[kind]]$per_week %||% NA_real_)
  lifting_to <- min(as_of, export_day)
  km_target <- annual_km[[format(as_of, "%Y")]]
  tibble(
    week = week,
    as_of = as_of,
    export_day = export_day,
    in_export = nrow(w) > 0,
    trend_change = if (nrow(w)) w$trend_change[1] else NA_real_,
    goal_change = if (nrow(w)) w$goal_change[1] else NA_real_,
    weight_met = if (nrow(w)) w$met[1] else NA,
    bjj = sum(sessions$kind == "bjj" & in_week(sessions$date, as_of)),
    bjj_goal = goal("bjj"),
    bjj_met_at = goal("bjj") * adherence,
    lifting = sum(sessions$kind == "lifting" & in_week(sessions$date, lifting_to)),
    lifting_to = lifting_to,
    lifting_goal = goal("lifting"),
    lifting_met_at = goal("lifting") * adherence,
    km = sum(rides$km[in_week(rides$date, as_of)]),
    km_pace = if (is.null(km_target)) NA_real_ else as.numeric(km_target) / 52
  )
}

write_home_week <- function(hw, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "home_week", hw, overwrite = TRUE)
  invisible(TRUE)
}

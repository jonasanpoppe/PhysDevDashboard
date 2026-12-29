library(dplyr)

# The year plan (Engine > Riding > Year plan): blocks of weeks with what the
# weekend ride and the lifting are for, the long rides leading up to the
# goal ride, and a guide for the km a month. Config: `riding` in
# config/goals.yml (year_plan, long_rides, goal_ride); checked by
# check_year_plan() (R/plan_config.R). Pure functions, no Shiny; the app
# reads the tables from the database.
#
# The km a month are a guide, not a target: shown beside what was ridden,
# never judged.

# One row per block, in date order, with where as_of falls
year_plan_blocks <- function(plan, as_of = Sys.Date()) {
  empty <- tibble(id = character(), label = character(), from = as.Date(character()), to = as.Date(character()),
                  ride = character(), lifting = character(), checkpoint = character(), state = character())
  b <- plan$blocks
  if (!length(b)) return(empty)
  as_of <- as.Date(as_of)
  bind_rows(empty, lapply(names(b), function(id) {
    x <- b[[id]]
    from <- as.Date(x$from); to <- as.Date(x$to)
    tibble(id = id, label = x$label %||% id, from = from, to = to, ride = x$ride %||% "",
           lifting = x$lifting %||% "", checkpoint = x$checkpoint %||% "",
           state = if (as_of > to) "done" else if (as_of >= from) "current" else "ahead")
  })) %>% arrange(from)
}

# One row per planned month: the guide (one number, or [low, high]) and the
# km ridden up to as_of (NA for a month that hasn't started)
year_plan_months <- function(plan, rides, as_of = Sys.Date()) {
  km <- plan$monthly_km
  empty <- tibble(month = as.Date(character()), km_low = numeric(), km_high = numeric(), ridden = numeric())
  if (!length(km)) return(empty)
  as_of <- as.Date(as_of)
  d <- as.Date(rides$date)
  bind_rows(empty, lapply(names(km), function(m) {
    v <- as.numeric(unlist(km[[m]]))
    first <- as.Date(paste0(m, "-01"))
    tibble(month = first, km_low = min(v), km_high = max(v),
           ridden = if (first > as_of) NA_real_ else sum(rides$km[format(d, "%Y-%m") == m & d <= as_of]))
  })) %>% arrange(month)
}

# One row per long ride of the plan, the goal ride last: when it was ridden
# (any ride of its year with the distance and the climbing), and the
# longest ride of that year so far
year_plan_steps <- function(riding, rides, as_of = Sys.Date()) {
  empty <- tibble(km = numeric(), gain_m = numeric(), by = as.Date(character()), goal = logical(),
                  ridden_on = as.Date(character()), longest_km = numeric(), as_of = as.Date(character()))
  as_of <- as.Date(as_of)
  d <- as.Date(rides$date)
  bind_rows(empty, lapply(ride_steps(riding), function(s) {
    by <- as.Date(s$by)
    year <- as.integer(format(by, "%Y"))
    this_year <- rides$km[format(d, "%Y") == as.character(year) & d <= as_of]
    tibble(km = s$km, gain_m = s$gain_m, by = by, goal = s$goal,
           ridden_on = ride_step_hit(rides, s$km, s$gain_m, year, as_of),
           longest_km = if (length(this_year)) max(this_year) else NA_real_, as_of = as_of)
  }))
}

# The next long ride: the first not ridden yet whose day hasn't passed
year_plan_next <- function(steps) {
  steps %>% filter(is.na(ridden_on), by >= as_of) %>% arrange(by) %>% slice(1)
}

write_year_plan_tables <- function(riding, rides, as_of = Sys.Date(), db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  blocks <- year_plan_blocks(riding$year_plan, as_of)
  DBI::dbWriteTable(con, "riding_plan_blocks", blocks, overwrite = TRUE)
  DBI::dbWriteTable(con, "riding_plan_months", year_plan_months(riding$year_plan, rides, as_of), overwrite = TRUE)
  DBI::dbWriteTable(con, "riding_plan_steps", year_plan_steps(riding, rides, as_of), overwrite = TRUE)
  message("\u2713 year plan written (", nrow(blocks), " blocks)")
  invisible(TRUE)
}

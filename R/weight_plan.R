library(dplyr)

# Weight against the plan: the goal pace line, daily and weekly tables, and
# the sessions (BJJ, lifting) per day. Goals: weight_goal, nutrition and
# sessions in config/goals.yml.
#
# Scale weight and intake are measurements; trend weight and expenditure are
# MacroFactor model outputs (recalculated after edits), shown as such.

# The pace from (from_date, from_kg): down rate_kg_per_week, flat for
# pause_weeks once at pause_at_kg (if from_kg is still above it), flat at
# target_kg once there. Returns the planned kg on each of `dates` (NA before
# from_date).
pace_curve <- function(dates, from_date, from_kg, goal) {
  per_day <- goal$rate_kg_per_week / 7
  pause_days <- if (!is.null(goal$pause_at_kg) && from_kg > goal$pause_at_kg) goal$pause_weeks * 7 else 0
  pause_at <- if (pause_days > 0) goal$pause_at_kg else NA_real_
  t <- as.numeric(as.Date(dates) - as.Date(from_date))
  to_pause <- if (pause_days > 0) (from_kg - pause_at) / per_day else 0
  kg <- ifelse(
    t < 0, NA_real_,
    ifelse(pause_days > 0 & t <= to_pause, from_kg - per_day * t,
      ifelse(pause_days > 0 & t <= to_pause + pause_days, pause_at,
        (if (pause_days > 0) pause_at else from_kg) - per_day * (t - to_pause - pause_days)))
  )
  pmax(kg, goal$target_kg)
}

# The date the pace reaches target_kg.
pace_eta <- function(from_date, from_kg, goal) {
  per_day <- goal$rate_kg_per_week / 7
  if (from_kg <= goal$target_kg) return(as.Date(from_date))
  pause_days <- if (!is.null(goal$pause_at_kg) && from_kg > goal$pause_at_kg) goal$pause_weeks * 7 else 0
  # round() first: 0.7 / 7 is not exactly 0.1 in floating point, and ceiling()
  # would turn 50.0000000001 days into 51
  as.Date(from_date) + ceiling(round((from_kg - goal$target_kg) / per_day + pause_days, 6))
}

# Daily table: measurements, model outputs and the pace line. The last day
# of an export is usually unfinished, so its intake is left out. No steps:
# MacroFactor's are no measurement; steps come from the device
# (device_steps, into build_weight_weekly). underreported: the intake was
# most likely not logged in full (underreported_intake(), R/data_flags.R,
# with the data checks' settings: the days Data checks flags); the averages
# leave those days out, unless the flag was accepted as real (reviewed:
# read_reviewed_flags(), its kcal rows).
build_weight_daily <- function(macrofactor_daily, goal, intake_checks = data_check_defaults, reviewed = NULL) {
  d <- macrofactor_daily %>%
    transmute(date = as.Date(date), scale_kg = weight_kg, trend_kg = trend_weight_kg,
              kcal = calories_kcal, protein_g, expenditure_kcal = expenditure) %>%
    filter(!is.na(trend_kg)) %>%
    arrange(date)
  last <- max(d$date)
  d <- d %>% mutate(across(c(kcal, protein_g), \(x) if_else(date == last, NA_real_, as.numeric(x))))
  accepted <- if (is.null(reviewed)) as.Date(character()) else as.Date(reviewed$date[reviewed$variable == "kcal"])
  d$underreported <- underreported_intake(d$date, d$kcal, intake_checks)$underreported & !(d$date %in% accepted)
  start <- as.Date(goal$start_date)
  start_kg <- d$trend_kg[d$date == start]
  if (length(start_kg) == 0) stop("weight_goal: no trend weight on start_date ", start)
  d %>% mutate(pace_kg = pace_curve(date, start, start_kg, goal))
}

# Sessions per day and kind, never counted twice: at most one per day per
# kind. Lifting: a day with working sets in the set log first (lifting_sets:
# the training templates, Strong, then MacroFactor; `source` says which),
# Strava for days without logged sets. BJJ: Strava types only.
build_sessions <- function(activities, workout_sets, sessions_cfg) {
  strava <- function(kind) {
    types <- unlist(sessions_cfg[[kind]]$strava_types)
    activities %>% filter(sport_type %in% types) %>%
      transmute(date = as.Date(date), kind = kind, source = "strava")
  }
  logged <- if (isTRUE(sessions_cfg$lifting$logged_sets)) {
    s <- workout_sets
    if ("is_warmup" %in% names(s)) s <- filter(s, !coalesce(as.logical(is_warmup), FALSE))
    s %>% transmute(date = as.Date(date), kind = "lifting",
                    source = if ("source" %in% names(s)) as.character(source) else "macrofactor")
  } else NULL
  bind_rows(logged, strava("lifting"), strava("bjj")) %>%
    mutate(rank = if_else(source == "strava", 2L, 1L)) %>%
    arrange(date, kind, rank) %>%
    distinct(date, kind, .keep_all = TRUE) %>%
    select(-rank)
}

# Weekly table (Monday to Sunday): change in trend weight against the planned
# change over the same days, intake averaged over logged days, steps over
# the days the device counted (device_steps; NA for a week that spans the
# device switch: the eras are never pooled), sessions counted. Weeks before
# the plan (`context_weeks` of them) are kept as context, without a goal.
# `complete` = the week has ended in the data.
# Weekly steps leave out the days the device wasn't worn (device_not_worn(),
# R/data_flags.R; accepted ones count), with the average with them beside.
build_weight_weekly <- function(daily, sessions, goal, device_steps = NULL, context_weeks = 8,
                                checks = data_check_defaults, reviewed = NULL) {
  start <- as.Date(goal$start_date)
  week_of <- function(d) d - (as.integer(format(d, "%u")) - 1L)
  last <- max(daily$date)
  ends <- daily %>%
    mutate(week = week_of(date)) %>%
    mutate(underreported = underreported %in% TRUE) %>%
    # Intake: the average without the underreported days, and with them
    # (their effect, shown beside it)
    summarise(.by = week, trend_end = last(trend_kg), pace_end = last(pace_kg),
              last_day = max(date),
              kcal_all = mean(kcal, na.rm = TRUE), protein_g_all = mean(protein_g, na.rm = TRUE),
              kcal = mean(kcal[!underreported], na.rm = TRUE),
              protein_g = mean(protein_g[!underreported], na.rm = TRUE),
              underreported_days = sum(underreported)) %>%
    arrange(week) %>%
    mutate(trend_change = trend_end - lag(trend_end))
  # Planned change over the week: the pace line from the later of the
  # previous Sunday and the plan's start to this week's last day.
  start_kg <- daily$trend_kg[daily$date == start]
  pace_at <- function(d) pace_curve(d, start, start_kg, goal)
  ends <- ends %>%
    mutate(goal_change = if_else(last_day >= start,
                                 pace_at(last_day) - pace_at(pmax(week - 1, start)),
                                 NA_real_))
  accepted <- if (is.null(reviewed)) reviewed_none() else filter(reviewed, variable == "steps")
  steps_week <- if (is.null(device_steps) || nrow(device_steps) == 0) {
    tibble(week = as.Date(character()), steps = numeric(), steps_all = numeric(), not_worn_days = integer())
  } else {
    device_steps %>%
      mutate(date = as.Date(date), week = week_of(date),
             not_worn = device_not_worn("steps", steps, checks) &
               !paste(date, era) %in% paste(accepted$date, accepted$era)) %>%
      # steps_all first: summarise() would otherwise read the new `steps`
      summarise(.by = week,
                steps_all = if (n_distinct(era) > 1) NA_real_ else mean(steps),
                steps = if (n_distinct(era) > 1) NA_real_ else mean(steps[!not_worn]),
                not_worn_days = sum(not_worn))
  }
  per_week <- sessions %>%
    mutate(week = week_of(date)) %>%
    count(week, kind) %>%
    tidyr::pivot_wider(names_from = kind, values_from = n, values_fill = 0)
  for (k in c("bjj", "lifting")) if (!k %in% names(per_week)) per_week[[k]] <- 0L
  ends %>%
    filter(week >= week_of(start) - 7 * context_weeks) %>%
    left_join(per_week %>% select(week, bjj, lifting), by = "week") %>%
    left_join(steps_week, by = "week") %>%
    mutate(across(c(bjj, lifting), \(x) coalesce(as.integer(x), 0L)),
           complete = last_day == week + 6 | week + 6 < last,
           in_plan = !is.na(goal_change),
           met = if_else(in_plan, trend_change <= goal_change + 1e-9, NA)) %>%
    mutate(across(c(kcal, protein_g, kcal_all, protein_g_all, steps, steps_all), \(x) if_else(is.nan(x), NA_real_, x)),
           not_worn_days = coalesce(as.integer(not_worn_days), 0L)) %>%
    select(week, trend_end, trend_change, goal_change, in_plan, met, complete,
           kcal, protein_g, kcal_all, protein_g_all, underreported_days, steps, steps_all, not_worn_days,
           bjj, lifting)
}

# The trend's weekly change over the last `weeks` up to its last day (a
# linear fit; negative = losing). Shared by the Weight tiles and the
# Scenarios' "recent pace", so the two never disagree.
trend_rate <- function(daily, weeks = 8) {
  d <- daily %>% filter(!is.na(trend_kg)) %>% mutate(date = as.Date(date))
  if (nrow(d) == 0) return(NA_real_)
  recent <- d %>% filter(date > max(date) - 7 * weeks)
  if (nrow(recent) < 14) return(NA_real_)
  unname(stats::coef(stats::lm(trend_kg ~ as.numeric(date), recent))[2]) * 7
}

# The numbers for the tiles. Weight values are as of the last day with a
# trend weight (`date`); sessions are counted up to `as_of` (the build day),
# as on Home. adherence: the share of a goal that counts as met (oath.yml
# adherence_met, 80%), as on Home and in the Scenarios; recent_weeks: the
# window of the rate (the Scenarios' recent pace).
compute_weight_status <- function(daily, sessions, goal, nutrition, sessions_cfg,
                                  as_of = max(daily$date), adherence = 1, recent_weeks = 4) {
  today <- max(daily$date)
  as_of <- max(as.Date(as_of), today)
  now <- daily %>% filter(date == today)
  last7 <- daily %>% filter(date > today - 8, date < today)
  # Intake over the last 7 days without the underreported days (as the weekly bars)
  ok7 <- !(last7$underreported %in% TRUE)
  # BJJ comes from Strava (fetched to today): counted to as_of, as on Home.
  # Lifting comes mostly from the MacroFactor export: counted to the export's
  # last day (`today`), or the days after it would look like missed sessions.
  # The checkpoint: before its day, where today's trend lands on it at the
  # goal pace (a projection); from its day on, the trend weight that day
  # (MacroFactor's model output), not a projection into the past.
  checkpoint <- as.Date(goal$checkpoint)
  passed <- !is.na(checkpoint) && checkpoint <= today
  on_checkpoint <- if (!passed) pace_curve(checkpoint, today, now$trend_kg, goal) else {
    on_day <- daily %>% filter(date <= checkpoint, !is.na(trend_kg)) %>% slice_max(date, n = 1)
    if (nrow(on_day)) on_day$trend_kg else NA_real_
  }

  tibble(
    date = today,
    as_of = as_of,
    adherence = adherence,
    recent_weeks = recent_weeks,
    rate_recent = trend_rate(daily, recent_weeks),
    goal_rate = -goal$rate_kg_per_week,
    goal_rate_met = -goal$rate_kg_per_week * adherence,
    trend_kg = now$trend_kg,
    left_kg = max(0, now$trend_kg - goal$target_kg),
    eta = pace_eta(today, now$trend_kg, goal),
    eta_met = pace_eta(today, now$trend_kg, utils::modifyList(goal, list(rate_kg_per_week = goal$rate_kg_per_week * adherence))),
    checkpoint = checkpoint,
    checkpoint_passed = passed,
    on_checkpoint = on_checkpoint,
    pace_today = now$pace_kg,
    kcal_7d = mean(last7$kcal[ok7], na.rm = TRUE),
    protein_7d = mean(last7$protein_g[ok7], na.rm = TRUE),
    underreported_7d = sum(!ok7),
    protein_goal = nutrition$protein_g_per_day,
    expenditure = now$expenditure_kcal,
    bjj_per_week = sessions_per_week(sessions, "bjj", as_of),
    bjj_goal = sessions_cfg$bjj$per_week,
    bjj_met_at = sessions_cfg$bjj$per_week * adherence,
    lifting_per_week = sessions_per_week(sessions, "lifting", today),
    lifting_as_of = today,
    lifting_goal = sessions_cfg$lifting$per_week,
    lifting_met_at = sessions_cfg$lifting$per_week * adherence
  )
}

write_weight_tables <- function(daily, weekly, sessions, status, goal,
                                db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "weight_daily", daily, overwrite = TRUE)
  DBI::dbWriteTable(con, "weight_weekly", weekly, overwrite = TRUE)
  DBI::dbWriteTable(con, "sessions_daily", sessions, overwrite = TRUE)
  DBI::dbWriteTable(con, "weight_status", status, overwrite = TRUE)
  # The goal itself, so the app can draw the pace line (it reads only the db)
  DBI::dbWriteTable(con, "weight_goal", tibble::as_tibble(lapply(goal, \(x) x[[1]])), overwrite = TRUE)
  message("✓ weight tables written (", nrow(weekly), " weeks)")
  invisible(TRUE)
}

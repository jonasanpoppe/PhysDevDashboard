library(dplyr)

# The consistency check across tabs: numbers that two views show must agree,
# because they come from one source (goals.yml via R/plan_config.R) and one
# function each (trend_rate(), the 28-day counts, the 80% rule). This reads
# the built database and lists every pair that differs, so a drift shows up
# in `just build` instead of on the screen.
#
# One row per check: what, the two places, their values, ok. The checks
# whose tables are missing are left out (a partial database, the fixture).

check_views <- function(con) {
  has <- function(t) DBI::dbExistsTable(con, t)
  get <- function(sql) tibble::as_tibble(DBI::dbGetQuery(con, sql))
  out <- list()
  same <- function(what, a_name, x, b_name, y, tol = 1e-6) {
    x <- if (length(x)) x[1] else NA; y <- if (length(y)) y[1] else NA
    ok <- if (inherits(x, "Date") || inherits(y, "Date")) identical(as.Date(x), as.Date(y)) else
      (is.na(x) && is.na(y)) || (!is.na(x) && !is.na(y) && abs(as.numeric(x) - as.numeric(y)) <= tol)
    # (values first: tibble() evaluates in order, so `a = ...` would shadow them)
    xv <- format(x); yv <- format(y)
    out[[length(out) + 1]] <<- tibble::tibble(check = what, a = a_name, a_value = xv, b = b_name,
                                              b_value = yv, ok = ok)
  }
  if (!has("quest_board")) return(tibble::tibble(check = character(), a = character(), a_value = character(),
                                                 b = character(), b_value = character(), ok = logical()))
  qb <- get("SELECT * FROM quest_board")
  q <- function(metric) qb[qb$metric == metric, ]

  if (has("weight_status") && nrow(q("weight_trend_kg"))) {
    ws <- get("SELECT * FROM weight_status")
    w <- q("weight_trend_kg")
    same("trend weight now", "Weight tile", ws$trend_kg, "Home card", w$now_value)
    same("trend weight date", "Weight tile", ws$date, "Home card", w$now_date)
    if (has("weight_goal")) same("weight target", "goals.yml (Weight tab)", get("SELECT target_kg FROM weight_goal")$target_kg,
                                 "Home card", w$target_value)
  }
  # Underreported intake: the days Data checks flags (and aren't accepted)
  # are the days the Weight page leaves out of its averages
  if (has("weight_daily") && has("data_flags")) {
    wd <- get("SELECT count(*) AS n FROM weight_daily WHERE underreported")
    df <- get("SELECT count(*) AS n FROM data_flags WHERE variable = 'kcal' AND NOT reviewed")
    same("underreported intake days", "Weight (left out of the averages)", wd$n, "Data checks (flagged)", df$n)
  }
  # Device not worn: the step days Data checks flags (not accepted) in the
  # Weight page's weeks are the days its weekly steps leave out
  if (has("weight_weekly") && has("data_flags") && "not_worn_days" %in% DBI::dbListFields(con, "weight_weekly")) {
    ww <- get("SELECT sum(not_worn_days) AS n, min(week) AS first, max(week) + 6 AS last FROM weight_weekly")
    df <- get(sprintf("SELECT count(*) AS n FROM data_flags WHERE variable = 'steps' AND rule = 'device not worn'
                       AND NOT reviewed AND date BETWEEN DATE '%s' AND DATE '%s'", ww$first, ww$last))
    same("step days not worn", "Weight (left out of the weekly steps)", ww$n, "Data checks (flagged)", df$n)
  }
  if (has("weight_status") && nrow(q("bjj_sessions_per_week"))) {
    ws <- get("SELECT * FROM weight_status")
    b <- q("bjj_sessions_per_week")
    same("BJJ a week, last 28 days", "Weight tile", ws$bjj_per_week, "Home", b$now_value)
    same("BJJ goal", "Weight tile", ws$bjj_goal, "Home", b$target_value)
    same("BJJ met at", "Weight tile", ws$bjj_met_at, "Home", b$met_at)
    same("counted up to", "Weight tile", ws$as_of, "Home", b$as_of)
  }
  if (has("strength_targets")) {
    st <- get("SELECT * FROM strength_targets")
    for (i in which(qb$metric == "e1rm_bar_kg")) {
      t <- st[st$main_lift %in% qb$exercise[i], ]
      same(sprintf("%s target on the bar", qb$exercise[i]), "Strength tab", t$target_kg, "Home card", qb$target_value[i])
    }
    if (has("strength_forecast_settings")) {
      fs <- get("SELECT exercise, target_kg, single_ratio FROM strength_forecast_settings")
      for (i in seq_len(nrow(fs))) {
        t <- st[st$main_lift %in% fs$exercise[i], ]
        if (nrow(t) && !is.na(fs$target_kg[i])) {
          same(sprintf("%s forecast target", fs$exercise[i]), "Strength tab (target / ratio)", t$target_e1rm_kg,
               "Forecast", fs$target_kg[i], tol = 0.05)
        }
      }
    }
  }
  if (has("riding_targets") && nrow(q("ride_km_ytd"))) {
    rt <- get("SELECT * FROM riding_targets")
    c1 <- q("ride_km_ytd")
    yr <- if (has("oath_config")) jsonlite::fromJSON(get("SELECT json FROM oath_config")$json)$year else NA
    same("km a year", "Engine tab", rt$target_km[rt$year == yr], "Home card", c1$target_value)
  }
  # The card's chart ends on the card's number (both quest_now())
  if (has("quest_history")) {
    qh <- get("SELECT * FROM quest_history")
    for (i in seq_len(nrow(qb))) {
      h <- qh[qh$id == qb$id[i] & as.Date(qh$date) == as.Date(qb$as_of[i]), ]
      if (nrow(h) && qb$source[i] == "live") same(sprintf("%s now", qb$id[i]), "Home card", qb$now_value[i],
                                                  "its chart, last point", h$value, tol = 1e-9)
    }
  }
  # Home's weekly check (R/home_week.R): the week's bar on Weight, the
  # Weight tiles' session goals, Engine's km a year as its even weekly pace
  if (has("home_week")) {
    hw <- get("SELECT * FROM home_week")
    if (has("weight_weekly")) {
      ww <- get("SELECT * FROM weight_weekly")
      w <- ww[as.Date(ww$week) == as.Date(hw$week[1]), ]
      if (nrow(w)) {
        same("this week's change in trend weight", "Weight, week by week", w$trend_change, "Home, this week",
             hw$trend_change)
        same("this week's planned change", "Weight, week by week", w$goal_change, "Home, this week", hw$goal_change)
      }
    }
    if (has("weight_status")) {
      ws <- get("SELECT * FROM weight_status")
      same("BJJ goal a week", "Weight tile", ws$bjj_goal, "Home, this week", hw$bjj_goal)
      same("BJJ met at", "Weight tile", ws$bjj_met_at, "Home, this week", hw$bjj_met_at)
      same("lifting goal a week", "Weight tile", ws$lifting_goal, "Home, this week", hw$lifting_goal)
      same("lifting met at", "Weight tile", ws$lifting_met_at, "Home, this week", hw$lifting_met_at)
    }
    if (has("riding_targets")) {
      rt <- get("SELECT * FROM riding_targets")
      t <- rt$target_km[rt$year == as.integer(format(as.Date(hw$as_of[1]), "%Y"))]
      if (length(t)) same("km a week, even pace", "Engine tab (km a year / 52)", t / 52, "Home, this week", hw$km_pace)
    }
  }
  # A variant ratio Scenarios borrows is the one Strength shows as set for that
  # variant (strength_variant_ratios). Read structured columns (variant_lift,
  # variant_ratio) rather than parsing summary prose so copy edits can't blind it.
  if (has("quest_scenarios") && has("strength_variant_ratios") &&
      all(c("variant_lift", "variant_ratio") %in% DBI::dbListFields(con, "quest_scenarios"))) {
    sc <- get("SELECT id, variant_lift, variant_ratio FROM quest_scenarios WHERE variant_ratio IS NOT NULL")
    vr <- get("SELECT variant, lift, configured FROM strength_variant_ratios")
    for (i in seq_len(nrow(sc))) {
      ex <- qb$exercise[qb$id == sc$id[i]]
      set <- vr$configured[vr$lift == sc$variant_lift[i] &
                           (!length(ex) || is.na(ex[1]) || vr$variant == ex[1]) &
                           !is.na(vr$configured)]
      same(sprintf("variant ratio (%s)", sc$id[i]), "Scenarios", sc$variant_ratio[i],
           "Strength, variant ratios", if (length(set)) set[1] else NA_real_)
    }
  }
  # The odds of a strength target by its date (Milestone 1.6: Target
  # odds): Strength's table and the Scenarios, where both judge the same
  # number by the same date (target_odds())
  if (has("quest_scenarios") && has("strength_target_odds") && "odds" %in% DBI::dbListFields(con, "quest_scenarios")) {
    so <- get("SELECT * FROM strength_target_odds")
    sc <- get("SELECT id, odds, deadline FROM quest_scenarios")
    for (i in which(qb$metric == "e1rm_bar_kg")) {
      o <- so[so$exercise %in% qb$exercise[i] & abs(so$target_kg - qb$target_value[i]) < 1e-9, ]
      s <- sc[sc$id == qb$id[i], ]
      if (nrow(o) && nrow(s) && identical(as.Date(o$date[1]), as.Date(s$deadline[1]))) {
        same(sprintf("%s: odds of the target by its date", qb$exercise[i]), "Strength (forecast table)", o$odds,
             "Scenarios", s$odds, tol = 1e-6)
      }
    }
  }
  # A quest's next checkpoint (Milestone 1.7: Staged quests): the Scenarios'
  # value is the one the card and the Roadmap gate judge (quest_checkpoints)
  if (has("quest_scenarios") && has("quest_checkpoints") &&
      "next_checkpoint_value" %in% DBI::dbListFields(con, "quest_scenarios")) {
    sc <- get("SELECT id, next_checkpoint_value, next_checkpoint_date FROM quest_scenarios
               WHERE next_checkpoint_value IS NOT NULL")
    cp <- get("SELECT id, due, value FROM quest_checkpoints")
    for (i in seq_len(nrow(sc))) {
      m <- cp[cp$id == sc$id[i] & as.Date(cp$due) == as.Date(sc$next_checkpoint_date[i]), ]
      same(sprintf("%s: next checkpoint, %s", sc$id[i], format(as.Date(sc$next_checkpoint_date[i]))),
           "Scenarios", sc$next_checkpoint_value[i], "Quest card and Roadmap gate", m$value)
    }
  }
  # Freshness (R/freshness.R): a card's Provisional tag and Home's Sources
  # strip (and the page stamps) judge the same refresh of the same source
  if (has("data_freshness") && "data_source" %in% names(qb)) {
    fr <- get("SELECT source, refreshed_on FROM data_freshness")
    for (i in which(!is.na(qb$data_source))) {
      same(sprintf("%s: last refresh of %s", qb$id[i], qb$data_source[i]), "Home card", qb$refreshed_on[i],
           "Sources (Home, page stamps)", fr$refreshed_on[fr$source == qb$data_source[i]])
    }
  }
  for (t in c("quest_scenarios", "relic_status", "roadmap_phases", "home_week")) {
    if (has(t)) same("as of", "Home", qb$as_of, t, get(sprintf("SELECT max(as_of) AS d FROM %s", t))$d)
  }
  dplyr::bind_rows(out)
}

# For the pipeline: stop the build when two views disagree
assert_views <- function(db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  v <- check_views(con)
  bad <- v %>% filter(!ok)
  if (nrow(bad)) {
    stop("The tabs disagree (R/consistency.R):\n",
         paste0("  - ", bad$check, ": ", bad$a, " ", bad$a_value, ", ", bad$b, " ", bad$b_value, collapse = "\n"),
         call. = FALSE)
  }
  message("✓ views consistent (", nrow(v), " checks)")
  invisible(v)
}

# The Quest Board (R/quests.R) on synthetic data and the example config.

source(testthat::test_path("..", "..", "R", "quests.R"))

fake_quest_data <- function() {
  days <- as.Date("2029-11-01") + 0:120
  list(
    weight = tibble::tibble(date = days, trend_kg = seq(82, 76, length.out = length(days))),
    strength = tibble::tibble(
      date = as.Date(c("2029-12-01", "2030-01-10", "2030-01-20")),
      lift = "Barbell Back Squat", e1rm = c(100, 110, 120)
    ),
    rides = tibble::tibble(
      date = as.Date(c("2029-12-20", "2030-01-05", "2030-02-01")),
      km = c(50, 99.9, 100), elev_m = c(300, 900, 799)
    ),
    sessions = tibble::tibble(date = as.Date("2030-01-31") - c(0, 3, 7, 10, 14, 20, 27, 28), kind = "bjj"),
    climbs = tibble::tibble(
      date = as.Date(c("2030-01-15", "2030-01-25")), climb = "Example Hill",
      status = c("clean", "clean"), bike_id = c("other", "roadie")
    )
  )
}

test_that("decreasing: progress from the baseline, then from the value on progress_start", {
  q <- list(id = "w", kind = "decreasing", metric = "weight_trend_kg",
            baseline = list(value = 82, date = "2029-11-01"), target = 75)
  d <- fake_quest_data()
  cfg <- list(progress_start = "2030-01-01")
  # Before progress_start: counts from the baseline
  now <- quest_now(q, d, "2029-12-15", cfg)
  expect_equal(now$source, "live")
  start <- quest_start(q, d, "2029-12-15", cfg)
  expect_equal(start, 82)
  p <- quest_progress(q, now, start)
  expect_equal(p$share, (82 - now$value) / 7)
  # After: counts from the trend on 1 January
  start2 <- quest_start(q, d, "2030-02-15", cfg)
  expect_equal(start2, d$weight$trend_kg[d$weight$date == as.Date("2030-01-01")])
  # Never below 0 or above 1
  expect_equal(quest_progress(q, list(value = 90, source = "live"), 82)$share, 0)
  expect_equal(quest_progress(q, list(value = 70, source = "live"), 82)$share, 1)
})

test_that("e1RM now: mean of the last n sessions, baseline without any", {
  q <- list(id = "s", kind = "increasing", metric = "e1rm_bar_kg", exercise = "Barbell Back Squat",
            baseline = list(value = 95, date = "2029-11-01"), target = 140)
  d <- fake_quest_data()
  expect_equal(quest_now(q, d, "2030-02-01")$value, 115)
  expect_equal(quest_now(q, d, "2030-02-01", list(now_sessions = 1))$value, 120)
  expect_equal(quest_now(q, d, "2030-01-15")$value, 105)
  b <- quest_now(q, d, "2029-11-15")
  expect_equal(b$source, "baseline")
  expect_equal(b$value, 95)
})

test_that("single_ratio: the heavy single on the bar, baseline on the same scale", {
  q <- list(id = "s", kind = "increasing", metric = "e1rm_bar_kg", exercise = "Barbell Back Squat",
            single_ratio = 0.9, baseline = list(low = 90, high = 100, date = "2029-11-01"), target = 140)
  d <- fake_quest_data()
  now <- quest_now(q, d, "2030-02-01", list(now_sessions = 1))
  expect_equal(now$value, 108)
  expect_equal(now$e1rm, 120)
  b <- quest_now(q, d, "2029-11-15")
  expect_equal(b$text, "81\u201390")
  expect_equal(quest_start(q, d, "2029-12-15", list()), 81)
  board <- quest_board(list(quests = list(q), now_sessions = 1), d, "2030-02-01")
  expect_match(board$source_note, "Heavy single on the bar \\(estimate\\): e1RM 120.0 \u00D7 0.900")
  expect_equal(board$now_e1rm, 120)
})

test_that("hold: held within the band of the target", {
  q <- list(id = "b", kind = "hold", metric = "e1rm_bar_kg", target = 100)
  expect_match(quest_progress(q, list(value = 97.5, source = "live"))$label, "^Held")
  expect_match(quest_progress(q, list(value = 97.4, source = "live"))$label, "^Below")
  expect_match(quest_progress(q, list(value = 98, source = "live"), cfg = list(hold_band_kg = 1))$label, "^Below")
  # The bar: share of the way from the start value to the target
  p <- quest_progress(q, list(value = 95, source = "live"), start = 90)
  expect_equal(p$share, 0.5)
  expect_match(p$label, "^Below: 50% of the way from 90 kg")
  expect_true(is.na(quest_progress(q, list(value = 95, source = "live"))$share))   # no start: no bar
})

test_that("cumulative: the year so far stands in before the quest's year", {
  q <- list(id = "r", kind = "cumulative", metric = "ride_km_ytd", target = 2000)
  d <- fake_quest_data()
  cfg <- list(year = 2030)
  before <- quest_now(q, d, "2029-12-31", cfg)
  expect_equal(before$value, 50)
  expect_match(quest_progress(q, before, as_of = "2029-12-31", cfg = cfg)$label, "50 km in 2029 so far")
  during <- quest_now(q, d, "2030-02-15", cfg)
  expect_equal(during$value, 199.9)
  p <- quest_progress(q, during, as_of = as.Date("2030-02-15"), cfg = cfg)
  expect_equal(p$share, 199.9 / 2000)
  expect_match(p$label, sprintf("even pace would be at %d km", round(2000 * 46 / 365)))
})

test_that("goal ride: both distance and climbing, in the quest's year", {
  q <- list(id = "r", kind = "cumulative", metric = "ride_km_ytd", target = 2000,
            extra = list(goal_ride = list(km = 100, gain_m = 800)))
  d <- fake_quest_data()
  # 99.9 km with 900 m, then 100 km with 799 m: neither counts
  expect_match(quest_extras(q, d, list(value = 0), as.Date("2030-03-01"), list(year = 2030)), "not yet")
  d$rides$elev_m[3] <- 800
  expect_match(quest_extras(q, d, list(value = 0), as.Date("2030-03-01"), list(year = 2030)), "ridden on 1 Feb 2030")
})

test_that("rate: sessions over the last 28 days, or not logged", {
  q <- list(id = "j", kind = "rate", metric = "bjj_sessions_per_week", target = 2, met_at = 1.6)
  d <- fake_quest_data()
  now <- quest_now(q, d, "2030-01-31")
  expect_equal(now$value, 7 / 4)                    # 28 days ago falls outside
  expect_match(quest_progress(q, now)$label, "^Met")
  d$sessions <- d$sessions[0, ]
  none <- quest_now(q, d, "2030-01-31")
  expect_equal(none$text, "not logged")
  expect_true(is.na(quest_progress(q, none)$share))
})

test_that("event: a clean ascent on the named bike, or a stage ticked by hand", {
  d <- fake_quest_data()
  q <- list(id = "h", kind = "event", metric = "climb_clean", target = list(text = "Clean"), stages = list(
    list(label = "On the roadie", climb = "Example Hill", bike = "roadie"),
    list(label = "Any bike, from February", climb = "Example Hill", since = "2030-02-01"),
    list(label = "By hand", done = "2030-03-01")
  ))
  now <- quest_now(q, d, "2030-02-15")
  expect_equal(now$value, 1)
  expect_equal(now$stages[[1]], as.Date("2030-01-25"))
  expect_true(is.na(now$stages[[2]]))
  expect_true(is.na(now$stages[[3]]))               # ticked for a later day
  p <- quest_progress(q, now)
  expect_equal(p$share, 1 / 3)
  expect_match(p$label, "^1 of 3")
  expect_equal(quest_now(q, d, "2030-03-01")$value, 2)
})

test_that("a stage with relic: is done when the Reliquary's manual log has it", {
  q <- list(id = "b", kind = "event", metric = "manual", stages = list(list(label = "Blue", relic = "IX")))
  d <- fake_quest_data()
  expect_true(is.na(quest_now(q, d, "2030-02-15")$stages[[1]]))          # no log at all
  d$events <- tibble::tibble(date = as.Date(c("2030-02-10", "2030-01-05")), relic = c("IX", "III"))
  expect_equal(quest_now(q, d, "2030-02-15")$stages[[1]], as.Date("2030-02-10"))
  expect_true(is.na(quest_now(q, d, "2030-02-09")$stages[[1]]))           # logged for a later day
})

test_that("the example config builds a board, one row per quest", {
  cfg <- example_oath()
  b <- quest_board(cfg, fake_quest_data(), as_of = "2030-02-15")
  expect_equal(nrow(b), length(cfg$quests))
  expect_equal(b$id, vapply(cfg$quests, `[[`, "", "id"))
  expect_equal(sum(b$role == "main"), 1)
  expect_true(all(b$accent %in% 1:4))
  expect_equal(b$headline[b$id == "bodyweight"], sprintf("%.1f → 75 kg", quest_now(cfg$quests[[2]], fake_quest_data(), "2030-02-15")$value))
  expect_match(b$progress[b$id == "hill"], "^1 of 1")     # no bike named: any bike counts
})

test_that("checkpoint: met when the card's value reaches it by its date, judged on the date after", {
  q <- list(id = "s", kind = "increasing", metric = "e1rm_bar_kg", exercise = "Barbell Back Squat",
            single_ratio = 1, baseline = list(value = 90, date = "2029-11-01"), target = 140,
            checkpoint = list(date = "2030-01-15", value = 110))
  d <- fake_quest_data()                                 # e1RM 100, 110, 120 on 1 Dec, 10 Jan, 20 Jan
  cfg <- list(now_sessions = 1)
  hit <- quest_checkpoint(q, d, "2030-01-12", cfg)
  expect_true(hit$met)
  expect_equal(hit$met_on, as.Date("2030-01-10"))
  early <- quest_checkpoint(q, d, "2030-01-05", cfg)    # before the date, not reached yet
  expect_false(early$met); expect_false(early$missed)
  q$checkpoint$value <- 115
  late <- quest_checkpoint(q, d, "2030-02-01", cfg)     # 120 on 20 Jan is after the date
  expect_false(late$met); expect_true(late$missed)
  expect_match(quest_board(list(quests = list(q), now_sessions = 1), d, "2030-02-01")$extras,
               "☐ Checkpoint 15 Jan 2030: 115 kg, missed")
  q$checkpoint$value <- NULL
  expect_null(quest_checkpoint(q, d, "2030-02-01", cfg))
  q$checkpoint$value <- 110
  cps <- quest_checkpoints(list(quests = list(q), now_sessions = 1), d, "2030-02-01")
  expect_equal(cps$id, "s"); expect_true(cps$met)
})

test_that("several checkpoints: each judged on its own date, one row each, the card lists them", {
  q <- list(id = "s", kind = "increasing", metric = "e1rm_bar_kg", exercise = "Barbell Back Squat",
            single_ratio = 1, baseline = list(value = 90, date = "2029-11-01"), target = 140,
            checkpoints = list(list(date = "2030-03-31", value = 130), list(date = "2030-01-15", value = 110)))
  d <- fake_quest_data()                                 # e1RM 100, 110, 120 on 1 Dec, 10 Jan, 20 Jan
  cfg <- list(quests = list(q), now_sessions = 1)
  cps <- quest_checkpoints(cfg, d, "2030-02-01")
  expect_equal(cps$stage, 1:2)
  expect_equal(cps$due, as.Date(c("2030-01-15", "2030-03-31")))   # in date order, whatever the config's
  expect_equal(cps$met, c(TRUE, FALSE))
  ex <- quest_board(cfg, d, "2030-02-01")$extras
  expect_match(ex, "☑ Checkpoint 15 Jan 2030: 110 kg, reached 10 Jan 2030")
  expect_match(ex, "☐ Checkpoint 31 Mar 2030: 130 kg")
  expect_equal(checkpoint_list(NULL), list())
  expect_equal(length(checkpoint_list(list(date = "2030-01-01", value = 1))), 1)
})

test_that("history: the card's number week by week, ending on as_of", {
  d <- fake_quest_data()
  cfg <- list(year = 2030, progress_start = "2030-01-01", quests = list(
    list(id = "w", kind = "decreasing", metric = "weight_trend_kg", target = 75),
    list(id = "km", kind = "cumulative", metric = "ride_km_ytd", target = 2000),
    list(id = "hill", kind = "event", metric = "climb_clean", stages = list(list(label = "x", climb = "Example Hill")))
  ))
  as_of <- as.Date("2030-02-20")
  h <- quest_history(cfg, d, as_of)
  w <- quest_window(cfg, as_of)
  expect_equal(w$from, as.Date("2030-01-01") - 182)
  expect_equal(w$to, as.Date("2030-12-31"))
  # Events and steps have no series
  expect_setequal(unique(h$id), c("w", "km"))
  # The last point is quest_now() on as_of: the card's headline
  for (q in cfg$quests[1:2]) {
    last <- h[h$id == q$id & h$date == as_of, ]
    expect_equal(last$value, quest_now(q, d, as_of, cfg)$value)
  }
  # Weekly from the window's start; nothing after as_of
  gaps <- diff(sort(h$date[h$id == "w"]))
  expect_true(all(utils::head(gaps, -1) == 7))
  expect_true(all(h$date <= as_of))
  # A year's running total: only the counted year (no drop on 1 January)
  expect_true(all(format(h$date[h$id == "km"], "%Y") == "2030"))
})

test_that("the board carries each card's source and its refresh day; manual stages have none", {
  source(testthat::test_path("..", "..", "R", "freshness.R"), local = TRUE)
  r <- landing_refreshed(c("x/MacroFactor-20301110093000.xlsx"), c("2030-11-12T090000Z_strava_activities.json"))
  d <- fake_quest_data()
  d$refreshed <- r
  cfg <- list(year = 2030, quests = list(
    list(id = "w", kind = "decreasing", metric = "weight_trend_kg", target = 75),
    list(id = "km", kind = "cumulative", metric = "ride_km_ytd", target = 2000),
    list(id = "m", kind = "steps", metric = "milestones_done", stages = list(list(label = "a", done = "2030-01-02")))))
  b <- quest_board(cfg, d, as.Date("2030-02-01"))
  expect_equal(b$data_source, c("macrofactor", "strava", NA))
  expect_equal(b$refreshed_on, as.Date(c("2030-11-10", "2030-11-12", NA)))
})

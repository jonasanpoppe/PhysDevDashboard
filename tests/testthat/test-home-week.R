# Home's weekly check (R/home_week.R) on synthetic weeks: the calendar week
# holding as_of, each number from its one source.

source(testthat::test_path("..", "..", "R", "home_week.R"))

# The week of Monday 3 Jun 2030; Sunday 2 Jun belongs to the week before
weekly <- tibble::tibble(week = as.Date(c("2030-05-27", "2030-06-03")), trend_change = c(-0.5, -0.2),
                         goal_change = c(-0.4, -0.4), met = c(TRUE, FALSE))
sessions <- tibble::tibble(date = as.Date(c("2030-06-02", "2030-06-03", "2030-06-05", "2030-06-04", "2030-06-06")),
                           kind = c("bjj", "bjj", "bjj", "lifting", "lifting"))
rides <- tibble::tibble(date = as.Date(c("2030-06-02", "2030-06-04", "2030-06-06")), km = c(50, 30, 20))
cfg <- list(bjj = list(per_week = 2), lifting = list(per_week = 3))
export_to <- function(last) tibble::tibble(date = seq(as.Date("2030-05-20"), as.Date(last), by = "day"))

test_that("this week: Weight's bar for the week, sessions and km so far, the week's goals", {
  hw <- home_week(weekly, export_to("2030-06-06"), sessions, rides, cfg, list("2030" = 2080),
                  adherence = 0.8, as_of = "2030-06-06")              # a Thursday
  expect_equal(hw$week, as.Date("2030-06-03"))                         # its Monday
  expect_true(hw$in_export)
  expect_equal(c(hw$trend_change, hw$goal_change), c(-0.2, -0.4))     # the week's row, as Weight's bar
  expect_false(hw$weight_met)
  expect_equal(c(hw$bjj, hw$bjj_goal, hw$bjj_met_at), c(2, 2, 1.6))
  expect_equal(c(hw$lifting, hw$lifting_goal, hw$lifting_met_at), c(2, 3, 2.4))
  expect_equal(hw$lifting_to, as.Date("2030-06-06"))
  expect_equal(hw$km, 50)                                              # 30 + 20: not last Sunday's 50
  expect_equal(hw$km_pace, 40)                                         # 2080 km a year / 52
})

test_that("an export older than the week: no weight row; lifting counted to the export's last day", {
  before <- home_week(weekly[1, ], export_to("2030-06-01"), sessions, rides, cfg, list("2030" = 2080),
                      adherence = 0.8, as_of = "2030-06-06")
  expect_false(before$in_export)
  expect_true(is.na(before$trend_change) && is.na(before$weight_met))
  expect_equal(before$export_day, as.Date("2030-06-01"))
  expect_equal(before$lifting, 0)                                      # counted to 1 Jun: before the week
  expect_equal(before$bjj, 2)                                          # BJJ from Strava: to as_of
  mid <- home_week(weekly, export_to("2030-06-04"), sessions, rides, cfg, list("2030" = 2080),
                   adherence = 0.8, as_of = "2030-06-06")
  expect_equal(c(mid$lifting, as.numeric(mid$lifting_to - as.Date("2030-06-04"))), c(1, 0))   # 6 Jun's not yet
})

test_that("Sunday is the week's last day; a year without a km target has no pace", {
  hw <- home_week(weekly, export_to("2030-06-09"), sessions, rides, cfg, list("2029" = 1000),
                  adherence = 0.8, as_of = "2030-06-09")
  expect_equal(hw$week, as.Date("2030-06-03"))
  expect_true(is.na(hw$km_pace))
  expect_true(is.na(home_week(weekly, export_to("2030-06-09"), sessions, rides, list(), NULL,
                              adherence = 0.8, as_of = "2030-06-09")$bjj_goal))   # no goals: no "of"
})

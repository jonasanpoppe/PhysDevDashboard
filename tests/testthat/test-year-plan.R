source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
source(testthat::test_path("..", "..", "R", "plot_engine.R"))
source(testthat::test_path("..", "..", "R", "plot_riding.R"))
source(testthat::test_path("..", "..", "R", "plan_config.R"))
source(testthat::test_path("..", "..", "R", "year_plan.R"))

riding <- yaml::read_yaml(testthat::test_path("..", "..", "config", "goals.example.yml"))$riding
rides <- tibble::tibble(date = as.Date(c("2029-12-30", "2030-03-10", "2030-04-14", "2030-05-20", "2030-05-26")),
                        km = c(200, 59.9, 65, 85, 81), elev_m = c(2000, 300, 100, 499, 500))

test_that("blocks: in order, with the one as_of falls in, its last day included", {
  b <- year_plan_blocks(riding$year_plan, "2030-06-02")
  expect_equal(b$state, c("done", "current", "ahead", "ahead"))
  expect_equal(nrow(year_plan_blocks(NULL)), 0)
})

test_that("months: ridden up to as_of beside the guide, none for a month to come", {
  m <- year_plan_months(riding$year_plan, rides, "2030-05-20")
  expect_equal(m$ridden[m$month == as.Date("2030-05-01")], 85)
  expect_equal(m$ridden[m$month == as.Date("2030-01-01")], 0)
  expect_true(is.na(m$ridden[m$month == as.Date("2030-06-01")]))
  expect_equal(unlist(m[nrow(m), c("km_low", "km_high")], use.names = FALSE), c(120, 160))
})

test_that("long rides: distance and climbing both, in the goal's year; the next one", {
  s <- year_plan_steps(riding, rides, "2030-05-20")
  expect_equal(s$km, c(60, 80, 100))
  expect_equal(s$goal, c(FALSE, FALSE, TRUE))
  # 59.9 km is short of 60; 85 km with 499 m is short of 500 m
  expect_equal(s$ridden_on, as.Date(c("2030-04-14", NA, NA)))
  expect_equal(unique(s$longest_km), 85)                       # not last year's 200
  expect_equal(year_plan_next(s)$km, 80)
  s <- year_plan_steps(riding, rides, "2030-05-26")
  expect_equal(s$ridden_on[2], as.Date("2030-05-26"))
  expect_equal(year_plan_next(s)$km, 100)
})

test_that("the check names gaps, months and long rides out of order", {
  expect_length(check_year_plan(riding), 0)
  expect_length(check_year_plan(list(annual_km = list("2030" = 1000))), 0)   # no plan: nothing to check
  bad <- riding
  bad$year_plan$blocks$build$from <- "2030-03-06"
  names(bad$year_plan$monthly_km)[1] <- "2030-13"
  bad$long_rides[[2]]$km <- 50
  expect_match(check_year_plan(bad), "build doesn't start the day after base ends", all = FALSE)
  expect_match(check_year_plan(bad), "'2030-13' isn't a month", all = FALSE)
  expect_match(check_year_plan(bad), "must grow by date", all = FALSE)
})

test_that("the charts build: a diamond per long ride, a guide per month", {
  b <- year_plan_blocks(riding$year_plan, "2030-05-20")
  p <- ggplot2::ggplot_build(plot_year_plan_rides(rides, b, year_plan_steps(riding, rides, "2030-05-20")))
  diamonds <- Filter(\(d) "shape" %in% names(d) && all(d$shape == 23), p$data)[[1]]
  expect_equal(nrow(diamonds), 3)
  expect_equal(length(unique(diamonds$fill)), 2)               # one ridden, two not
  m <- ggplot2::ggplot_build(plot_year_plan_months(year_plan_months(riding$year_plan, rides, "2030-05-20")))
  expect_equal(nrow(m$data[[1]]), 5)
  expect_equal(nrow(m$data[[3]]), 7)
})

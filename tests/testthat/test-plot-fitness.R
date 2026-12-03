source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
source(testthat::test_path("..", "..", "R", "plot_fitness.R"))

test_that("the load chart keeps the shared date range", {
  f <- fake_fitness_tables()
  x <- fitness_xlim(f$seasons, f$load)
  expect_equal(x, c(as.Date("2030-03-01") - 60, max(f$load$date)))
  b <- ggplot2::ggplot_build(plot_fitness_load(f$load, x))
  expect_equal(as.Date(b$layout$panel_params[[1]]$x$limits, origin = "1970-01-01"), x, tolerance = 1)
})

test_that("seasons: a box over the weeks, a dot per week, the model's estimate beside it", {
  f <- fake_fitness_tables()
  g <- plot_fitness_seasons(f$seasons, f$weeks, 150)
  b <- ggplot2::ggplot_build(g)
  expect_equal(nrow(b$data[[1]]), 2)                             # one box per season
  expect_equal(b$data[[1]]$middle, c(median(f$weeks$watts_at_ref[1:6]), median(f$weeks$watts_at_ref[7:14])))
  expect_equal(nrow(b$data[[2]]), nrow(f$weeks))                 # a dot per week
  expect_equal(b$data[[4]]$y, c(360, 340))                       # the estimates
  expect_match(b$data[[5]]$label[1], "^model 360 W\n\\(330")
  expect_equal(b$layout$panel_params[[1]]$x$get_labels(), c("2030", "2031"))
})

source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
source(testthat::test_path("..", "..", "R", "data_flags.R"))
source(testthat::test_path("..", "..", "R", "weight_plan.R"))
source(testthat::test_path("..", "..", "R", "plot_weight.R"))

test_that("weight charts build: trend with pace, weeks by status, intake with goal", {
  d <- build_weight_daily(fake_macrofactor_daily(), fake_goal())
  w <- build_weight_weekly(d, tibble::tibble(date = as.Date(character()), kind = character()), fake_goal())
  b <- ggplot2::ggplot_build(plot_weight_trend(d, fake_goal()))
  expect_equal(min(b$data[[3]]$y), 75)                       # the pace reaches the target
  wk <- ggplot2::ggplot_build(plot_weight_weeks(w))
  expect_gt(nrow(wk$data[[2]]), 0)
  intake <- plot_weight_intake(w, "protein_g", goal_value = 140)
  expect_true("GeomHline" %in% vapply(intake$layers, \(l) class(l$geom)[1], ""))
  expect_false("GeomHline" %in% vapply(plot_weight_intake(w, "steps")$layers, \(l) class(l$geom)[1], ""))
})

test_that("a flagged weigh-in is ringed on the trend", {
  source(testthat::test_path("..", "..", "R", "plot_data_checks.R"))
  d <- build_weight_daily(fake_macrofactor_daily(), fake_goal())
  day <- d$date[!is.na(d$scale_kg)][5]
  f <- tibble::tibble(date = day, variable = "scale_kg", era = "all", value = 90, reviewed = FALSE)
  b <- ggplot2::ggplot_build(plot_weight_trend(d, fake_goal(), flags = f))
  rings <- purrr::keep(b$data, \(l) "shape" %in% names(l) && any(l$shape %in% 21))
  expect_length(rings, 1)
  expect_equal(rings[[1]]$y, 90)
})

source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
source(testthat::test_path("..", "..", "R", "plot_engine.R"))
source(testthat::test_path("..", "..", "R", "analytics.R"))
source(testthat::test_path("..", "..", "R", "plot_analytics.R"))

test_that("analytics charts build", {
  d <- fake_analytics_daily()
  s <- analytics_series(d, analytics_variables(d))
  p <- analytics_pair(d, s, "scale_kg", "steps", smooth = "7d")
  sc <- plot_analytics_scatter(p, "Scale weight, kg", "Steps, steps")
  expect_s3_class(ggplot_build(sc), "ggplot_built")
  expect_equal(sc$labels$x, "Scale weight, kg")
  for (f in analytics_fits) {
    expect_s3_class(ggplot_build(plot_analytics_scatter(p, "X", "Y", fit = f)), "ggplot_built")
  }

  td <- bind_rows(smooth_series(filter(d, variable == "scale_kg"), "level", "7d") %>% mutate(panel = "A"),
                  smooth_series(filter(d, variable == "ride_h"), "volume", "7d") %>% mutate(panel = "B"))
  tp <- ggplot_build(plot_analytics_time(td))
  expect_equal(length(unique(tp$layout$layout$PANEL)), 2)      # two panels, never a dual axis
  td3 <- bind_rows(td, smooth_series(filter(d, variable == "steps"), "volume", "7d") %>% mutate(panel = "C"))
  tp3 <- ggplot_build(plot_analytics_time(td3, sparse = "C"))
  expect_equal(length(unique(tp3$layout$layout$PANEL)), 3)     # up to three series, stacked

  dt <- mutate(td3, trend = value, edge = row_number() < 5)
  expect_s3_class(ggplot_build(plot_analytics_time(dt, detrended = c("A", "B"))), "ggplot_built")
  ov <- ggplot_build(plot_analytics_time(mutate(td3, value = analytics_z(value), .by = panel),
                                         overlay = TRUE, ylab = "SDs"))
  expect_equal(length(unique(ov$layout$layout$PANEL)), 1)      # overlay: one panel

  # A series with a source: one line, coloured by it, with a sensor legend
  ts <- mutate(td, source = if_else(panel == "B", if_else(date < median(date), "wrist", "chest_strap"), NA_character_))
  cols <- source_colours(c("wrist", "chest_strap"))
  expect_equal(names(cols), c("chest_strap", "wrist"))                 # the strap first, the usual colour
  sp <- plot_analytics_time(ts, source_colours = cols)
  sb <- ggplot_build(sp)
  path <- sb$data[[which(vapply(sp$layers, \(l) class(l$geom)[1], "") == "GeomPath")]]
  expect_setequal(unique(path$colour), unname(cols))
  expect_equal(sp$scales$get_scales("colour")$name, "Source")
  expect_equal(source_label("chest_strap"), "Chest strap")
  # Without colours, the source is ignored
  expect_false("GeomPath" %in% vapply(plot_analytics_time(ts)$layers, \(l) class(l$geom)[1], ""))

  m <- analytics_matrix(d, s, smooth = "daily")
  mb <- ggplot_build(plot_analytics_matrix(m, setNames(s$series_label, s$series)))
  expect_equal(nrow(mb$data[[1]]), nrow(s)^2)
})

test_that("top pairs: each pair once, never a variable against its other era", {
  d <- fake_analytics_daily()
  s <- analytics_series(d, analytics_variables(d))
  top <- analytics_top_pairs(analytics_matrix(d, s, smooth = "daily"), s, k = 50)
  expect_false(any(top$x == top$y))
  expect_equal(nrow(dplyr::distinct(top, a = pmin(x, y), b = pmax(x, y))), nrow(top))
  expect_equal(top$rho, top$rho[order(-abs(top$rho))])
  top3 <- analytics_top_pairs(analytics_matrix(d, s, lag = 3, smooth = "daily"), s, lag = 3, k = 3)
  expect_equal(top3$x[1], "scale_kg")                           # the lagged relationship comes first
})

test_that("one fit per year: a line per year with enough points, in its colour, no band", {
  d <- fake_analytics_daily()
  s <- analytics_series(d, analytics_variables(d))
  p <- analytics_pair(d, s, "scale_kg", "steps", smooth = "7d") %>%
    mutate(year = c(2029L, 2030L)[(row_number() > n() / 2) + 1L])      # two years
  p <- bind_rows(p, tibble(x = 1, y = 1, year = 2031L))                 # a year with one point: no line
  b <- ggplot_build(plot_analytics_scatter(p, "X", "Y", by_year = TRUE))
  lines <- b$data[[1]]
  years <- p %>% count(year) %>% filter(n >= 5)
  expect_equal(length(unique(lines$group)), nrow(years))
  expect_equal(nrow(years), 2)
  expect_false("ymin" %in% names(lines))                    # no band
  expect_setequal(unique(lines$colour), unname(engine_year_colours(sort(unique(p$year)))[as.character(years$year)]))
})

source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
source(testthat::test_path("..", "..", "R", "plot_engine.R"))
source(testthat::test_path("..", "..", "R", "riding.R"))
source(testthat::test_path("..", "..", "R", "plot_riding.R"))
source(testthat::test_path("..", "..", "R", "climb_record.R"))      # fmt_mmss

test_that("rides: ride types only, km and speed", {
  acts <- tibble::tibble(activity_id = 1:3, date = as.Date("2030-05-01"), name = c("a", "b", "c"),
                         sport_type = c("Ride", "Run", "GravelRide"), distance_m = c(50000, 10000, 30000),
                         moving_s = c(7200, 3000, 3600), elev_gain_m = c(500, 50, 200))
  r <- build_rides(acts, ride_types = c("Ride", "GravelRide"))
  expect_equal(r$activity_id, c("1", "3"))
  expect_equal(r$km, c(50, 30))
  expect_equal(r$avg_kmh, c(25, 30))
})

test_that("cumulative km restart each year", {
  r <- fake_riding_tables()$rides
  cum <- rides_cumulative(r)
  first_2031 <- cum[cum$year == 2031, ][1, ]
  expect_equal(first_2031$km_cum, r$km[r$year == 2031][1])
  expect_equal(max(cum$km_cum[cum$year == 2030]), sum(r$km[r$year == 2030]))
})

test_that("plan bands: seconds per band from the HR histogram, bands inclusive", {
  hist <- tibble::tibble(activity_id = "1", hr = c(130, 133, 142, 143, 150, 156, 158, 159),
                         seconds = 10)
  rides <- tibble::tibble(activity_id = "1", date = as.Date("2030-05-01"))
  b <- build_plan_bands(hist, rides, list(z2 = c(133, 142), sweet_spot = c(150, 156), sweet_spot_cap = 158))
  expect_equal(c(b$z2_s, b$sweet_spot_s, b$above_cap_s, b$hr_s), c(20, 20, 10, 80))
  expect_equal(b$hr_era, "unknown")                    # no devices given
})

test_that("plan bands: each ride labelled with its heart-rate sensor era", {
  hist <- tibble::tibble(activity_id = c("1", "2", "3"), hr = 140, seconds = 10)
  rides <- tibble::tibble(activity_id = c("1", "2", "3"), date = as.Date("2030-05-01") + 0:2)
  acts <- tibble::tibble(activity_id = c("1", "2", "3"),
                         device_name = c("Example Watch", "Example Bike Computer", "Other"))
  b <- build_plan_bands(hist, rides, list(z2 = c(133, 142), sweet_spot = c(150, 156), sweet_spot_cap = 158),
                        acts, list("Example Bike Computer" = "chest_strap", "Example Watch" = "wrist"))
  expect_equal(b$hr_era, c("wrist", "chest_strap", "unknown"))
})

test_that("riding charts build, with the target pace for target years shown", {
  t <- fake_riding_tables()
  p <- plot_rides_cumulative(rides_cumulative(t$rides), t$targets, c(2030, 2031))
  expect_true(any(vapply(p$layers, \(l) class(l$geom)[1], "") == "GeomLine"))     # 2031 target shown
  p2 <- plot_rides_cumulative(rides_cumulative(t$rides), t$targets, 2030)
  expect_false(any(vapply(p2$layers, \(l) class(l$geom)[1], "") == "GeomLine"))   # no target for 2030
  expect_s3_class(ggplot2::ggplot_build(plot_rides_monthly(t$rides, 2030)), "ggplot_built")
  expect_s3_class(ggplot2::ggplot_build(plot_plan_bands(t$bands)), "ggplot_built")
})

test_that("long rides: the longest of each month above, the long rides' speed and each year's median below", {
  t <- fake_riding_tables()
  t$rides$avg_kmh <- ifelse(t$rides$year == 2031, 27, 25)
  b <- ggplot2::ggplot_build(plot_rides_long(t$rides, min_km = 50))
  n_months <- length(unique(format(t$rides$date, "%Y-%m")))
  expect_equal(nrow(b$data[[1]]), nrow(t$rides))                          # every ride, faint
  expect_equal(nrow(b$data[[4]]), n_months)                               # the longest of each month
  expect_equal(nrow(b$data[[7]]), sum(t$rides$km >= 50))                  # the long rides' speeds
  expect_equal(sort(b$data[[5]]$y), c(25, 27))                            # each year's median
  expect_match(b$data[[6]]$label, "^2030: 25.0 km/h, \\d+ rides$", all = FALSE)
  # A year filter keeps its rides only
  b2 <- ggplot2::ggplot_build(plot_rides_long(t$rides, years = 2031, min_km = 50))
  expect_equal(nrow(b2$data[[1]]), sum(t$rides$year == 2031))
})

test_that("long rides at the same heart rate: the slope and the year recovered, one era only", {
  source(testthat::test_path("..", "..", "R", "common.R"))
  set.seed(2)
  n <- 60
  year <- rep(c(2030L, 2031L), each = n / 2)
  km <- runif(n, 50, 110); mpk <- runif(n, 1, 8); hr <- runif(n, 120, 150)
  acts <- tibble::tibble(activity_id = as.character(seq_len(n)), avg_hr = hr,
                         device_name = ifelse(seq_len(n) %% 10 == 0, "Example Watch", "Example Bike Computer"))
  rides <- tibble::tibble(activity_id = acts$activity_id, date = as.Date(paste0(year, "-05-01")) + seq_len(n),
                          year = year, km = km, elev_m = mpk * km,
                          avg_kmh = 5 + 0.15 * hr - 0.3 * mpk + 1 * log(km) + 0.8 * (year == 2031L) + rnorm(n, 0, 0.3))
  rides <- dplyr::bind_rows(rides, tibble::tibble(activity_id = "short", date = as.Date("2030-06-01"), year = 2030L,
                                                  km = 30, elev_m = 100, avg_kmh = 25))
  acts <- dplyr::bind_rows(acts, tibble::tibble(activity_id = "short", avg_hr = 140, device_name = "Example Bike Computer"))
  eras <- list("Example Bike Computer" = "chest_strap", "Example Watch" = "wrist")
  lr <- long_ride_efficiency(rides, acts, eras)
  expect_equal(nrow(lr$rides), n - n / 10)                                # wrist rides and the short one left out
  expect_true(all(lr$rides$hr_era == "chest_strap"))
  co <- setNames(lr$terms$estimate, lr$terms$term)
  expect_equal(unname(co["avg_hr"]), 0.15, tolerance = 0.1)
  expect_equal(unname(co["season2031"]), 0.8, tolerance = 0.2)
  r1 <- lr$rides[1, ]
  expect_equal(r1$kmh_at_ref, r1$avg_kmh + co[["avg_hr"]] * (r1$ref_hr - r1$avg_hr))
  expect_equal(r1$ref_hr %% 5, 0)
  # Too few rides: empty tables, no error
  expect_equal(nrow(long_ride_efficiency(rides[1:5, ], acts, eras)$rides), 0)
  # The figure: two panels, a line per year
  b <- ggplot2::ggplot_build(plot_rides_efficiency(lr$rides))
  expect_equal(nrow(b$layout$layout), 2)
  expect_equal(length(unique(b$data[[1]]$group)), 2)
  expect_equal(nrow(b$data[[2]]), 2 * nrow(lr$rides))                     # each ride in both panels
  expect_setequal(b$data[[2]]$x[b$data[[2]]$PANEL == 2], lr$rides$elev_m) # right: total climbing, m
})

test_that("plan bands: one stack per week, a strip in the week's sensor colour", {
  t <- fake_riding_tables()
  p <- plot_plan_bands(t$bands)
  b <- ggplot2::ggplot_build(p)
  tiles <- b$data[[which(vapply(p$layers, \(l) class(l$geom)[1], "") == "GeomSegment")]]
  expect_equal(nrow(tiles), nrow(t$bands))                              # one ride a week here
  expect_setequal(unique(tiles$colour), unname(source_colours(c("wrist", "chest_strap"))))
  expect_true(all(tiles$y < 0))                                         # under the bars
  # Without an era: the stacks only
  p0 <- plot_plan_bands(dplyr::select(t$bands, -hr_era))
  expect_false("GeomSegment" %in% vapply(p0$layers, \(l) class(l$geom)[1], ""))
})

test_that("benchmark: clean attempts filled, stopped ones labelled with their stop", {
  a <- fake_climb_tables()$efforts
  a <- a[a$climb == "Example Berg", ]
  b <- ggplot2::ggplot_build(plot_benchmark(a))
  labels <- b$data[[4]]$label
  expect_true(any(grepl("70s stop", labels)))
  expect_equal(nrow(b$data[[2]]), 2)                 # clean + top
})

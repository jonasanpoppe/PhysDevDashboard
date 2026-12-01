source(testthat::test_path("..", "..", "R", "theme_physdev.R"))   # source_label()
source(testthat::test_path("..", "..", "R", "analytics.R"))
source(testthat::test_path("..", "..", "R", "homogenise.R"))

test_that("a variable is one series as measured, the homogenised one beside it (a model output, presets' pick)", {
  vit <- tibble::tibble(date = as.Date("2030-01-01") + 0:1, metric = "rhr",
                        era = c("fitbit", "garmin"), value = c(60, 50))
  hom <- tibble::tibble(date = as.Date("2030-01-01") + 0:1, metric = "rhr", era = "homogenised",
                        source_era = c("fitbit", "garmin"), value = c(52, 50),
                        value_low = c(51, 50), value_high = c(53, 50))
  empty <- function(...) tibble::tibble(date = as.Date(character()), ...)
  d <- build_analytics_daily(
    tibble::tibble(date = as.Date("2030-01-01"), scale_kg = 80, trend_kg = 80, kcal = NA,
                   protein_g = NA, steps = NA, expenditure_kcal = NA),
    vit,
    tibble::tibble(date = as.Date("2030-01-01") + 0:1, ride_h = 0, run_h = 0, ride_6w_hpw = 0,
                   run_6w_hpw = 0, fitness_h = 0, fatigue_h = 0),
    empty(kind = character()), empty(z2_s = numeric(), sweet_spot_s = numeric()),
    tibble::tibble(date = as.Date("2030-01-01"), group = "Bench", main = TRUE, e1rm = 100),
    tibble::tibble(date = as.Date("2030-01-01"), status = "clean", short = FALSE, wkg = 4),
    vitals_homogenised = hom)
  expect_equal(d$value[d$variable == "rhr" & d$era == "homogenised"], c(52, 50))
  expect_equal(d$value[d$variable == "rhr" & d$era == "fitbit"], 60)         # original untouched
  expect_equal(d$source[d$variable == "rhr" & d$era == "homogenised"], c("fitbit", "garmin"))
  s <- analytics_series(d, analytics_variables(d))
  expect_equal(s$series[s$variable == "rhr"], c("rhr", "rhr@homogenised"))
  expect_equal(s$kind[s$series == "rhr@homogenised"], "model output")
  expect_equal(s$kind[s$series == "rhr"], "measurement")
  expect_equal(s$series_label[s$series == "rhr@homogenised"], "Resting HR · homogenised")
  expect_equal(resolve_series(s, "rhr"), "rhr@homogenised")
  # As measured: both eras, each its own source; homogenised: the device behind each value
  m <- analytics_values(d, s[s$series == "rhr", ], smooth = "daily")
  expect_equal(m$value, c(60, 50))
  expect_equal(m$source, c("fitbit", "garmin"))
  h <- analytics_values(d, s[s$series == "rhr@homogenised", ], smooth = "daily")
  expect_equal(h$value, c(52, 50))
  expect_equal(h$source, c("fitbit", "garmin"))
  expect_match(analytics_eras_note(s[s$series == "rhr", ], c("fitbit", "garmin"), TRUE),
               "Fitbit, then Garmin.*homogenised series puts them on one")
  expect_null(analytics_eras_note(s[s$series == "rhr@homogenised", ], c("fitbit", "garmin")))
})

test_that("smoothing and detrending stay within an era", {
  days <- as.Date("2030-01-01") + 0:19
  d <- tibble::tibble(date = days, variable = "rhr", era = rep(c("fitbit", "garmin"), each = 10),
                      value = rep(c(60, 50), each = 10), source = NA_character_)
  s <- analytics_series(d, analytics_variables(d))
  v <- analytics_values(d, s, smooth = "7d")
  # No 7-day mean mixes the two: each era starts again after 4 days
  expect_equal(unique(v$value[v$source == "fitbit"]), 60)
  expect_equal(unique(v$value[v$source == "garmin"]), 50)
  expect_equal(min(v$date[v$source == "garmin"]), days[14])
})

test_that("expenditure from before MacroFactor's reset is its own era, beside the current one", {
  wd <- tibble::tibble(date = as.Date("2030-03-01") + 0:1, scale_kg = 80, trend_kg = 80, kcal = 2500,
                       protein_g = 150, expenditure_kcal = c(2700, 2710))
  empty <- function(...) tibble::tibble(date = as.Date(character()), ...)
  args <- list(wd, empty(metric = character(), era = character(), value = numeric()),
               tibble::tibble(date = wd$date, ride_h = 0, run_h = 0, ride_6w_hpw = 0, run_6w_hpw = 0,
                              fitness_h = 0, fatigue_h = 0),
               empty(kind = character()), empty(z2_s = numeric(), sweet_spot_s = numeric()),
               tibble::tibble(date = as.Date("2030-03-01"), group = "Bench", main = TRUE, e1rm = 100),
               tibble::tibble(date = as.Date("2030-03-01"), status = "clean", short = FALSE, wkg = 4))
  old <- tibble::tibble(date = as.Date("2029-01-01") + 0:2, expenditure_kcal = c(2900, 2890, 2880),
                        export_date = as.Date("2029-01-04"))
  d <- do.call(build_analytics_daily, c(args, list(expenditure_backfill = old)))
  e <- d[d$variable == "expenditure_kcal", ]
  expect_equal(e$value[e$era == "before reset"], c(2900, 2890, 2880))
  expect_equal(e$value[e$era == "since reset"], c(2700, 2710))
  s <- analytics_series(d, analytics_variables(d))
  expect_equal(s$series[s$variable == "expenditure_kcal"], "expenditure_kcal")   # one series, two runs
  expect_true(all(s$kind[s$variable == "expenditure_kcal"] == "model output"))
  expect_equal(resolve_series(s, "expenditure_kcal"), "expenditure_kcal")
  v <- analytics_values(d, s[s$variable == "expenditure_kcal", ], smooth = "daily")
  expect_equal(v$source, rep(c("before reset", "since reset"), c(3, 2)))
  # Without a backfill: one series, as before
  d0 <- do.call(build_analytics_daily, c(args, list(expenditure_backfill = old[0, ])))
  expect_equal(unique(d0$era[d0$variable == "expenditure_kcal"]), "all")
})

test_that("build_analytics_daily: eras kept, sleep in hours, volumes 0 on rest days", {
  wd <- tibble::tibble(date = as.Date("2030-01-01") + 0:2, scale_kg = c(80, NA, 79.8), trend_kg = 80,
                       kcal = 2500, protein_g = 150, steps = 8000, expenditure_kcal = 2700)
  vit <- tibble::tibble(date = as.Date(c("2030-01-01", "2030-01-02", "2030-01-02")),
                        metric = c("hrv", "hrv", "sleep_s"), era = c("fitbit", "garmin", "garmin"),
                        value = c(50, 60, 7.5 * 3600))
  load <- tibble::tibble(date = as.Date("2030-01-01") + 0:2, ride_h = c(1, 0, 2), run_h = 0,
                         ride_6w_hpw = 3, run_6w_hpw = 1, fitness_h = 0.5, fatigue_h = 0.6)
  sess <- tibble::tibble(date = as.Date("2030-01-02"), kind = "bjj", source = "strava")
  bands <- tibble::tibble(activity_id = c("1", "2"), date = as.Date(c("2030-01-01", "2030-01-03")),
                          z2_s = c(1800, 3600), sweet_spot_s = 0, above_cap_s = 0, hr_s = 3600)
  ss <- tibble::tibble(date = as.Date("2030-01-03"), group = c("Bench", "Bench", "Curls"),
                       main = c(TRUE, TRUE, FALSE), e1rm = c(100, 102, 40))
  eff <- tibble::tibble(date = as.Date("2030-01-03"), status = c("clean", "early", "clean"),
                        short = c(FALSE, FALSE, TRUE), wkg = c(4, 5, 6))

  dev <- tibble::tibble(date = as.Date("2030-01-01") + 0:2, era = c("fitbit", "fitbit", "garmin"),
                        steps = c(6000, 7000, 9000))
  d <- build_analytics_daily(wd, vit, load, sess, bands, ss, eff, device_steps = dev)
  get <- function(v, e = "all") d$value[d$variable == v & d$era == e]

  # Steps from the device, by era; MacroFactor's 8000 a day nowhere
  expect_equal(get("steps", "fitbit"), c(6000, 7000))
  expect_equal(get("steps", "garmin"), 9000)
  expect_length(get("steps"), 0)
  expect_false(8000 %in% d$value[d$variable == "steps"])
  # A homogenised steps series comes in beside the eras
  hom <- tibble::tibble(date = dev$date, metric = "steps", era = "homogenised",
                        source_era = dev$era, value = c(4800, 5600, 9000))
  dh <- build_analytics_daily(wd, vit, load, sess, bands, ss, eff, vitals_homogenised = hom, device_steps = dev)
  expect_equal(dh$value[dh$variable == "steps" & dh$era == "homogenised"], c(4800, 5600, 9000))

  expect_equal(get("scale_kg"), c(80, 79.8))                  # missing days stay missing
  expect_equal(get("hrv", "fitbit"), 50)
  expect_equal(get("hrv", "garmin"), 60)
  expect_equal(get("sleep_h", "garmin"), 7.5)
  expect_equal(get("load_6w_hpw"), c(4, 4, 4))
  expect_equal(get("bjj"), c(1, 0))                            # from its first session, 0-filled after
  expect_length(get("lifting"), 0)                             # never recorded: no series, not 0s
  expect_equal(get("z2_h"), c(0.5, 0, 1))
  expect_equal(get("e1rm_bench"), 102)                         # main lifts only, best of the day
  expect_false(any(startsWith(d$variable, "e1rm_curls")))
  expect_equal(get("wkg"), 4)                                  # clean or top, not short

  # With the forecast's lifts: per reference lift, measured and homogenised
  fc <- list(exercises = list(bench = "Bench"), variants = list("Curls" = list(lift = "bench", ratio = 0.4)))
  ss2 <- dplyr::mutate(ss, lift = c("Bench", "Bench", "Curls"))
  d2 <- build_analytics_daily(wd, vit, load, sess, bands, ss2, eff, strength_fc = fc)
  expect_setequal(unique(d2$era[d2$variable == "e1rm_bench"]), c("measured", "homogenised"))
  expect_equal(d2$value[d2$variable == "e1rm_bench" & d2$era == "homogenised"], 102)   # the lift itself that day
  expect_equal(e1rm_names(ss2, fc), "Bench")
  s2 <- analytics_series(d2, analytics_variables(d2, e1rm_names(ss2, fc)))
  expect_setequal(s2$series[s2$variable == "e1rm_bench"], c("e1rm_bench", "e1rm_bench@homogenised"))
  expect_equal(s2$kind[s2$series == "e1rm_bench@homogenised"], "model output")

  v <- analytics_variables(d, e1rm_groups = c("Bench"))
  expect_equal(v$label[v$variable == "e1rm_bench"], "e1RM: Bench")
  expect_false("spo2" %in% v$variable)                         # absent variables dropped
  s <- analytics_series(d, v)
  expect_equal(s$series[s$variable == "hrv"], "hrv")
  expect_equal(s$series_label[s$series == "hrv"], "HRV")
  expect_equal(s$series[s$variable == "bjj"], "bjj")
})

test_that("smoothing: 7-day mean needs 4 values, volumes sum, weekly runs Monday to Sunday", {
  days <- as.Date("2030-01-07") + 0:13                         # 2030-01-07 is a Monday
  lv <- tibble::tibble(date = days, value = seq_along(days))
  m <- smooth_series(lv, "level", "7d")
  expect_equal(m$date[1], days[4])                             # first day with 4 values
  expect_equal(m$value[m$date == days[7]], mean(1:7))
  gappy <- lv[c(1, 2, 3, 10, 11, 12, 13, 14), ]
  g <- smooth_series(gappy, "level", "7d")
  expect_false(any(g$date %in% days[4:12]))                    # under 4 values in the window

  vol <- tibble::tibble(date = days, value = rep(c(1, 0), 7))
  expect_equal(smooth_series(vol, "volume", "7d")$value[1], 4) # 1+0+1+0+1+0+1
  w <- smooth_series(vol, "volume", "weekly")
  expect_equal(w$date, days[c(1, 8)])
  expect_equal(w$value, c(4, 3))
  expect_equal(smooth_series(lv, "level", "weekly")$value, c(4, 11))

  sp <- tibble::tibble(date = days[c(2, 9)], value = c(100, 110))
  expect_equal(nrow(smooth_series(sp, "sparse", "7d")), 8)     # every day with a value in the last 7
})

test_that("pairs: the lag finds the delayed relationship", {
  d <- fake_analytics_daily()
  s <- analytics_series(d, analytics_variables(d))
  rho_at <- function(lag) {
    p <- analytics_pair(d, s, "scale_kg", "rhr", lag = lag, smooth = "daily")
    cor(p$x, p$y, method = "spearman")
  }
  expect_gt(rho_at(3), 0.95)
  expect_gt(rho_at(3), rho_at(0))
  p <- analytics_pair(d, s, "scale_kg", "rhr", lag = 3, smooth = "daily")
  # weekly: the lag rounds to whole weeks
  pw <- analytics_pair(d, s, "scale_kg", "steps", lag = 9, smooth = "weekly")
  pw1 <- analytics_pair(d, s, "scale_kg", "steps", lag = 7, smooth = "weekly")
  expect_equal(pw, pw1)
  expect_error(analytics_pair(d, s, "hrv", "rhr@fitbit"), "unknown series")
})

test_that("fit stats: rho and the line's slope, each with an interval; none for tiny samples", {
  d <- fake_analytics_daily()
  s <- analytics_series(d, analytics_variables(d))
  p <- analytics_pair(d, s, "sleep_h", "hrv", smooth = "daily")
  r <- analytics_fit_stats(p$x, p$y, block = 14, reps = 300)
  expect_gt(r$rho, 0.8)
  expect_true(r$rho_low <= r$rho && r$rho <= r$rho_high)
  expect_equal(r$effect, unname(coef(lm(y ~ x, p))[2]))       # the line in the scatter
  expect_true(r$effect_low <= r$effect && r$effect <= r$effect_high)
  expect_equal(r$effect, 8, tolerance = 0.1)                    # hrv = 40 + 8 * sleep + noise
  expect_equal(r$r2, summary(lm(y ~ x, p))$r.squared)
  noise <- analytics_pair(d, s, "steps", "scale_kg", smooth = "7d")
  rn <- analytics_fit_stats(noise$x, noise$y, reps = 300)
  expect_true(rn$rho_high - rn$rho_low > 0.1)
  tiny <- analytics_fit_stats(1:5, c(2, 1, 4, 3, 5))
  expect_equal(tiny$n, 5)
  expect_true(is.na(tiny$rho_low) && is.na(tiny$effect_low))
  expect_identical(analytics_fit_stats(p$x, p$y, reps = 100), analytics_fit_stats(p$x, p$y, reps = 100))
})

test_that("fits: log per doubling, quadratic turning point, loess has no numbers", {
  x <- rep(c(1, 2, 4, 8, 16), 6)
  r <- analytics_fit_stats(x, 3 + 5 * log(x), fit = "log", reps = 50)
  expect_equal(r$effect, 5 * log(2))                            # per doubling of X
  expect_equal(r$r2, 1)
  q <- analytics_fit_stats(1:30, (1:30 - 12)^2, fit = "quadratic", reps = 50)
  expect_equal(q$turn, 12)
  expect_true(is.na(q$effect))
  expect_true(is.na(analytics_fit_stats(1:30, 30:1, fit = "quadratic", reps = 50)$turn))
  expect_match(analytics_fit_stats(c(0, x), c(1, x), fit = "log")$note, "above 0")
  l <- analytics_fit_stats(1:30, (1:30)^2, fit = "loess", reps = 50)
  expect_equal(l$rho, 1)
  expect_true(is.na(l$r2) && is.na(l$effect))
  expect_error(analytics_fit_stats(1:30, 1:30, fit = "cubic"))
})

test_that("matrix: no variable against itself or its family, thin pairs blank", {
  d <- fake_analytics_daily()
  d <- dplyr::bind_rows(d, dplyr::filter(d, variable == "scale_kg") %>% dplyr::mutate(variable = "trend_kg"))
  s <- analytics_series(d, analytics_variables(d))
  m <- analytics_matrix(d, s, lag = 0, smooth = "daily")
  expect_true(all(is.na(m$rho[m$x == m$y])))
  expect_true(is.na(m$rho[m$x == "scale_kg" & m$y == "trend_kg"]))          # weight against weight
  expect_false(is.na(m$rho[m$x == "sleep_h" & m$y == "hrv"]))
  expect_true(analytics_same_family(s, "scale_kg", "trend_kg"))
  expect_false(analytics_same_family(s, "scale_kg", "steps"))
  m3 <- analytics_matrix(d, s, lag = 3, smooth = "daily")
  at <- function(mm) mm$rho[mm$x == "scale_kg" & mm$y == "rhr"]
  expect_gt(at(m3), at(m))
  p <- analytics_pair(d, s, "scale_kg", "rhr", lag = 3, smooth = "daily")
  expect_equal(at(m3), cor(p$x, p$y, method = "spearman"))     # same pairing as the scatter
  late <- analytics_matrix(d, s, smooth = "daily", from = max(d$date) - 20)
  expect_true(all(is.na(late$rho)))                             # under 30 pairs
})

test_that("detrending: rolling mean, LOESS, change, weekday effect, edges and gaps", {
  days <- seq(as.Date("2025-01-01"), by = "day", length.out = 200)
  set.seed(1)
  lin <- tibble(date = days, value = 50 + 0.1 * seq_along(days) + rnorm(200, sd = 0.5))

  for (m in c("rolling", "loess")) {
    r <- detrend_series(lin, m, window = 56L)
    mid <- filter(r, !edge)
    expect_lt(abs(mean(mid$value)), 0.2)                                      # centred on 0
    expect_lt(abs(coef(lm(value ~ as.numeric(date), mid))[[2]]), 0.005)       # no slope left
    expect_equal(r$raw + 0, lin$value[match(r$date, lin$date)])               # raw kept
    expect_equal(mid$value, mid$raw - mid$trend)
  }

  # A constant leaves nothing; ends of a centred window are flagged
  const <- tibble(date = days, value = 7)
  r <- detrend_series(const, "rolling", window = 28L)
  expect_true(all(abs(r$value) < 1e-12))
  expect_equal(sum(r$edge), 2 * 7)                  # a half of the window under half filled
  expect_false(any(r$edge[8:193]))

  # Change from the day before; no trend to show
  d <- detrend_series(tibble(date = days[1:5], value = c(1, 3, 6, 10, 15)), "diff")
  expect_equal(d$value, c(2, 3, 4, 5))
  expect_true(all(is.na(d$trend)))

  # A weekday rhythm is removed when asked, daily values only
  wk <- tibble(date = days, value = 100 + ifelse(format(days, "%u") %in% c("6", "7"), 50, 0))
  expect_lt(max(abs(detrend_series(wk, "rolling", weekday = TRUE)$value)), 1e-9)
  expect_gt(max(abs(detrend_series(wk, "rolling", weekday = FALSE)$value)), 10)

  # A gap: days whose window is under half full get no value
  gappy <- filter(lin, !(date >= as.Date("2025-03-01") & date < as.Date("2025-05-01")))
  g <- detrend_series(gappy, "rolling", window = 28L)
  expect_false(any(g$date >= as.Date("2025-03-01") & g$date < as.Date("2025-05-01")))
  expect_true(all(!is.na(g$value)))
  expect_true(all(g$edge[g$date %in% (as.Date("2025-03-01") + c(-1, 60))]))   # beside the gap: lighter

  # Weekly values: the window is in weeks (56 days = 4 weeks each side, cut at the ends)
  weekly <- tibble(date = seq(as.Date("2025-01-06"), by = "week", length.out = 30), value = 1:30)
  w <- detrend_series(weekly, "rolling", window = 56L, step = 7L)
  expect_equal(sum(w$edge), 4)
  expect_equal(w$value[5:26], rep(0, 22))           # full window: a straight line leaves 0
})

test_that("detrending through the views: sparse series untouched, labels say what was removed", {
  d <- fake_analytics_daily()
  s <- analytics_series(d, analytics_variables(d))
  sp <- s[s$agg == "sparse", ][1, ]
  if (nrow(sp) == 1 && !is.na(sp$series)) {
    expect_equal(analytics_values(d, sp, "daily", "rolling")$value,
                 analytics_values(d, sp, "daily", "none")$value)
    expect_equal(analytics_detrend_label(sp, "rolling"), "")
  }
  st <- s[s$variable == "steps", ][1, ]
  expect_match(analytics_detrend_label(st, "rolling", 56L, "daily"), "weekday effect .* 56-day mean")
  expect_match(analytics_detrend_label(st, "diff", 56L, "weekly"), "week before")
  p0 <- analytics_pair(d, s, "scale_kg", "steps", smooth = "daily")
  p1 <- analytics_pair(d, s, "scale_kg", "steps", smooth = "daily", detrend = "loess")
  expect_false(isTRUE(all.equal(p0$x, p1$x[match(p0$date, p1$date)])))
  m <- analytics_matrix(d, s, smooth = "daily", detrend = "rolling", window = 28L)
  expect_equal(nrow(m), nrow(s)^2)
})

test_that("plan bands: one series, 0-filled, each day with its heart-rate sensor as source", {
  wd <- tibble::tibble(date = as.Date("2030-01-01"), scale_kg = 80, trend_kg = 80, kcal = NA,
                       protein_g = NA, expenditure_kcal = NA)
  vit <- tibble::tibble(date = as.Date("2030-01-01"), metric = "rhr", era = "garmin", value = 50)
  load <- tibble::tibble(date = as.Date("2030-01-01") + 0:5, ride_h = 1, run_h = 0, ride_6w_hpw = 3,
                         run_6w_hpw = 0, fitness_h = 0.5, fatigue_h = 0.5)
  bands <- tibble::tibble(activity_id = as.character(1:4), date = as.Date("2030-01-01") + c(0, 2, 3, 5),
                          hr_era = c("wrist", "wrist", "chest_strap", "chest_strap"),
                          z2_s = 3600, sweet_spot_s = 0, above_cap_s = 0, hr_s = 3600)
  empty <- tibble::tibble(date = as.Date(character()), kind = character())
  d <- build_analytics_daily(wd, vit, load, empty, bands,
                             tibble::tibble(date = as.Date("2030-01-01"), group = "Bench", main = TRUE, e1rm = 100),
                             tibble::tibble(date = as.Date("2030-01-01"), status = "clean", short = FALSE, wkg = 4))
  z <- d[d$variable == "z2_h", ]
  expect_equal(unique(z$era), "all")
  expect_equal(z$value, c(1, 0, 1, 1, 0, 1))                   # 1 to 6 Jan
  # A day without a ride carries the last sensor
  expect_equal(z$source, rep(c("wrist", "chest_strap"), each = 3))
  expect_true(all(is.na(d$source[d$variable != "z2_h" & d$variable != "sweet_spot_h"])))
  s <- analytics_series(d, analytics_variables(d))
  expect_equal(s$series[s$variable == "z2_h"], "z2_h")
  # Smoothed values keep their source; a week takes its most frequent
  v <- analytics_values(d, s[s$variable == "z2_h", ], smooth = "daily")
  expect_equal(v$source, z$source)
  w <- analytics_values(d, s[s$variable == "z2_h", ], smooth = "weekly")
  expect_true(all(w$source %in% c("wrist", "chest_strap")))
})

test_that("a day with two sensors takes the one with more heart-rate time", {
  wd <- tibble::tibble(date = as.Date("2030-01-01"), scale_kg = 80, trend_kg = 80, kcal = NA,
                       protein_g = NA, expenditure_kcal = NA)
  vit <- tibble::tibble(date = as.Date("2030-01-01"), metric = "rhr", era = "garmin", value = 50)
  load <- tibble::tibble(date = as.Date("2030-01-01"), ride_h = 1, run_h = 0, ride_6w_hpw = 3,
                         run_6w_hpw = 0, fitness_h = 0.5, fatigue_h = 0.5)
  bands <- tibble::tibble(activity_id = c("1", "2"), date = as.Date("2030-01-01"),
                          hr_era = c("wrist", "chest_strap"), z2_s = c(600, 1200), sweet_spot_s = 0,
                          above_cap_s = 0, hr_s = c(600, 3000))
  empty <- tibble::tibble(date = as.Date(character()), kind = character())
  d <- build_analytics_daily(wd, vit, load, empty, bands,
                             tibble::tibble(date = as.Date("2030-01-01"), group = "Bench", main = TRUE, e1rm = 100),
                             tibble::tibble(date = as.Date("2030-01-01"), status = "clean", short = FALSE, wkg = 4))
  z <- d[d$variable == "z2_h", ]
  expect_equal(z$value, 0.5)
  expect_equal(z$source, "chest_strap")
})

test_that("a break of more than 28 days without rides has no sensor", {
  wd <- tibble::tibble(date = as.Date("2030-01-01"), scale_kg = 80, trend_kg = 80, kcal = NA,
                       protein_g = NA, expenditure_kcal = NA)
  vit <- tibble::tibble(date = as.Date("2030-01-01"), metric = "rhr", era = "garmin", value = 50)
  load <- tibble::tibble(date = as.Date("2030-01-01"), ride_h = 1, run_h = 0, ride_6w_hpw = 3,
                         run_6w_hpw = 0, fitness_h = 0.5, fatigue_h = 0.5)
  bands <- tibble::tibble(activity_id = c("1", "2"), date = as.Date("2030-01-01") + c(0, 60),
                          hr_era = c("wrist", "chest_strap"), z2_s = 3600, sweet_spot_s = 0,
                          above_cap_s = 0, hr_s = 3600)
  empty <- tibble::tibble(date = as.Date(character()), kind = character())
  d <- build_analytics_daily(wd, vit, load, empty, bands,
                             tibble::tibble(date = as.Date("2030-01-01"), group = "Bench", main = TRUE, e1rm = 100),
                             tibble::tibble(date = as.Date("2030-01-01"), status = "clean", short = FALSE, wkg = 4))
  z <- d[d$variable == "z2_h", ]
  expect_equal(z$source[1:29], rep("wrist", 29))                # the ride day and 28 after
  expect_true(all(is.na(z$source[30:60])))
  expect_equal(z$source[61], "chest_strap")
})

test_that("presets come from config/app.yml; a bad one stops the build with its name", {
  p <- analytics_presets_from_config(yaml::read_yaml(testthat::test_path("..", "..", "config", "app.example.yml")))
  expect_named(p, c("preset", "x", "y", "lag", "smooth"))
  expect_gt(nrow(p), 0)
  expect_type(p$lag, "integer")
  one <- function(...) list(analytics_presets = list(utils::modifyList(
    list(name = "P", pair = c("rhr", "hrv"), lag = 0, smooth = "7d"), list(...))))
  expect_equal(analytics_presets_from_config(one())$y, "hrv")
  expect_error(analytics_presets_from_config(one(lag = 1.5)), "P: lag must be a whole number")
  expect_error(analytics_presets_from_config(one(lag = 15)), "P: lag")
  expect_error(analytics_presets_from_config(one(smooth = "monthly")), "P: smooth")
  expect_error(analytics_presets_from_config(one(pair = "rhr")), "P: needs a name and a pair")
  expect_error(analytics_presets_from_config(list(analytics_presets = "rhr")), "must be a list")
  expect_equal(nrow(analytics_presets_from_config(list())), 0)        # none: no presets
  # Against the variables the data has
  vars <- tibble::tibble(variable = c("rhr", "hrv"))
  expect_equal(check_analytics_presets(analytics_presets_from_config(one()), vars)$x, "rhr")
  expect_error(check_analytics_presets(analytics_presets_from_config(one(pair = c("rhr", "hvr"))), vars),
               "P: no variable hvr")
})

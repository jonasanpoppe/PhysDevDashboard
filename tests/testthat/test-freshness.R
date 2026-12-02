# Freshness (R/freshness.R, app/freshness.R): how current each source is,
# judged by one function for Home, the page stamps and the cards' tag.
# Synthetic file names and dates.

source(testthat::test_path("..", "..", "R", "common.R"))
source(testthat::test_path("..", "..", "R", "freshness.R"))

settings <- c(macrofactor = 7, lifting = 7, garmin = 2, strava = 2)

test_that("each source's last refresh comes from its newest raw file's name", {
  r <- landing_refreshed(
    c("x/MacroFactor-20301110093000.xlsx", "x/MacroFactor-20301101120000.xlsx"),
    c("2030-11-05T101010Z_strava_activities.json", "2030-11-12T090000Z_strava_activities.json"),
    c("x/MacroFactor-20301108070000.csv"),
    c("2030-10-01_2030-10-30_garmin_api.json", "2030-10-31_2030-11-13_garmin_api.json"))
  expect_equal(r$macrofactor, as.Date("2030-11-10"))
  expect_equal(r$lifting, as.Date("2030-11-08"))
  expect_equal(r$garmin, as.Date("2030-11-13"))   # the fetch's last day, not its first
  expect_equal(r$strava, as.Date("2030-11-12"))
  expect_true(all(is.na(unlist(landing_refreshed()))))
})

test_that("a threshold per source from app.yml; a missing one stops", {
  cfg <- yaml::read_yaml(testthat::test_path("..", "..", "config", "app.example.yml"))
  s <- freshness_settings(cfg)
  expect_named(s, names(freshness_labels))
  expect_true(all(s > 0))
  cfg$freshness$stale_after_days$garmin <- NULL
  expect_error(freshness_settings(cfg), "garmin")
})

test_that("stale once the refresh is older than its threshold, on the day viewed", {
  fr <- freshness_table(
    list(macrofactor = as.Date("2030-11-10"), garmin = as.Date("2030-11-15"), strava = as.Date("2030-11-14")),
    list(macrofactor = as.Date("2030-11-10"), lifting = as.Date("2030-11-01"), strava = as.Date("2030-11-03")),
    settings)
  expect_equal(fr$source, names(freshness_labels))
  j <- source_freshness(fr, as.Date("2030-11-17"))
  # MacroFactor 7 days: not yet; Garmin 2: not yet; Strava 3 > 2: stale;
  # the lifting log never refreshed: unknown, not stale
  expect_equal(j$age_days, c(7, NA, 2, 3))
  expect_equal(j$stale, c(FALSE, NA, FALSE, TRUE))
  # No ride for two weeks is not stale data: judged on the refresh only
  quiet <- fr
  quiet$refreshed_on[quiet$source == "strava"] <- as.Date("2030-11-16")
  expect_false(source_freshness(quiet, as.Date("2030-11-17"))$stale[4])
  # A build dated after today (the demo) is never stale
  expect_false(any(source_freshness(fr, as.Date("2026-11-28"))$stale, na.rm = TRUE))
  # The words: the data's last day, and how long since the refresh when stale
  expect_equal(freshness_text(j[1, ]), "MacroFactor: data to 10 Nov 2030")
  expect_equal(freshness_text(j[4, ]), "Strava: data to 3 Nov 2030 (stale: refreshed 3 days ago)")
  expect_equal(freshness_text(j[3, ]), "Garmin: no data")
})

test_that("a page's stamp lists its sources and marks the stale one", {
  library(shiny)
  source(testthat::test_path("..", "..", "app", "pages.R"))
  source(testthat::test_path("..", "..", "app", "freshness.R"))
  # Every page with sources is a page, and every source is known
  expect_true(all(names(page_sources) %in% names(app_pages)))
  expect_true(all(unlist(page_sources) %in% names(freshness_labels)))
  fr <- source_freshness(freshness_table(
    list(macrofactor = as.Date("2030-11-16"), lifting = as.Date("2030-11-16"),
         garmin = as.Date("2030-11-16"), strava = as.Date("2030-11-10")),
    list(macrofactor = as.Date("2030-11-16"), lifting = as.Date("2030-11-15"),
         garmin = as.Date("2030-11-16"), strava = as.Date("2030-11-09")), settings), as.Date("2030-11-17"))
  weight <- as.character(page_stamp("weight", fr))
  expect_match(weight, "MacroFactor: data to 16 Nov 2030")
  expect_no_match(weight, "Strava|stale")
  engine <- as.character(page_stamp("engine", fr))
  expect_match(engine, "page-stamp-stale")
  expect_match(engine, "Strava: data to 9 Nov 2030 \\(stale")
  # Home and the pages without recent data carry no stamp; nor does an older database
  expect_null(page_stamp("oath", fr))
  expect_null(page_stamp("weight", NULL))
})

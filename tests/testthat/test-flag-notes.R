# The flags explained under a page's figure (app/flag_notes.R)

library(shiny)
source(testthat::test_path("..", "..", "R", "common.R"))
source(testthat::test_path("..", "..", "app", "flag_notes.R"))

test_that("each flag in view says when, which series and why; accepted ones say so", {
  f <- tibble::tibble(date = as.Date(c("2030-02-03", "2030-01-15")), variable = c("resp", "kcal"),
                      era = c("garmin", "all"), rule = c("far from the days around it", "nothing logged"),
                      detail = c("21 against a typical 14 (±14 days): 7.0 robust SDs above", "0 kcal logged"),
                      reviewed = c(FALSE, TRUE), note = c(NA, "fasting day"))
  labels <- tibble::tibble(variable = c("resp", "kcal"), label = c("Breathing rate", "Calories eaten"))
  html <- as.character(flag_notes(f, labels))
  expect_match(html, "2 flagged values in view \\(1 new\\)")
  expect_match(html, "3 Feb 2030 · Breathing rate · Garmin")
  expect_match(html, "7.0 robust SDs above")
  expect_match(html, "15 Jan 2030 · Calories eaten</strong>: nothing logged")   # no device for "all"
  expect_match(html, "accepted as real: fasting day")
  expect_match(html, "Analytics › Data checks")
  expect_null(flag_notes(f[0, ], labels))
  many <- f[rep(1, 15), ]
  expect_match(as.character(flag_notes(many, labels, max_items = 12)), "and 3 more")
})

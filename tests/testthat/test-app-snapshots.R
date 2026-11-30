# The app in a headless Chrome (shinytest2), on the synthetic database of
# helper-app-db.R. Two kinds of check:
#   - snapshots of each tab's rendered HTML (tests/testthat/_snaps/app-snapshots/):
#     a change to the page shows up as a diff to review, and is accepted with
#     testthat::snapshot_accept("app-snapshots")
#   - what only a browser runs: a quest card's click switching tabs, the
#     corporate switch and its memory in the browser (localStorage)
# Values, not screenshots: screenshots differ between machines (fonts load
# from Google, rendering differs by platform). Skips without Chrome.

skip_if_no_chrome <- function() {
  testthat::skip_if_not_installed("shinytest2")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  testthat::skip_if(is.null(chrome) || !nzchar(chrome), "no Chrome found")
}

# name: the snapshot files' prefix, one per test (shinytest2 numbers from 001);
# width and height: the window (412 x 915 is a phone: sidebars start closed)
local_app <- function(name = "app", env = parent.frame(), width = 1400, height = 1000) {
  dir <- withr::local_tempdir(.local_envir = env)
  fake <- write_fake_app_db(dir)
  dir.create(file.path(dir, "relics"))   # an art folder without cards: the note asks for one
  # NOT_CRAN: AppDriver skips itself "on CRAN" otherwise (this is no package)
  withr::local_envvar(PDD_DB = fake$db, PDD_RELIC_ART = file.path(dir, "relics"), NOT_CRAN = "true",
                      .local_envir = env)
  app <- shinytest2::AppDriver$new(
    testthat::test_path("..", "..", "app"), name = name, variant = NULL,
    load_timeout = 60 * 1000, timeout = 20 * 1000, height = height, width = width
  )
  withr::defer(app$stop(), envir = env)
  app
}

# An Oath page's output, after switching to its pill (hidden pages don't
# render). corporate: wait until the page is drawn in that look, not a stale
# copy.
tab_html <- function(app, tab, output, corporate = FALSE) {
  app$set_inputs(main = "oath", wait_ = FALSE)
  app$set_inputs(oath_page = tab, wait_ = FALSE)
  app$wait_for_js(sprintf("$('#%s > .oath%s').length > 0", output,
                          if (corporate) ".oath-corporate" else ":not(.oath-corporate)"),
                  timeout = 20 * 1000)
  app$wait_for_idle()
  as.character(app$get_value(output = output)$html)
}

test_that("snapshots: Home, Reliquary and Roadmap, in both looks", {
  skip_if_no_chrome()
  app <- local_app()
  for (tab in c("oath", "reliquary", "roadmap")) {
    tab_html(app, tab, paste0(tab, "-page"))
    app$expect_values(output = paste0(tab, "-page"), screenshot_args = FALSE)
  }
  app$set_inputs(corporate = TRUE)
  for (tab in c("oath", "reliquary", "roadmap")) {
    expect_match(tab_html(app, tab, paste0(tab, "-page"), corporate = TRUE), "oath-corporate")
    app$expect_values(output = paste0(tab, "-page"), screenshot_args = FALSE)
  }
})

test_that("a quest card's click opens its tab and pill; the hub links open their pages", {
  skip_if_no_chrome()
  app <- local_app()
  tab_html(app, "oath", "oath-page")
  # The first linked card on the board (bodyweight -> Body, the Weight pill)
  app$click(selector = ".oath-board > .oath-link:first-child")
  app$wait_for_js("$('#main').find('.nav-link.active').data('value') !== 'oath'", timeout = 10 * 1000)
  expect_equal(app$get_value(input = "main"), "body")
  expect_equal(app$get_value(input = "body_page"), "weight")
  # Each hub link on Home opens its Oath page
  for (page in c("roadmap", "scenarios", "reliquary")) {
    tab_html(app, "oath", "oath-page")
    app$click(selector = sprintf(".oath-more[onclick*=\"tab: '%s'\"]", page))
    app$wait_for_value(input = "oath_page", ignore = list("oath", NULL))
    expect_equal(app$get_value(input = "oath_page"), page)
  }
})

test_that("the corporate switch restyles the page and is remembered in the browser", {
  skip_if_no_chrome()
  app <- local_app()
  tab_html(app, "oath", "oath-page")
  expect_false(isTRUE(app$get_value(input = "corporate")))
  # Flip the switch as a click would (the change handler stores it)
  app$run_js("$('#corporate').prop('checked', true).trigger('change');")
  app$wait_for_value(input = "corporate", ignore = list(FALSE, NULL))
  app$wait_for_idle()
  expect_match(as.character(app$get_value(output = "oath-page")$html), "oath-corporate")
  expect_equal(app$get_js("localStorage.getItem('pdd-corporate')"), "1")
  # (A reload would end shinytest2's session, so the read-back on connect
  # isn't driven here; it is the same key.)
  app$run_js("$('#corporate').prop('checked', false).trigger('change');")
  app$wait_for_value(input = "corporate", ignore = list(TRUE, NULL))
  expect_equal(app$get_js("localStorage.getItem('pdd-corporate')"), "0")
})

test_that("two browsers keep their own look: a switch in one leaves the other as it was", {
  skip_if_no_chrome()
  a <- local_app("looks")
  # A second browser on the same app process: a phone and a laptop at once
  b <- shinytest2::AppDriver$new(a$get_url(), load_timeout = 60 * 1000, timeout = 20 * 1000)
  withr::defer(b$stop())
  tab_html(a, "oath", "oath-page")
  # b on Body › Weight, its figure drawn in the oath look
  b$set_inputs(main = "body", wait_ = FALSE)
  b$wait_for_js("$('#weight-plot img').length > 0", timeout = 20 * 1000)
  b$wait_for_idle()
  figure <- b$get_js("$('#weight-plot img').attr('src')")
  # a turns corporate
  a$set_inputs(corporate = TRUE)
  expect_match(tab_html(a, "oath", "oath-page", corporate = TRUE), "oath-corporate")
  # b: the figure not redrawn, Home's words still the oath's
  b$wait_for_idle()
  expect_identical(b$get_js("$('#weight-plot img').attr('src')"), figure)
  b$set_inputs(main = "oath", wait_ = FALSE)
  b$wait_for_js("$('#oath-page > .oath').length > 0", timeout = 20 * 1000)
  b$wait_for_idle()
  expect_false(b$get_js("$('#oath-page > .oath').hasClass('oath-corporate')"))
})

test_that("Scenarios: the verdict table, and a slider that moves it", {
  skip_if_no_chrome()
  app <- local_app("scenarios")
  app$set_inputs(main = "oath", wait_ = FALSE)
  app$set_inputs(oath_page = "scenarios", wait_ = FALSE)
  app$wait_for_js("$('#scenarios-verdicts table').length > 0", timeout = 20 * 1000)
  app$set_inputs(`scenarios-quest` = "bodyweight")
  app$wait_for_idle()
  app$expect_values(output = "scenarios-verdicts", screenshot_args = FALSE)
  # The weight sliders show for the weight figure only
  expect_true(app$get_js("$('#scenarios-rate').is(':visible')"))
  before <- as.character(app$get_value(output = "scenarios-verdicts")$html)
  app$set_inputs(`scenarios-rate` = 1, `scenarios-adherence` = 1)
  app$wait_for_idle()
  expect_false(identical(before, as.character(app$get_value(output = "scenarios-verdicts")$html)))
  app$set_inputs(`scenarios-quest` = "riding")
  app$wait_for_idle()
  expect_false(app$get_js("$('#scenarios-rate').is(':visible')"))
  expect_true(app$get_js("$('#scenarios-km_week').is(':visible')"))
})

test_that("the URL keeps the page: a reload opens where you were", {
  skip_if_no_chrome()
  app <- local_app("url")
  app$set_inputs(main = "body", wait_ = FALSE)
  app$set_inputs(body_page = "strength", wait_ = FALSE)
  app$wait_for_idle()
  expect_match(app$get_js("window.location.search"), "tab=body&page=strength")
  # A new session on that URL (what the quiet reload does) lands on Strength
  url <- paste0(app$get_url(), "?tab=body&page=strength")
  b <- shinytest2::AppDriver$new(url, load_timeout = 60 * 1000, timeout = 20 * 1000)
  withr::defer(b$stop())
  b$wait_for_value(input = "body_page", ignore = list(NULL, "weight"), timeout = 20 * 1000)
  expect_equal(b$get_value(input = "main"), "body")
  expect_equal(b$get_value(input = "body_page"), "strength")
})

test_that("Engine opens on Power by duration, its options in the sidebar", {
  skip_if_no_chrome()
  app <- local_app("engine")
  app$set_inputs(main = "engine", wait_ = FALSE)
  app$wait_for_js("$('#engine-power-plot').is(':visible')", timeout = 20 * 1000)
  expect_equal(app$get_value(input = "engine-view"), "power")
  expect_true(app$get_js("$('#engine-power-range').is(':visible')"))
  expect_false(app$get_js("$('#engine-climbs-table').is(':visible')"))
})

test_that("on a phone, Engine draws its figure while the sidebar is closed", {
  skip_if_no_chrome()
  app <- local_app("engine-phone", width = 412, height = 915)
  app$set_inputs(main = "engine", wait_ = FALSE)
  app$wait_for_js("$('#engine-power-plot img').length > 0", timeout = 20 * 1000)
  # The year filter isn't drawn (the sidebar is closed): the figure didn't wait for it
  expect_false(app$get_js("$('#engine-power-year_filter input').length > 0"))
})

test_that("on a phone, Weight's tiles sit two per row, at their compact size", {
  skip_if_no_chrome()
  app <- local_app("weight-phone", width = 412, height = 915)
  app$set_inputs(main = "body", wait_ = FALSE)
  app$wait_for_js("$('#weight-tiles .bslib-value-box').length > 0", timeout = 20 * 1000)
  expect_equal(app$get_js(
    "getComputedStyle(document.querySelector('#weight-tiles .bslib-grid')).gridTemplateColumns.split(' ').length"), 2)
  # app_rules()'s sizes, not bslib's own (as specific, and loaded later)
  rem <- function(el) app$get_js(sprintf(
    "parseFloat(getComputedStyle(document.querySelector('#weight-tiles %s')).fontSize) /
     parseFloat(getComputedStyle(document.documentElement).fontSize)", el))
  expect_equal(rem(".value-box-value"), 1.05, tolerance = 0.01)
  expect_equal(rem(".value-box-title"), 0.8, tolerance = 0.01)
})

# MacroFactor's logs from several exports (R/find_macrofactor_exports.R):
# a partial export adds to the history, never replaces it; the newest export
# covering a day decides that day. The quick export (.xlsx with a food log
# and a workout log) is told apart from the summary by its sheets.

root <- testthat::test_path("..", "..")
source(file.path(root, "fixtures", "macrofactor_schema.R"))
source(file.path(root, "fixtures", "make_macrofactor_fixture.R"))
for (f in c("find_macrofactor_exports", "load_macrofactor", "load_macrofactor_food_log",
            "e1rm", "load_macrofactor_workouts")) {
  source(file.path(root, "R", paste0(f, ".R")))
}

day <- function(d) as.Date("2030-01-01") + d
log_part <- function(days, what) tibble::tibble(date = day(days), item = what)

test_that("a partial export adds its days, the older history stays", {
  full <- log_part(0:9, "old")
  late <- log_part(8:12, "new")                       # an export of the last days only
  m <- macrofactor_merge_exports(list(full, late), c("20300101000000", "20300201000000"))
  expect_equal(sort(unique(m$date)), day(0:12))
  expect_equal(unique(m$item[m$date <= day(7)]), "old")
  expect_equal(unique(m$item[m$date >= day(8)]), "new")   # the overlap: the newer export
})

test_that("a day emptied in a newer export is gone; one outside its range stays", {
  full <- log_part(0:9, "old")
  edited <- log_part(c(3, 6), "new")                  # covers days 3-6, days 4 and 5 deleted
  m <- macrofactor_merge_exports(list(edited, full), c("20300301000000", "20300101000000"))
  expect_false(any(m$date %in% day(4:5)))
  expect_equal(m$item[m$date == day(3)], "new")
  expect_equal(m$item[m$date == day(9)], "old")
  # The order of the files doesn't matter, only their stamps
  m2 <- macrofactor_merge_exports(list(full, edited), c("20300101000000", "20300301000000"))
  expect_equal(dplyr::arrange(m, date), dplyr::arrange(m2, date))
})

test_that("an older partial export never cuts a newer full one", {
  m <- macrofactor_merge_exports(list(log_part(0:20, "full"), log_part(5:6, "old part")),
                                 c("20300501000000", "20300101000000"))
  expect_equal(unique(m$item), "full")
  expect_equal(nrow(m), 21)
})

test_that("the quick export is recognised by its sheets, read as both logs, and merged", {
  dir <- withr::local_tempdir()
  fx <- make_macrofactor_fixture(dir)
  food <- read_macrofactor_food_log(fx[["food_log"]])
  sets <- read_macrofactor_workout_log(fx[["workout_log"]])
  last <- max(food$date)
  # A quick export of the last week, as the app writes it (text cells),
  # with one food changed and one set added on its last day
  q_food <- read.csv(fx[["food_log"]], check.names = FALSE, colClasses = "character")
  q_food <- q_food[as.Date(q_food$Date) > last - 7, ]
  q_food$`Food Name`[nrow(q_food)] <- "Changed later"
  q_food$Time[nrow(q_food)] <- "00:30 AM"                          # how the quick export writes midnight
  q_sets <- read.csv(text = paste(enc2utf8(readLines(fx[["workout_log"]], encoding = "UTF-8")), collapse = "\n"),
                     check.names = FALSE, colClasses = "character")
  names(q_sets)[1] <- "Date"
  q_sets <- q_sets[as.Date(q_sets$Date) > max(sets$Date) - 7, ]
  q_sets$Exercise <- fix_double_utf8(q_sets$Exercise)             # the workbook isn't double-encoded
  q_sets <- rbind(q_sets, q_sets[nrow(q_sets), ])
  quick <- file.path(dir, "MacroFactor-20991231000000.xlsx")
  writexl::write_xlsx(list("Quick Export" = data.frame(x = 1), "Food Log" = q_food,
                           "Muscle Groups - Sets" = data.frame(x = 1), "Workout Log" = q_sets), quick)

  expect_equal(macrofactor_export_type(quick), "quick")
  expect_equal(macrofactor_export_type(fx[["summary"]]), "summary")
  expect_equal(find_macrofactor_exports(dir, types = "summary")$summary, unname(fx[["summary"]]))
  expect_equal(macrofactor_log_files(dir, "food_log"), unname(c(fx[["food_log"]], quick)))

  db <- file.path(dir, "t.duckdb")
  f <- suppressMessages(load_macrofactor_food_log(macrofactor_log_files(dir, "food_log"), db))
  expect_equal(range(f$date), range(food$date))                   # the history kept
  expect_equal(nrow(f), nrow(food))
  expect_true("Changed later" %in% f$food_name)
  expect_s3_class(f$time, "hms")
  expect_equal(as.numeric(f$time[f$food_name == "Changed later"]), 30 * 60)
  w <- suppressMessages(load_macrofactor_workouts(macrofactor_log_files(dir, "workout_log"), NULL, db))
  expect_equal(nrow(w), nrow(sets) + 1)                            # the added set, nothing lost
  expect_true("45° Leg Press" %in% w$exercise)
})

test_that("a workbook of neither kind is ignored, with a warning", {
  dir <- withr::local_tempdir()
  make_macrofactor_fixture(dir)
  writexl::write_xlsx(list(Other = data.frame(x = 1)), file.path(dir, "MacroFactor-20991231000000.xlsx"))
  expect_warning(ex <- find_macrofactor_exports(dir), "unrecognised")
  expect_false(grepl("2099", ex$summary))
})

test_that("expenditure from before the reset: old days only, with their export date, never empty-handed", {
  dir <- withr::local_tempdir()
  old <- make_macrofactor_fixture(file.path(dir, "backfill"), start = as.Date("2029-06-01"), days = 100)
  current <- tibble::tibble(date = as.Date("2029-08-01") + 0:9, expenditure = 2600)
  db <- file.path(dir, "health.db")
  paths <- macrofactor_backfill_files(file.path(dir, "backfill"))
  expect_equal(paths, unname(old["summary"]))               # the summary, not the logs beside it
  b <- load_macrofactor_expenditure_backfill(paths, current, db_path = db)
  expect_equal(range(b$date), as.Date(c("2029-06-01", "2029-07-31")))   # stops where the current estimates start
  expect_false(anyDuplicated(b$date) > 0)
  expect_equal(unique(b$export_date), as.Date(str_extract(basename(paths), "\\d{8}"), "%Y%m%d"))
  con <- DBI::dbConnect(duckdb::duckdb(), db, read_only = TRUE)
  expect_equal(DBI::dbGetQuery(con, "select count(*) n from macrofactor_expenditure_backfill")$n, nrow(b))
  DBI::dbDisconnect(con, shutdown = TRUE)
  # No old export (CI, the demo): an empty table
  none <- load_macrofactor_expenditure_backfill(macrofactor_backfill_files(file.path(dir, "nothing")), current, db)
  expect_equal(nrow(none), 0)
})

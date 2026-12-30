source(testthat::test_path("..", "..", "R", "run_sql.R"))
sql_file <- function(...) testthat::test_path("..", "..", "sql", ...)

test_that("render_sql fills placeholders as quoted literals and refuses typos", {
  expect_equal(render_sql("SELECT {{dir}} || '/x.csv'", list(dir = "a b/it's")),
               "SELECT 'a b/it''s' || '/x.csv'")
  expect_error(render_sql("SELECT {{dir}}", list()), "no value for \\{\\{dir\\}\\}")
  expect_error(render_sql("SELECT 1", list(dir = "x")), "not used in the SQL: dir")
})

test_that("fitbit calories: per-minute rows summed per day, zone files left out", {
  dir <- file.path(withr::local_tempdir(), "Physical Activity's data")
  dir.create(dir)
  writeLines(c("timestamp,calories,data source",
               "2030-01-01T00:01:00Z,1.5,Fitbit App",
               "2030-01-01T23:59:00Z,2.5,Fitbit App",       # stays on its own date
               "2030-01-02T08:00:00Z,3,Fitbit App"),
             file.path(dir, "calories_2030-01-01.csv"))
  writeLines(c("timestamp,calories,data source", "2030-02-01T10:00:00Z,4,Fitbit App"),
             file.path(dir, "calories_2030-02-01.csv"))
  writeLines(c("timestamp,heart rate zone type,kcal,data source",
               "2030-01-01T00:01:00Z,LIGHT,100,Fitbit App"),
             file.path(dir, "calories_in_heart_rate_zone_2030-01-01.csv"))
  db <- file.path(withr::local_tempdir(), "t.duckdb")

  out <- run_sql(sql_file("staging", "fitbit_calories_daily.sql"),
                 params = list(fitbit_activity_dir = dir), read_back = "fitbit_calories_daily", db_path = db)
  expect_equal(as.Date(out$date), as.Date(c("2030-01-01", "2030-01-02", "2030-02-01")))
  expect_equal(out$calories, c(4, 3, 4))
  expect_equal(names(out), c("date", "calories"))
})

test_that("prepare_build_db clears stale staging on clean builds and stops when an incremental build has none", {
  dir <- withr::local_tempdir()
  build_db <- file.path(dir, "db", "health.db.staging")
  pub_db <- file.path(dir, "db", "health.db")
  store <- file.path(dir, "_targets")
  dir.create(dirname(build_db), recursive = TRUE)

  # Clean build (no _targets/meta/meta): stale staging DB and WAL are removed
  writeLines("stale", build_db)
  writeLines("wal", paste0(build_db, ".wal"))
  prepare_build_db(build_db, pub_db, store = store)
  expect_false(file.exists(build_db))
  expect_false(file.exists(paste0(build_db, ".wal")))

  # Incremental build (meta exists) with missing staging: stops, also when
  # there is a published DB, which may be older than what targets has recorded
  dir.create(file.path(store, "meta"), recursive = TRUE)
  writeLines("meta", file.path(store, "meta", "meta"))
  expect_error(prepare_build_db(build_db, pub_db, store = store), "just build-clean")
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), pub_db)
  DBI::dbWriteTable(con, "t", data.frame(x = 1L))
  DBI::dbDisconnect(con, shutdown = TRUE)
  published <- tools::md5sum(pub_db)
  expect_error(prepare_build_db(build_db, pub_db, store = store), "just build-clean")
  expect_false(file.exists(build_db))
  expect_identical(tools::md5sum(pub_db), published)

  # Existing staging DB is preserved untouched on subsequent incremental runs
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), build_db)
  DBI::dbWriteTable(con, "t", data.frame(x = 2L), overwrite = TRUE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  prepare_build_db(build_db, pub_db, store = store)
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), build_db, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_equal(DBI::dbReadTable(con, "t")$x, 2L)
})

test_that("publish_duckdb checkpoints, swaps atomically, and leaves no temp or WAL files", {
  dir <- withr::local_tempdir()
  staging <- file.path(dir, "health.db.staging")
  target <- file.path(dir, "health.db")

  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), target)
  DBI::dbWriteTable(con, "v", data.frame(val = "old"))
  DBI::dbDisconnect(con, shutdown = TRUE)

  # Missing staging stops without touching the published DB
  expect_error(publish_duckdb(staging, target), "missing staging database")
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), target, read_only = TRUE)
  expect_equal(DBI::dbReadTable(con, "v")$val, "old")
  DBI::dbDisconnect(con, shutdown = TRUE)

  # Write new data to staging, simulate stale WAL beside target, then publish
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), staging)
  DBI::dbWriteTable(con, "v", data.frame(val = "new"))
  DBI::dbDisconnect(con, shutdown = TRUE)
  writeLines("stale-wal", paste0(target, ".wal"))

  publish_duckdb(staging, target)
  expect_true(file.exists(staging))
  expect_true(file.exists(target))
  expect_false(file.exists(paste0(target, ".wal")))
  expect_length(list.files(dir, pattern = "\\.tmp\\."), 0)

  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), target, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_equal(DBI::dbReadTable(con, "v")$val, "new")
})

# The tar_target() calls of _targets.R by name, unevaluated
pipeline_targets <- function() {
  exprs <- parse(testthat::test_path("..", "..", "_targets.R"))
  calls <- as.list(exprs[[length(exprs)]])[-1]
  stats::setNames(calls, vapply(calls, \(e) as.character(e[[2]]), character(1)))
}

# The targets that `name` waits for, directly or through others
target_ancestors <- function(targets, name) {
  deps <- lapply(targets, \(e) intersect(all.vars(e[[3]]), names(targets)))
  seen <- character()
  queue <- deps[[name]]
  while (length(queue) > 0) {
    seen <- c(seen, queue[1])
    queue <- setdiff(c(queue[-1], deps[[queue[1]]]), seen)
  }
  seen
}

test_that("_targets.R writes only to build_db_path; every DB writer comes before view_checks, and that before publish_db", {
  targets <- pipeline_targets()
  cmds <- vapply(targets, \(e) paste(deparse(e[[3]]), collapse = "\n"), character(1))
  expect_identical(names(targets)[grepl('"db/health\\.db"', cmds)], character())

  writers <- setdiff(names(targets)[grepl("build_db_path", cmds)], c("view_checks", "publish_db"))
  expect_gt(length(writers), 0)
  expect_identical(setdiff(writers, target_ancestors(targets, "view_checks")), character())
  expect_true("view_checks" %in% target_ancestors(targets, "publish_db"))
})

test_that("fingerprint_duckdb follows the content, a leftover WAL included, and stops on a missing file", {
  db <- file.path(withr::local_tempdir(), "t.duckdb")
  expect_error(fingerprint_duckdb(db), "missing database")
  expect_false(file.exists(db))   # not created by looking

  run <- function(...) {
    con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), db)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    for (sql in c(...)) DBI::dbExecute(con, sql)
  }
  run("CREATE TABLE t AS SELECT 1 AS x")
  before <- fingerprint_duckdb(db)
  expect_identical(fingerprint_duckdb(db), before)

  # A change that is only in the WAL (a writer that was killed)
  run("PRAGMA disable_checkpoint_on_shutdown", "INSERT INTO t VALUES (2)")
  expect_true(file.exists(paste0(db, ".wal")))
  after <- fingerprint_duckdb(db)
  expect_false(identical(after, before))
  expect_false(file.exists(paste0(db, ".wal")))
  expect_identical(fingerprint_duckdb(db), after)
})

# view_checks and publish_db as _targets.R defines them, in a small project of
# their own. Every target they name is a stub; three of them write a table and
# return TRUE whatever they wrote, as most writers do. targets then sees no
# change in their value, which once left the published database a day behind.
test_that("every build that changes the staging file is checked and published; a no-op build publishes nothing", {
  targets <- pipeline_targets()
  real <- targets[c("view_checks", "publish_db")]
  stubs <- setdiff(intersect(unlist(lapply(real, \(e) all.vars(e[[3]]))), names(targets)), names(real))
  writers <- c("home_week_table", "quest_tables", "analytics_tables")
  expect_true(all(writers %in% stubs))
  stubs <- setdiff(stubs, writers)

  dir <- withr::local_tempdir()
  root <- normalizePath(testthat::test_path("..", ".."))
  writeLines(c(
    "library(targets)",
    "suppressPackageStartupMessages(library(dplyr))",
    sprintf("source('%s')", file.path(root, "R", c("run_sql.R", "consistency.R"))),
    'build_db_path <- "db/health.db.staging"',
    'publish_db_path <- "db/health.db"',
    'prepare_build_db(build_db_path, publish_db_path, store = tar_config_get("store"))',
    "write_day <- function(table, day) {",
    "  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), build_db_path)",
    "  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))",
    '  DBI::dbWriteTable(con, table, data.frame(metric = "invented", as_of = as.Date(day)), overwrite = TRUE)',
    "  invisible(TRUE)",
    "}",
    "list(",
    '  tar_target(week_day, readLines("week_day.txt"), cue = tar_cue(mode = "always")),',
    '  tar_target(board_day, readLines("board_day.txt"), cue = tar_cue(mode = "always")),',
    '  tar_target(analytics_day, readLines("analytics_day.txt"), cue = tar_cue(mode = "always")),',
    '  tar_target(home_week_table, write_day("home_week", week_day)),',
    '  tar_target(quest_tables, write_day("quest_board", board_day)),',
    '  tar_target(analytics_tables, write_day("analytics_daily", analytics_day)),',
    sprintf("  tar_target(%s, TRUE),", stubs),
    paste0(vapply(real, \(e) paste(deparse(e), collapse = "\n"), character(1)), c(",", "")),
    ")"
  ), file.path(dir, "_targets.R"))

  build <- function(week, board = week, analytics = "2030-01-01") {
    writeLines(week, file.path(dir, "week_day.txt"))
    writeLines(board, file.path(dir, "board_day.txt"))
    writeLines(analytics, file.path(dir, "analytics_day.txt"))
    withr::with_dir(dir, {
      suppressMessages(targets::tar_make(reporter = "silent"))
      p <- targets::tar_progress()
      stats::setNames(p$progress, p$name)
    })
  }
  published <- file.path(dir, "db", "health.db")
  published_day <- function(table = "home_week") {
    con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), published, read_only = TRUE)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    format(DBI::dbReadTable(con, table)$as_of)
  }
  state <- function() list(file.mtime(published), unname(tools::md5sum(published)))

  build("2030-01-01")
  expect_equal(published_day(), "2030-01-01")

  # A new day: only the tables change, not what their targets return
  p <- build("2030-01-02")
  expect_equal(p[["publish_db"]], "completed")
  expect_equal(published_day(), "2030-01-02")

  # The same day again: checked, not published (the app's cache is keyed on
  # the file's time)
  before <- state()
  p <- build("2030-01-02")
  expect_equal(p[["view_checks"]], "completed")
  expect_equal(p[["publish_db"]], "skipped")
  expect_identical(state(), before)

  # Two views disagree: the build stops and the published file stays
  expect_error(build("2030-01-03", board = "2030-01-02"), "The tabs disagree")
  expect_identical(state(), before)

  # Agreeing again: published
  build("2030-01-03")
  expect_equal(published_day(), "2030-01-03")

  # A table no check reads: what the checks return stays the same too
  build("2030-01-03", analytics = "2030-01-02")
  expect_equal(published_day("analytics_daily"), "2030-01-02")

  # The staging file deleted after a failed build: a table written before the
  # failure is newer than the published one, and targets would skip it
  expect_error(build("2030-01-04", board = "2030-01-03", analytics = "2030-01-04"), "The tabs disagree")
  unlink(file.path(dir, "db", "health.db.staging"))
  before <- state()
  expect_error(build("2030-01-04", analytics = "2030-01-04"), "just build-clean")
  expect_identical(state(), before)

  # What just build-clean does: every table is written again
  unlink(file.path(dir, "_targets"), recursive = TRUE)
  build("2030-01-04", analytics = "2030-01-04")
  expect_equal(published_day("analytics_daily"), "2030-01-04")
})

test_that("optional_file_hash returns NA when absent and changes on edit", {
  source(testthat::test_path("..", "..", "R", "common.R"), local = TRUE)
  p <- file.path(withr::local_tempdir(), "opt.csv")
  expect_true(is.na(optional_file_hash(p)))
  writeLines("a", p)
  h1 <- optional_file_hash(p)
  expect_true(nzchar(h1) && !is.na(h1))
  writeLines("b", p)
  expect_false(identical(h1, optional_file_hash(p)))
})

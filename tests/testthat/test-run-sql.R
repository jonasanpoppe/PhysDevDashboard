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

test_that("prepare_build_db clears stale staging on clean builds and seeds it on incremental builds", {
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

  # Incremental build (meta exists) with missing staging: seeded from published DB
  dir.create(file.path(store, "meta"), recursive = TRUE)
  writeLines("meta", file.path(store, "meta", "meta"))
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), pub_db)
  DBI::dbWriteTable(con, "t", data.frame(x = 1L))
  DBI::dbDisconnect(con, shutdown = TRUE)
  prepare_build_db(build_db, pub_db, store = store)
  expect_true(file.exists(build_db))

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

test_that("_targets.R writes only to build_db_path and publishes after every DB writer", {
  tf <- testthat::test_path("..", "..", "_targets.R")
  exprs <- parse(tf)
  lst <- exprs[[length(exprs)]]
  names_all <- character()
  deps <- list()
  writers <- character()
  hardcoded <- character()
  for (i in 2:length(lst)) {
    e <- lst[[i]]
    nm <- as.character(e[[2]])
    cmd <- paste(deparse(e[[3]]), collapse = "\n")
    names_all <- c(names_all, nm)
    if (grepl('"db/health\\.db"', cmd)) hardcoded <- c(hardcoded, nm)
    if (grepl("build_db_path", cmd) && nm != "publish_db") writers <- c(writers, nm)
    deps[[nm]] <- all.vars(e[[3]])
  }
  expect_identical(hardcoded, character())
  expect_true("publish_db" %in% names_all)

  # Transitive ancestors of publish_db
  seen <- character()
  queue <- intersect(deps[["publish_db"]], names_all)
  while (length(queue) > 0) {
    cur <- queue[1]
    queue <- queue[-1]
    if (cur %in% seen) next
    seen <- c(seen, cur)
    queue <- c(queue, setdiff(intersect(deps[[cur]], names_all), seen))
  }
  missing <- setdiff(writers, seen)
  expect_identical(missing, character())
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

library(dplyr)

# The SQL layer: plain .sql files under sql/ (staging/, marts/), run by R
# through DuckDB. R only runs them; the transformation lives in the file, so
# it reads the same in any SQL client.
#
# A file may use {{name}} placeholders for landing paths, filled from
# `params` as quoted SQL strings (single quotes doubled), so a path with a
# space or a quote stays one literal. Unfilled or unused placeholders stop the
# run: a typo never reaches DuckDB as an empty path.
#
# run_sql() runs one file (several statements are fine) and returns the
# tables it lists in `read_back`, so targets downstream can use them.

render_sql <- function(sql, params = list()) {
  used <- unique(regmatches(sql, gregexpr("\\{\\{[a-z_]+\\}\\}", sql))[[1]])
  used <- gsub("[{}]", "", used)
  missing <- setdiff(used, names(params))
  if (length(missing) > 0) stop("run_sql: no value for {{", paste(missing, collapse = "}}, {{"), "}}")
  unused <- setdiff(names(params), used)
  if (length(unused) > 0) stop("run_sql: parameter not used in the SQL: ", paste(unused, collapse = ", "))
  for (name in used) {
    value <- paste0("'", gsub("'", "''", params[[name]], fixed = TRUE), "'")
    sql <- gsub(paste0("{{", name, "}}"), value, sql, fixed = TRUE)
  }
  sql
}

# DuckDB's json and icu extensions are not built into R's duckdb: they are
# downloaded on first use. shared_home keeps them in ~/.duckdb, so that
# happens once per machine (and once per CI run), not once per R session
# (~2.5 s and a network call every build).
run_sql <- function(path, params = list(), read_back = character(), db_path = "db/health.db") {
  sql <- render_sql(paste(readLines(path, warn = FALSE), collapse = "\n"), params)
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = TRUE), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, sql)
  out <- lapply(stats::setNames(read_back, read_back), \(t) tibble::as_tibble(DBI::dbReadTable(con, t)))
  for (t in read_back) message("✓ ", t, " written by ", basename(path), " (", nrow(out[[t]]), " rows)")
  if (length(read_back) == 1) invisible(out[[1]]) else invisible(out)
}

# The data checks (sql/checks/): the columns contract, then data_checks.sql.
# Structural problems stop the build inside the SQL; implausible values are
# listed in the table data_checks and raised here as one warning.
run_data_checks <- function(dir = "sql/checks", db_path = "db/health.db") {
  run_sql(file.path(dir, "expected_columns.sql"), db_path = db_path)
  checks <- run_sql(file.path(dir, "data_checks.sql"), read_back = "data_checks", db_path = db_path)
  warn <- checks[checks$severity == "warn", ]
  if (nrow(warn) > 0) {
    warning("data checks: ", nrow(warn), " implausible values kept (table data_checks), e.g. ",
            paste(head(paste0(warn$table_name, ".", warn$detail), 5), collapse = "; "), call. = FALSE)
  }
  invisible(checks)
}

# Atomic DuckDB publishing: the pipeline writes every table into a staging file
# (db/health.db.staging), runs view_checks against it, and, when its content
# changed, publishes onto db/health.db via a same-directory atomic rename so a
# running Shiny app never hits cross-process write locks or reads a
# half-rebuilt database.

# Prepare the staging database before targets executes:
# - Clean build (no targets metadata yet): drop any leftover staging file so
#   removed tables never linger as orphans.
# - Incremental build with no staging file (removed by hand, or a store from
#   before there was one): stop. targets would skip the tables it has on
#   record, and the published DB can't stand in for them: after a failed build
#   it holds older versions.
prepare_build_db <- function(build_path, publish_path, store = "_targets") {
  dir.create(dirname(build_path), recursive = TRUE, showWarnings = FALSE)
  if (identical(normalizePath(build_path, mustWork = FALSE),
                normalizePath(publish_path, mustWork = FALSE))) {
    return(invisible(build_path))
  }
  meta <- file.path(store, "meta", "meta")
  if (!file.exists(meta)) {
    for (p in c(build_path, paste0(build_path, ".wal"))) {
      if (file.exists(p)) unlink(p)
    }
  } else if (!file.exists(build_path)) {
    stop("prepare_build_db: ", store, " has records of an earlier build, but its database ", build_path,
         " is missing. Rebuild everything with `just build-clean`; ", publish_path,
         " stays as it is until that succeeds.", call. = FALSE)
  }
  invisible(build_path)
}

# Write everything into the database file itself: no sidecar .wal is needed
checkpoint_duckdb <- function(path) {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, "CHECKPOINT")
  invisible(path)
}

# The md5 of a database file, after a checkpoint (a change still in the WAL
# counts). view_checks returns it: most writers return TRUE whatever they
# wrote, so targets can't tell from them that the database changed. A table
# rewritten with the same rows may change it too: published once more, never
# once too few.
fingerprint_duckdb <- function(path) {
  # Connecting would create an empty database
  if (!file.exists(path)) stop("fingerprint_duckdb: missing database at ", path, call. = FALSE)
  checkpoint_duckdb(path)
  unname(tools::md5sum(path))
}

# Checkpoint the staging database so no sidecar .wal is needed, copy to a
# sibling temporary file on the same filesystem, and atomically rename onto `to`.
publish_duckdb <- function(from, to) {
  if (!file.exists(from)) stop("publish_duckdb: missing staging database at ", from, call. = FALSE)
  checkpoint_duckdb(from)
  if (identical(normalizePath(from, mustWork = FALSE),
                normalizePath(to, mustWork = FALSE))) {
    return(invisible(to))
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  tmp <- sprintf("%s.tmp.%d", to, Sys.getpid())
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  if (!file.copy(from, tmp, overwrite = TRUE)) {
    stop("publish_duckdb: failed to copy ", from, " to ", tmp, call. = FALSE)
  }
  if (!file.rename(tmp, to)) {
    stop("publish_duckdb: failed to rename ", tmp, " to ", to, call. = FALSE)
  }
  wal <- paste0(to, ".wal")
  if (file.exists(wal)) unlink(wal)
  message("✓ published ", to, " (", round(file.size(to) / 1e6, 1), " MB)")
  invisible(to)
}

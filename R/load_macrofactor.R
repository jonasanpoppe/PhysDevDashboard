library(readxl)
library(duckdb)
library(dplyr)
library(tidyr)
library(purrr)
library(janitor)
library(stringr)

load_macrofactor <- function(
    path = find_macrofactor_exports()$summary,
    db_path = "db/health.db"
) {

  con <- dbConnect(duckdb(), db_path)
  on.exit(dbDisconnect(con, shutdown = TRUE))

  # ── Daily tables ────────────────────────────────────────────────────────────
  daily_sheets <- c(
    "Calories & Macros",
    "Micronutrients",
    "Scale Weight",
    "Body Metrics",
    "Weight Trend",
    "Expenditure",
    "Steps"
  )

  daily_df <- daily_sheets %>%
    map(function(sheet) {
      read_excel(path, sheet = sheet) %>%
        clean_names() %>%
        mutate(date = as.Date(date))
    }) %>%
    reduce(full_join, by = "date") |>
    arrange(date)

  dbWriteTable(con, "macrofactor_daily", daily_df, overwrite = TRUE)
  message("✓ macrofactor_daily written (", nrow(daily_df), " rows)")

  # ── Exercise tables ──────────────────────────────────────────────────────────
  exercise_sheets <- c(
    "Muscle Groups - Sets",
    "Muscle Groups - Volume",
    "Exercises - 1-RM",
    "Exercises - 3-RM",
    "Exercises - 10-RM",
    "Exercises - Total Volume",
    "Exercises - Best Set Volume",
    "Exercises - Heaviest Weight",
    "Exercises - Total Reps",
    "Exercises - Best Set Reps",
    "Exercises - Total Sets"
  )

  exercise_df <- exercise_sheets |>
    map(function(sheet) {
      metric_name <- sheet |>
        str_remove("^(Exercises|Muscle Groups) - ") |>
        make_clean_names()

      read_excel(path, sheet = sheet) |>
        clean_names() |>
        mutate(date = as.Date(date)) |>
        pivot_longer(
          cols      = -date,
          names_to  = "exercise",
          values_to = metric_name
        )
    }) |>
    reduce(full_join, by = c("date", "exercise")) |>
    arrange(date, exercise)

  dbWriteTable(con, "macrofactor_exercise", exercise_df, overwrite = TRUE)
  message("✓ macrofactor_exercise written (", nrow(exercise_df), " rows)")

  invisible(list(
    daily    = daily_df,
    exercise = exercise_df
  ))
}

# MacroFactor's expenditure from before its reset (a one-off backfill).
# The reset restarted the expenditure model: the current exports hold its
# estimates only from the reset on, while intake and weight keep their full
# history. A summary export from before the reset, kept frozen in
# data/landing/backfill/ (docs/sources.md), holds the old estimates.
# Expenditure is a model output, so they are kept as such, with the date of
# the export they come from: their own series ("before reset" in Analytics),
# never spliced into the current one. Only days before the current
# estimates start are kept; with several old exports, the newest covering a
# day wins. No old export (CI, the demo): an empty table.
#   paths    the old summary exports (macrofactor_backfill_files())
#   current  macrofactor_daily (date, expenditure)
macrofactor_backfill_files <- function(dir = "data/landing/backfill") {
  ex <- macrofactor_exports(dir)
  ex$path[ex$type == "summary"]
}

load_macrofactor_expenditure_backfill <- function(paths, current, db_path = "db/health.db") {
  empty <- tibble::tibble(date = as.Date(character()), expenditure_kcal = numeric(), export_date = as.Date(character()))
  old <- purrr::map(paths, function(p) {
    read_excel(p, sheet = "Expenditure") %>%
      clean_names() %>%
      transmute(date = as.Date(date), expenditure_kcal = as.numeric(expenditure),
                export_date = as.Date(str_extract(basename(p), "\\d{8}"), "%Y%m%d"))
  }) %>%
    purrr::list_rbind()
  if (nrow(old) == 0) old <- empty
  starts <- suppressWarnings(min(as.Date(current$date[!is.na(current$expenditure)])))
  out <- old %>%
    filter(!is.na(expenditure_kcal), is.infinite(starts) | date < starts) %>%
    arrange(date, desc(export_date)) %>%
    distinct(date, .keep_all = TRUE)

  con <- dbConnect(duckdb(), db_path)
  on.exit(dbDisconnect(con, shutdown = TRUE))
  dbWriteTable(con, "macrofactor_expenditure_backfill", out, overwrite = TRUE)
  message("✓ macrofactor_expenditure_backfill written (", nrow(out), " rows)")
  out
}

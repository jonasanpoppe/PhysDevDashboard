library(readr)
library(dplyr)
library(janitor)
library(duckdb)

# MacroFactor food log: one row per logged food item, with macros and ~50
# micronutrient columns. Read from every export that holds one (food log
# CSVs, the "Food Log" sheet of quick exports) and merged per day, the
# newest export covering a day winning (macrofactor_merge_exports(), in
# R/find_macrofactor_exports.R). path: one file or several.
read_macrofactor_food_log <- function(path) {
  raw <- if (tolower(tools::file_ext(path)) == "xlsx") {
    readxl::read_excel(path, sheet = "Food Log", col_types = "text")
  } else {
    read_csv(path, col_types = cols(.default = col_character()), show_col_types = FALSE)
  }
  type_convert(raw, col_types = cols(
    Date           = col_date(),
    Time           = col_character(),
    `Food Name`    = col_character(),
    `Serving Size` = col_character(),
    .default       = col_double()
  )) |>
    clean_names() |>
    # Times look like "9:00 AM". readr parses %p in English whatever the
    # system locale, unlike strptime(). The quick export writes midnight as
    # "00:00 AM" (the CSV: "12:00 AM").
    mutate(time = parse_time(sub("^00:", "12:", time), format = "%I:%M %p"))
}

load_macrofactor_food_log <- function(
    path,
    db_path = "db/health.db"
) {

  con <- DBI::dbConnect(duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  stamps <- stringr::str_extract(basename(path), "\\d{14}")
  food_df <- macrofactor_merge_exports(lapply(path, read_macrofactor_food_log), stamps) |>
    arrange(date, time)

  DBI::dbWriteTable(con, "macrofactor_food_log", food_df, overwrite = TRUE)
  message("✓ macrofactor_food_log written (", nrow(food_df), " rows, ", length(path), " export",
          if (length(path) == 1) "" else "s", ", ", min(food_df$date), " to ", max(food_df$date), ")")

  invisible(food_df)
}

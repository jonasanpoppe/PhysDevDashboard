library(stringr)
library(purrr)

# MacroFactor gives every export the same name pattern,
# MacroFactor-<YYYYMMDDhhmmss>.<ext>, whatever it contains. The kinds:
#   summary     .xlsx  daily totals, weight, expenditure, exercise summaries
#                      (sheet "Calories & Macros"); always the full history
#   quick       .xlsx  the "Quick Export": a food log and a workout log for
#                      a chosen range (sheets "Food Log", "Workout Log")
#   food_log    .csv   one row per logged food item
#   workout_log .csv   one row per logged set
# The CSVs are told apart by their header line, the workbooks by their sheets.
#
# A food or workout log can cover any range, so each is loaded from all its
# exports (CSVs and quick exports), merged by macrofactor_merge_exports():
# a partial export adds to the history, it never replaces it.

macrofactor_export_type <- function(path) {
  if (tolower(tools::file_ext(path)) == "xlsx") {
    sheets <- readxl::excel_sheets(path)
    if ("Calories & Macros" %in% sheets) return("summary")
    if (all(c("Food Log", "Workout Log") %in% sheets)) return("quick")
    return("unknown")
  }

  # Only the header is needed. Matching on column names rather than on the
  # first column also sidesteps the mangled BOM at the start of the workout
  # export (see load_macrofactor_workouts()).
  header <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")

  has <- function(col) str_detect(header, fixed(col))

  if (has("Food Name") && has("Serving Size")) {
    "food_log"
  } else if (has("Exercise") && has("Set Type") && has("Reps")) {
    "workout_log"
  } else {
    "unknown"
  }
}

# Every export in `dir`: path, stamp (from the file name) and type.
macrofactor_exports <- function(dir = "data/landing/macrofactor") {
  files <- list.files(dir, pattern = "MacroFactor-\\d{14}\\.(csv|xlsx)$", full.names = TRUE)
  tibble::tibble(path = files, stamp = str_extract(basename(files), "\\d{14}"),
                 type = map_chr(files, macrofactor_export_type))
}

# The files a log is read from, oldest first: its CSVs and the quick exports
# (which hold both logs). kind: "food_log" or "workout_log".
macrofactor_log_files <- function(dir = "data/landing/macrofactor", kind) {
  ex <- macrofactor_exports(dir)
  ex <- ex[ex$type %in% c(kind, "quick"), ]
  if (nrow(ex) == 0) stop("No MacroFactor ", kind, " export found in: ", dir)
  ex$path[order(ex$stamp)]
}

# Merges one log read from several exports. parts: one data frame per
# export, each with a date column, in the order of `stamps` (the exports'
# name stamps). An export covers the days from its first to its last row;
# each day comes from the newest export covering it, all its rows for that
# day (none, if the day was emptied there). So a partial export adds to the
# history, and an edit in a newer export replaces the older rows of that day.
macrofactor_merge_exports <- function(parts, stamps) {
  stopifnot(length(parts) == length(stamps))
  keep <- !vapply(parts, \(p) is.null(p) || nrow(p) == 0, logical(1))
  parts <- parts[keep]; stamps <- as.numeric(stamps[keep])
  if (length(parts) == 0) stop("MacroFactor log: every export is empty")
  spans <- tibble::tibble(i = seq_along(parts), stamp = stamps,
                          from = do.call(c, lapply(parts, \(p) min(p$date, na.rm = TRUE))),
                          to = do.call(c, lapply(parts, \(p) max(p$date, na.rm = TRUE))))
  days <- sort(unique(do.call(c, lapply(parts, \(p) p$date))))
  winner <- vapply(seq_along(days), function(k) {
    cover <- spans[spans$from <= days[k] & spans$to >= days[k], ]
    cover$i[which.max(cover$stamp)]
  }, integer(1))
  dplyr::bind_rows(lapply(seq_along(parts), function(i) {
    parts[[i]][parts[[i]]$date %in% days[winner == i], ]
  }))
}

# Returns a named list with the newest export of each type in `dir`:
# list(summary = ..., food_log = ..., workout_log = ...). Only the summary is
# read from its newest export alone (it always holds the full history); the
# logs come from macrofactor_log_files().
# "Newest" is taken from the timestamp in the file name, not the file's
# modification time, so copying or restoring files does not change the result.
find_macrofactor_exports <- function(
    dir = "data/landing/macrofactor",
    types = c("summary", "food_log", "workout_log")
) {
  exports <- macrofactor_exports(dir)
  if (nrow(exports) == 0) {
    stop("No MacroFactor exports found in: ", dir)
  }

  unknown <- exports$path[exports$type == "unknown"]
  if (length(unknown) > 0) {
    warning(
      "Ignoring MacroFactor files of unrecognised type: ",
      paste(basename(unknown), collapse = ", ")
    )
  }

  newest <- types |>
    set_names() |>
    map(function(t) {
      of_type <- exports[exports$type == t, ]
      if (nrow(of_type) == 0) {
        stop("No MacroFactor ", t, " export found in: ", dir)
      }
      of_type$path[which.max(as.numeric(of_type$stamp))]
    })

  newest
}

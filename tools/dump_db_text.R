# The text inside a DuckDB file, for the leak guard (tools/check_leaks.py),
# which looks for private words, identifiers and real Strava ids in it.
#
# Writes every table and column name and every distinct text value (and
# integer id), one per line, then tab-separated records:
#   #mindate    table  column  the column's earliest date
#   #coord      lat    lon     (rounded to 0.01 degrees, for column pairs named lat / lon or lng)
#   #demo_start DEMO$start, the demo's first day (demo/make_demo_landing.R)
#
# Usage: Rscript tools/dump_db_text.R <database> <output file>

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("usage: Rscript tools/dump_db_text.R <database> <output file>")

con <- DBI::dbConnect(duckdb::duckdb(), args[[1]], read_only = TRUE)
out <- file(args[[2]], open = "w", encoding = "UTF-8")
on.exit({
  close(out)
  DBI::dbDisconnect(con, shutdown = TRUE)
})

cols <- DBI::dbGetQuery(con, "
  SELECT table_name, column_name, data_type
  FROM information_schema.columns
  WHERE table_schema = 'main'
  ORDER BY table_name, ordinal_position")
q <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))

writeLines(unique(c(cols$table_name, cols$column_name)), out)

numeric_type <- "^(BOOLEAN|U?TINYINT|U?SMALLINT|U?INTEGER|U?BIGINT|U?HUGEINT|FLOAT|DOUBLE|REAL|DECIMAL|INTERVAL|TIME)"
for (i in seq_len(nrow(cols))) {
  tb <- q(cols$table_name[i])
  cl <- q(cols$column_name[i])
  type <- cols$data_type[i]
  if (grepl("^(DATE|TIMESTAMP)", type)) {
    first <- DBI::dbGetQuery(con, sprintf("SELECT CAST(MIN(%s) AS VARCHAR) AS d FROM %s", cl, tb))$d
    if (!is.na(first)) {
      writeLines(paste("#mindate", cols$table_name[i], cols$column_name[i], first, sep = "\t"), out)
    }
  } else if (!grepl(numeric_type, type) ||
             (grepl("INT", type) && grepl("(^|_)id$", cols$column_name[i], ignore.case = TRUE))) {
    values <- DBI::dbGetQuery(con, sprintf(
      "SELECT DISTINCT CAST(%s AS VARCHAR) AS v FROM %s WHERE %s IS NOT NULL", cl, tb, cl))$v
    writeLines(values, out)
  }
}

for (tb in unique(cols$table_name)) {
  this <- cols[cols$table_name == tb, ]
  real <- grepl("^(DOUBLE|FLOAT|REAL|DECIMAL)", this$data_type)
  lat <- sort(this$column_name[real & grepl("(^|_)lat(itude)?($|_)", this$column_name, ignore.case = TRUE)])
  lon <- sort(this$column_name[real & grepl("(^|_)(lon|lng)(gitude)?($|_)", this$column_name, ignore.case = TRUE)])
  for (k in seq_len(min(length(lat), length(lon)))) {
    p <- DBI::dbGetQuery(con, sprintf(
      "SELECT DISTINCT ROUND(%s, 2) AS a, ROUND(%s, 2) AS b FROM %s WHERE %s IS NOT NULL AND %s IS NOT NULL",
      q(lat[k]), q(lon[k]), q(tb), q(lat[k]), q(lon[k])))
    if (nrow(p) > 0) writeLines(paste("#coord", p$a, p$b, sep = "\t"), out)
  }
}

# The demo's first day, read from its builder so the date lives in one place
for (e in parse("demo/make_demo_landing.R")) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("DEMO"))) {
    writeLines(paste("#demo_start", format(eval(e[[3]], baseenv())$start), sep = "\t"), out)
  }
}

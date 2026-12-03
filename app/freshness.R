# How current a page's numbers are (Milestone 1.4: Readability): the data_freshness table
# (R/freshness.R, written by the build) judged on the day the page is
# viewed, by the one function source_freshness(). Home lists every source
# (oath_sources(), app/modules/oath.R); every other page carries a stamp
# for the sources it reads (page_sources, app/pages.R), with a warning
# when one of them is stale.

# The judged table, or NULL in an older database (no stamps)
page_freshness <- function(today = Sys.Date()) {
  if (!db_has_table("data_freshness")) return(NULL)
  source_freshness(query("SELECT * FROM data_freshness"), today)
}

# One source's line, marked when stale
freshness_line <- function(row) {
  span(class = paste(c("freshness-line", if (isTRUE(row$stale)) "freshness-stale"), collapse = " "),
       if (isTRUE(row$stale)) span(class = "freshness-icon", "⧗ "),
       freshness_text(row))
}

# The stamp above a page: its sources' lines, one after another
page_stamp <- function(page, fresh) {
  src <- page_sources[[page]]
  if (is.null(fresh) || is.null(src)) return(NULL)
  f <- fresh[match(src, fresh$source), ]
  f <- f[!is.na(f$source), ]
  if (!nrow(f)) return(NULL)
  div(class = paste(c("page-stamp", if (any(f$stale %in% TRUE)) "page-stamp-stale"), collapse = " "),
      role = if (any(f$stale %in% TRUE)) "status",
      lapply(seq_len(nrow(f)), \(i) freshness_line(f[i, ])))
}

# In the UI, before the page's module: page_stamp_ui("weight"). In the
# server: page_stamp_server("weight") (read once per session, as the pages'
# own queries are).
page_stamp_ui <- function(page) uiOutput(paste0("stamp_", page))
page_stamp_server <- function(page, output) {
  output[[paste0("stamp_", page)]] <- renderUI(page_stamp(page, page_freshness()))
}

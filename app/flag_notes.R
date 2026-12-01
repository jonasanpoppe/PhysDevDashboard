# What a flagged value on a page's figure means (Vitals, Weight): a folded
# list under the figure, one line per flag in view with its reason, and the
# way to Analytics > Data checks, where flags are reviewed. flags: from
# flags_in_view() (R/data_flags.R); labels: analytics_variables (variable,
# label). Nothing in view: nothing shown.
flag_notes <- function(flags, labels, max_items = 12) {
  if (is.null(flags) || nrow(flags) == 0) return(NULL)
  era_name <- c(fitbit = "Fitbit", garmin = "Garmin")
  lab <- labels$label[match(flags$variable, labels$variable)]
  lab <- ifelse(is.na(lab), flags$variable, lab)
  dev <- ifelse(flags$era %in% names(era_name), paste0(" · ", era_name[flags$era]), "")
  acc <- ifelse(flags$reviewed %in% TRUE,
                paste0(" (accepted as real", ifelse(is.na(flags$note) | flags$note == "", "", paste0(": ", flags$note)), ")"),
                "")
  shown <- seq_len(min(nrow(flags), max_items))
  items <- lapply(shown, \(i) tags$li(tags$strong(paste0(fmt_day(flags$date[i]), " · ", lab[i], dev[i]), .noWS = "outside"),
                                       paste0(": ", flags$rule[i], ". ", flags$detail[i], acc[i])))
  more <- nrow(flags) - length(shown)
  n_new <- sum(!(flags$reviewed %in% TRUE))
  tags$details(
    class = "small text-muted mt-1",
    tags$summary(sprintf("%d flagged value%s in view (%d new): ringed in the figure", nrow(flags),
                         if (nrow(flags) == 1) "" else "s", n_new)),
    tags$ul(class = "mb-1", items,
            if (more > 0) tags$li(sprintf("and %d more", more))),
    tags$p(class = "mb-0", "Each flag in its series, and accepting one as real: Analytics › Data checks.")
  )
}

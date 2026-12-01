library(dplyr)
library(ggplot2)

# Data checks in context (Analytics > Data checks; R/data_flags.R): one
# series over time, the band of normal values around it (the typical value
# of the days around each day, ± the flag threshold in robust SDs), and the
# flagged days marked: new ones filled, reviewed ones hollow. A second
# series can sit below it on the same date axis (never a dual axis), with a
# faint rule through both panels on every flagged day, so a day flagged in
# both, or a flag beside a change in the other, lines up. Needs
# R/theme_physdev.R.
#
# s: one series (date, value; with typical, low, high for a checked one: the
# band); flags: its rows of data_flags (date, value, reviewed). other,
# other_flags: the second series and its flags (optional; a series that is
# not checked has no band and no flags). labels: the panels' names (with
# their units). from, to: the window shown (dates; NULL = all). focus: a
# flag's date, marked by a stronger rule.

plot_data_check <- function(s, flags, ylab = NULL, from = NULL, to = NULL, focus = NULL,
                            other = NULL, other_flags = NULL, labels = NULL, pal = physdev) {
  prep <- function(d, panel) {
    d <- d %>% mutate(date = as.Date(date))
    for (col in c("typical", "low", "high")) if (!col %in% names(d)) d[[col]] <- NA_real_
    d %>% select(date, value, typical, low, high) %>% mutate(panel = panel)
  }
  prep_flags <- function(f, panel) {
    if (is.null(f) || nrow(f) == 0) {
      return(tibble(date = as.Date(character()), value = numeric(), reviewed = logical(), panel = character()))
    }
    f %>% mutate(date = as.Date(date), reviewed = reviewed %in% TRUE, panel = panel) %>%
      select(date, value, reviewed, panel)
  }
  two <- !is.null(other)
  names <- if (two) (labels %||% c("Checked", "Compared")) else (labels %||% "Series")[1]
  d <- prep(s, names[1])
  f <- prep_flags(flags, names[1])
  if (two) {
    d <- bind_rows(d, prep(other, names[2]))
    f <- bind_rows(f, prep_flags(other_flags, names[2]))
  }
  if (!is.null(from)) { d <- filter(d, date >= from); f <- filter(f, date >= from) }
  if (!is.null(to))   { d <- filter(d, date <= to);   f <- filter(f, date <= to) }
  d <- d %>% mutate(panel = factor(panel, levels = names)) %>% arrange(panel, date) %>%
    mutate(run = cumsum(c(TRUE, diff(date) > 7)), .by = panel)   # lines break at gaps over a week
  f <- f %>% mutate(panel = factor(panel, levels = names),
                    status = factor(if_else(reviewed, "Reviewed", "Flagged"), levels = c("Flagged", "Reviewed")))
  band <- d %>% filter(!is.na(low)) %>% mutate(brun = cumsum(c(TRUE, diff(date) > 1)), .by = panel)
  # One-sided (intake: only a low day is suspect): the line under which a
  # day is flagged, no band
  floor <- filter(band, is.na(high))
  band <- filter(band, !is.na(high))
  few <- n_distinct(d$date) <= 120   # a short window: every day as a point

  p <- ggplot(d, aes(date, value))
  # Every flagged day, through all panels (no panel column: drawn in each)
  if (two && nrow(f) > 0) {
    p <- p + geom_vline(data = distinct(f, date), aes(xintercept = date), colour = pal$fg_subtle, linewidth = 0.4)
  }
  if (!is.null(focus)) p <- p + geom_vline(xintercept = as.Date(focus), colour = pal$fg_muted, linewidth = 0.7)
  if (nrow(band) > 0) {
    p <- p +
      geom_ribbon(data = band, aes(ymin = low, ymax = high, group = brun), fill = pal$accent_light, alpha = 0.25)
  }
  if (nrow(floor) > 0) {
    p <- p + geom_line(data = floor, aes(y = low, group = brun), colour = pal$div_low, linewidth = 0.5,
                       linetype = "dotted")
  }
  typical <- bind_rows(band, floor)
  if (nrow(typical) > 0) {
    p <- p + geom_line(data = typical, aes(y = typical, group = interaction(panel, brun)), colour = pal$fg_muted,
                       linewidth = 0.5, linetype = "dashed")
  }
  p <- p + geom_line(aes(group = run), colour = pal$accent, linewidth = 0.5, alpha = 0.8)
  if (few) p <- p + geom_point(colour = pal$accent, size = 1.2)
  if (nrow(f) > 0) {
    p <- p +
      geom_point(data = f, aes(fill = status), shape = 21, colour = pal$div_low, size = 3.2, stroke = 1.1) +
      scale_fill_manual(values = c(Flagged = pal$div_low, Reviewed = NA), drop = TRUE, name = NULL,
                        na.value = NA)
  }
  p <- p +
    scale_x_date(date_labels = if (few) "%d %b" else "%b %Y") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
  if (two) {
    p + facet_wrap(~panel, ncol = 1, scales = "free_y") + labs(x = NULL, y = NULL) +
      theme(strip.text = element_text(hjust = 0, face = "bold"))
  } else {
    p + labs(x = NULL, y = ylab)
  }
}

# The same marks on the page that shows a variable (Vitals, Weight): a ring
# on each flagged day, filled in the flag colour while new, hollow once
# accepted as real, as on Data checks; outlined in ink, since a page's own
# points may share the flag colour (Garmin's on Vitals). f: date, value (in the figure's
# units), reviewed, and any facet columns the figure needs. Two layers, no
# fill scale, so a figure's own fill scale (device eras) stays its own.
geom_flag_marks <- function(f, pal = physdev, size = 2.8) {
  if (is.null(f) || nrow(f) == 0) return(list())
  f <- mutate(f, date = as.Date(date), reviewed = reviewed %in% TRUE)
  ring <- function(d, fill) {
    geom_point(data = d, aes(x = date, y = value), inherit.aes = FALSE, shape = 21, colour = pal$fg,
               fill = fill, size = size, stroke = 0.9)
  }
  list(ring(filter(f, !reviewed), pal$div_low), ring(filter(f, reviewed), NA))
}

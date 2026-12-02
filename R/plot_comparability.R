library(dplyr)
library(ggplot2)

# Comparability as a timeline (Analytics › Comparability; R/comparability.R):
# every series that crosses a switch, a row each, grouped by page; each era
# (device, sensor, exercise or model run) a bar over its span, coloured by
# the series' status, its name at the bar's start; a tick where a later era
# begins. Gaps between bars are time without data. An era that runs beside
# another (a chest strap while the watch records too) is a thin bar on top,
# its name below the row. Needs R/theme_physdev.R.
#
# tab: comparability (variable, label, group, status); spans:
# comparability_eras (variable, what, first, last).

comparability_colours <- function(pal = physdev) {
  c("homogenised" = pal$accent, "comparable as measured" = pal$cat[[3]], "not comparable" = pal$div_low)
}

plot_comparability_timeline <- function(tab, spans, pal = physdev) {
  if (is.null(tab) || !nrow(tab) || is.null(spans) || !nrow(spans)) return(NULL)
  rows <- tab %>% distinct(variable, label, group, status)
  d <- spans %>%
    mutate(first = as.Date(first), last = as.Date(last)) %>%
    inner_join(rows, by = "variable") %>%
    mutate(label = factor(label, levels = rev(unique(tab$label))),
           group = factor(group, levels = unique(tab$group)),
           status = factor(status, levels = names(comparability_colours(pal = pal))))
  d <- d %>% arrange(variable, first) %>%
    mutate(beside = first <= lag(cummax(as.numeric(last)), default = -Inf), .by = variable)
  switches <- d %>% filter(row_number() > 1, .by = variable)
  # A name near the right edge ends at its bar's end instead of starting there
  edge <- max(d$last) - 0.12 * as.numeric(diff(range(c(d$first, d$last))))
  d <- d %>% mutate(lx = if_else(first > edge, last, first), hj = if_else(first > edge, 1, 0))
  text <- function(rows, dy) {
    geom_text(data = rows, aes(x = lx, y = label, label = what, hjust = hj), nudge_y = dy, size = 2.7,
              colour = pal$fg_muted, family = physdev_font())
  }
  ggplot(d) +
    geom_segment(data = filter(d, !beside), aes(x = first, xend = last, y = label, yend = label, colour = status),
                 linewidth = 4.5, lineend = "butt", alpha = 0.85) +
    geom_segment(data = filter(d, beside), aes(x = first, xend = last, y = label, yend = label),
                 linewidth = 1.6, lineend = "butt", colour = pal$fg) +
    geom_point(data = switches, aes(x = first, y = label), shape = 124, size = 6, colour = pal$fg) +
    text(filter(d, !beside), 0.38) + text(filter(d, beside), -0.38) +
    scale_colour_manual(values = comparability_colours(pal = pal), name = NULL, drop = FALSE) +
    scale_x_date(date_labels = "%Y", expand = expansion(mult = c(0.01, 0.03))) +
    facet_grid(group ~ ., scales = "free_y", space = "free_y") +
    labs(x = NULL, y = NULL) +
    theme_physdev(grid = "x", pal = pal) +
    theme(legend.position = "top", legend.justification = "left",
          strip.text.y = element_text(angle = 0, face = "bold", hjust = 0, vjust = 0.5),
          panel.spacing.y = grid::unit(0.6, "lines"))
}

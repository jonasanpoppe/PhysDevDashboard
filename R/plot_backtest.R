library(dplyr)
library(ggplot2)

# The forecasts' track record as figures (Analytics › Track record;
# R/backtest.R). Needs R/theme_physdev.R.
#
#   plot_track_record_grid()  every forecast against every horizon at once:
#                             a tile per pair, coloured by skill against the
#                             naive forecast (bronze worse, blue better),
#                             its status and coverage written in it
#   plot_backtest_series()    one forecast at one horizon over time: what
#                             was measured, and from each origin an arrow to
#                             what the forecast said, with its band, the
#                             outcome marked, and the target

# tr: forecast_track_record. Skill is capped at ±100% for the colour (a
# forecast four times worse than naive is as red as twice).
plot_track_record_grid <- function(tr, pal = physdev) {
  if (is.null(tr) || !nrow(tr)) return(NULL)
  rows <- tr %>% distinct(forecast, series) %>%
    mutate(label = case_when(forecast == "weight" ~ "Weight", series == "all lifts" ~ "All lifts", TRUE ~ series),
           order = case_when(forecast == "weight" ~ 3, series == "all lifts" ~ 2, TRUE ~ 1)) %>%
    arrange(order, series)
  d <- tr %>%
    left_join(rows, by = c("forecast", "series")) %>%
    mutate(label = factor(label, levels = rev(unique(rows$label))),
           horizon = factor(sprintf("%d weeks", as.integer(horizon_weeks)),
                            levels = sprintf("%d weeks", sort(unique(as.integer(horizon_weeks))))),
           fill = if_else(status == "too few checks", NA_real_, pmax(pmin(skill, 1), -1)),
           text = sprintf("%s\n%s · %d of %d inside", status,
                          if_else(is.na(skill), "–", sprintf("%+d%%", round(100 * skill))),
                          as.integer(round(n * coverage)), n))
  ggplot(d, aes(horizon, label)) +
    geom_tile(aes(fill = fill), colour = pal$bg, linewidth = 1.5) +
    geom_text(aes(label = text), size = 3.1, lineheight = 0.95, colour = pal$fg,
              family = physdev_font()) +
    scale_fill_gradient2(low = pal$div_low, mid = pal$bg_card, high = pal$div_high, midpoint = 0,
                         limits = c(-1, 1), na.value = pal$bg_card, labels = \(x) sprintf("%+d%%", round(100 * x)),
                         name = "Skill against the naive forecast") +
    scale_x_discrete(position = "top") +
    labs(x = "Ahead", y = NULL) +
    theme_physdev(grid = "none", pal = pal) +
    guides(fill = guide_colourbar(title.position = "top")) +
    theme(legend.position = "bottom", legend.justification = "left", legend.key.width = grid::unit(2.5, "cm"),
          axis.text.y = element_text(face = "bold", hjust = 1))
}

# bt: the rows of forecast_backtest for one forecast, series and horizon;
# measured: what was measured (date, value; a lift's session bests or the
# trend weight); target: the target (e1RM or kg; NA for none); ylab: its
# axis title. From each origin: a thin line from the value carried forward
# to the prediction, the band as a bar at the horizon date, the prediction a
# point, filled when the outcome fell inside the band and hollow when not.
plot_backtest_series <- function(bt, measured, target = NA_real_, ylab = NULL, target_label = NULL, pal = physdev) {
  measured <- measured %>% mutate(date = as.Date(date)) %>% arrange(date) %>%
    mutate(run = cumsum(c(TRUE, diff(date) > 60)))               # a long break breaks the line
  bt <- bt %>% mutate(origin = as.Date(origin), date = as.Date(date),
                      outcome = factor(if_else(inside, "Outcome inside the band", "Outcome outside the band"),
                                       levels = c("Outcome inside the band", "Outcome outside the band")))
  from <- min(c(bt$origin, measured$date)) - 30
  measured <- filter(measured, date >= from)
  p <- ggplot() +
    geom_line(data = measured, aes(date, value, group = run), colour = pal$fg_muted, linewidth = 0.4) +
    geom_point(data = measured, aes(date, value), colour = pal$fg_muted, size = 0.9)
  if (!is.na(target)) {
    p <- p + geom_hline(yintercept = target, colour = pal$accent_dark, linetype = "13", linewidth = 0.8) +
      annotate("text", x = from, y = target, label = target_label %||% sprintf("target %g kg", target),
               hjust = 0, vjust = -0.5, size = 3.2, colour = pal$accent_dark, family = physdev_font())
  }
  p +
    geom_segment(data = bt, aes(x = origin, xend = date, y = naive, yend = predicted),
                 colour = pal$accent_light, linewidth = 0.4) +
    geom_linerange(data = bt, aes(x = date, ymin = low, ymax = high), colour = pal$accent, linewidth = 0.9,
                   alpha = 0.45) +
    geom_point(data = bt, aes(date, predicted, fill = outcome), shape = 21, colour = pal$accent, size = 2.2,
               stroke = 0.9) +
    geom_point(data = bt, aes(date, actual), shape = 4, colour = pal$fg, size = 1.6, stroke = 0.8) +
    scale_fill_manual(values = c("Outcome inside the band" = pal$accent, "Outcome outside the band" = pal$bg),
                      name = NULL, drop = FALSE) +
    scale_x_date(date_labels = "%b %Y") +
    labs(x = NULL, y = ylab) +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

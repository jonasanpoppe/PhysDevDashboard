library(dplyr)
library(ggplot2)

# Fitness: charts on one shared date axis, each with its own y-axis (never a
# dual axis):
#   plot_fitness_seasons  watts at the reference heart rate, per season: a
#                         box over its weeks (a dot per week: the median of
#                         its ascents at the reference), beside the model's
#                         estimate with its interval
#   plot_fitness_load     6-week riding and running hours per week
# (Weight has its own tab: R/plot_weight.R.)
# Needs R/theme_physdev.R.

fitness_x_scale <- function(xlim) {
  scale_x_date(limits = xlim, date_labels = "%b %Y", expand = expansion(mult = 0.01))
}

# seasons: fitness_seasons; weeks: fitness_weeks (season, week, n,
# watts_at_ref). Seasons side by side: the box and the week dots at x, the
# model's estimate and its interval just right of the box.
plot_fitness_seasons <- function(seasons, weeks, ref_hr_bpm, pal = physdev) {
  lv <- as.character(sort(unique(c(seasons$season, weeks$season))))
  w <- weeks %>% mutate(x = match(as.character(season), lv))
  s <- seasons %>%
    mutate(x = match(as.character(season), lv),
           label = sprintf("model %.0f W\n(%.0f–%.0f)", watts_ref, ci_low, ci_high))
  ggplot() +
    geom_boxplot(data = w, aes(x = x, y = watts_at_ref, group = x), width = 0.45, outlier.shape = NA,
                 colour = pal$fg_muted, fill = pal$bg_card) +
    geom_point(data = w, aes(x = x, y = watts_at_ref, size = n), colour = pal$accent, alpha = 0.55,
               position = position_jitter(width = 0.12, height = 0, seed = 1)) +
    geom_errorbar(data = s, aes(x = x + 0.36, ymin = ci_low, ymax = ci_high), width = 0.06,
                  colour = pal$fg, linewidth = 0.6) +
    geom_point(data = s, aes(x = x + 0.36, y = watts_ref), shape = 23, size = 2.8, fill = pal$fg, colour = pal$fg) +
    geom_text(data = s, aes(x = x + 0.45, y = watts_ref, label = label), hjust = 0, size = 2.9,
              lineheight = 0.9, colour = pal$fg_muted) +
    scale_size_area(max_size = 3.5, name = "Ascents in the week", breaks = function(l) unique(pmax(1, round(pretty(l, 3))))) +
    scale_x_continuous(breaks = seq_along(lv), labels = lv, expand = expansion(add = c(0.5, 0.8))) +
    labs(x = NULL, y = sprintf("Watts at %s bpm (a dot per week)", ref_hr_bpm)) +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

plot_fitness_load <- function(load, xlim, pal = physdev) {
  d <- load %>%
    mutate(date = as.Date(date)) %>%
    filter(date >= xlim[1], date <= xlim[2]) %>%
    select(date, Riding = ride_6w_hpw, Running = run_6w_hpw) %>%
    tidyr::pivot_longer(-date, names_to = "kind", values_to = "hpw")
  ggplot(d, aes(date, hpw, colour = kind)) +
    geom_line(linewidth = 0.7) +
    fitness_x_scale(xlim) +
    scale_colour_manual(values = c(Riding = pal$cat[[2]], Running = pal$cat[[3]]), name = NULL) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
    labs(x = NULL, y = "Hours per week (6-week mean)") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

# Shared date range: from a little before the first modelled season to the
# last day of data.
fitness_xlim <- function(seasons, load) {
  c(min(as.Date(seasons$first_date)) - 60, max(as.Date(load$date)))
}

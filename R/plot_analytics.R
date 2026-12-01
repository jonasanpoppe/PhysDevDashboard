library(dplyr)
library(ggplot2)

# Analytics charts. Needs R/theme_physdev.R and R/plot_engine.R (year colours).
#   plot_analytics_time     up to three series stacked on one date axis (never a
#                           dual axis), or z-scores overlaid in one panel
#   plot_analytics_scatter  X against Y (Y lagged), points coloured by year,
#                           with the chosen fit and its band (straight line,
#                           quadratic, log of X, or LOESS for the eye)
#   plot_analytics_matrix   Spearman's rho for all pairs, diverging around 0

analytics_axis_label <- function(s) {
  model <- if (s$kind == "model output") " (model)" else ""
  sprintf("%s%s, %s", s$series_label, model, s$unit)
}

# d: date, value, panel (up to three panels, stacked, never a dual axis).
# Lines break at gaps over a week; sparse series (e1RM, W/kg) are drawn as
# points. Optional columns:
#   trend  drawn thin and grey over the series (the trend a detrend removes)
#   edge   TRUE where a detrend's window was cut short: drawn lighter (the
#          trend line when one is shown, else the series)
#   source what recorded each value (analytics_daily): with source_colours,
#          a series that has one is drawn in the colour of its source, one
#          line (each stretch in the colour it starts with), legend above
# detrended: panels that get a zero line. overlay: all series in one panel,
# one colour each (for z-scores, which share a scale), ylab on the axis.
plot_analytics_time <- function(d, sparse = character(), detrended = character(),
                                overlay = FALSE, ylab = NULL, source_colours = NULL, pal = physdev) {
  if (!"trend" %in% names(d)) d$trend <- NA_real_
  if (!"edge" %in% names(d)) d$edge <- FALSE
  if (!"source" %in% names(d)) d$source <- NA_character_
  d <- d %>%
    mutate(panel = factor(panel, levels = unique(panel)), edge = edge %in% TRUE) %>%   # X on top, as given
    arrange(panel, date) %>%
    mutate(run = cumsum(c(TRUE, diff(date) > 7)), .by = panel)
  has_trend <- any(!is.na(d$trend))
  d$fade <- if (has_trend) FALSE else d$edge
  dense <- filter(d, !panel %in% sparse)
  alpha <- scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.35), guide = "none")
  p <- ggplot(d, aes(date, value))
  zero <- if (overlay) unique(d$panel) else intersect(detrended, unique(as.character(d$panel)))
  if (length(zero) > 0) {
    p <- p + geom_hline(data = tibble(panel = factor(zero, levels = levels(d$panel))),
                        aes(yintercept = 0), colour = pal$fg_muted, linewidth = 0.4)
  }
  if (overlay) {
    cols <- setNames(pal$cat[seq_along(levels(d$panel))], levels(d$panel))
    p <- p +
      geom_point(data = filter(d, panel %in% sparse), aes(colour = panel), size = 2) +
      geom_line(data = dense, aes(group = interaction(panel, run), colour = panel, alpha = fade),
                linewidth = 0.6) +
      scale_colour_manual(values = cols, name = NULL) +
      theme_physdev(grid = "y", pal = pal) +
      theme(legend.position = "top", legend.justification = "left")
  } else {
    # Panels whose series has a source are coloured by it
    # (a stretch without a source, e.g. a long break, in a neutral colour)
    by_source <- if (is.null(source_colours)) dense[0, ] else
      filter(dense, any(!is.na(source)), .by = panel) %>% mutate(source = coalesce(source, "none"))
    plain <- anti_join(dense, distinct(by_source, panel), by = "panel")
    p <- p +
      geom_point(data = filter(d, panel %in% sparse), colour = pal$accent, size = 2) +
      geom_line(data = plain, aes(group = run, alpha = fade), colour = pal$accent, linewidth = 0.7) +
      facet_wrap(~panel, ncol = 1, scales = "free_y") +
      theme_physdev(grid = "y", pal = pal) +
      theme(strip.text = element_text(hjust = 0, face = "bold"))
    if (nrow(by_source) > 0) {
      shown <- source_colours[names(source_colours) %in% by_source$source]
      p <- p +
        geom_path(data = by_source, aes(group = run, colour = source, alpha = fade), linewidth = 0.7) +
        scale_colour_manual(values = c(shown, none = pal$fg_subtle), breaks = names(shown),
                            labels = source_label(names(shown)), name = "Source") +
        guides(colour = guide_legend(override.aes = list(linewidth = 1.2))) +
        theme(legend.position = "top", legend.justification = "left")
    }
  }
  if (has_trend) {
    p <- p + geom_line(data = filter(d, !is.na(trend)), aes(y = trend, group = run, alpha = edge),
                       colour = pal$fg_muted, linewidth = 0.6)
  }
  p + alpha + scale_x_date(date_labels = "%b %Y") + labs(x = NULL, y = ylab)
}

# by_year: one fit per year, in the year's colour and without a band (for
# the eye: overlapping bands hide the points); a year needs 5 points.
plot_analytics_scatter <- function(pair, xlab, ylab, fit = "linear", by_year = FALSE, pal = physdev) {
  colours <- engine_year_colours(sort(unique(pair$year)), pal = pal)
  d <- pair %>% mutate(year = factor(year, levels = names(colours)))
  if (fit == "log") d <- filter(d, x > 0)
  method <- if (fit == "loess") "loess" else "lm"
  formula <- if (fit == "loess") y ~ x else analytics_fit_formula(fit)
  smooth <- if (by_year) {
    list(geom_smooth(data = filter(d, n() >= 5, .by = year), aes(colour = year, group = year),
                     method = method, formula = formula, se = FALSE, linewidth = 0.8),
         scale_colour_manual(values = colours, guide = "none"))
  } else if (fit == "loess") {
    geom_smooth(method = "loess", formula = y ~ x, span = 0.75, colour = pal$fg_muted,
                fill = pal$fg_subtle, alpha = 0.25, linewidth = 0.7)
  } else {
    geom_smooth(method = "lm", formula = formula, colour = pal$fg_muted,
                fill = pal$fg_subtle, alpha = 0.25, linewidth = 0.7)
  }
  ggplot(d, aes(x, y)) +
    smooth +
    geom_point(aes(fill = year), shape = 21, size = 2.6, colour = pal$bg, stroke = 0.4, alpha = 0.85) +
    scale_fill_manual(values = colours, name = NULL) +
    labs(x = xlab, y = ylab) +
    theme_physdev(grid = "both", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

# m: x, y, rho, n (series keys); labels: named vector key -> label.
plot_analytics_matrix <- function(m, labels, pal = physdev) {
  # Leave out series without a single pair (e.g. a sparse lift with few days)
  paired <- m %>% filter(x != y, !is.na(rho))
  lv <- names(labels)[names(labels) %in% unique(c(paired$x, paired$y))]
  m <- m %>% filter(x %in% lv, y %in% lv)
  d <- m %>% mutate(x = factor(x, levels = lv), y = factor(y, levels = rev(lv)),
                    text = ifelse(is.na(rho), "", sub("^(-?)0\\.", "\\1.", sprintf("%.1f", rho))))
  ggplot(d, aes(x, y, fill = rho)) +
    geom_tile(colour = pal$bg, linewidth = 0.6) +
    geom_text(aes(label = text), size = 2.4, colour = pal$fg) +
    scale_fill_gradient2(low = pal$div_high, mid = pal$bg_card, high = pal$div_low, midpoint = 0,
                         limits = c(-1, 1), breaks = c(-1, -0.5, 0, 0.5, 1), na.value = pal$bg,
                         name = "Spearman's rho",
                         guide = guide_colourbar(barwidth = grid::unit(14, "lines"), title.vjust = 0.8)) +
    scale_x_discrete(labels = labels, position = "top") +
    scale_y_discrete(labels = labels) +
    labs(x = "Y (lagged)", y = "X") +
    coord_equal() +
    theme_physdev(grid = "none", pal = pal) +
    theme(axis.text.x.top = element_text(angle = 45, hjust = 0, vjust = 0),
          legend.position = "bottom", panel.grid = element_blank(),
          plot.margin = margin(5, 80, 5, 5))
}

# The strongest pairs from a matrix, each pair once (at lag 0 the matrix is
# symmetric). Same-family pairs are already blank in the matrix.
analytics_top_pairs <- function(m, series, k = 12, lag = 0L) {
  m %>%
    filter(!is.na(rho)) %>%
    filter(lag > 0 | x < y) %>%
    arrange(desc(abs(rho))) %>%
    head(k)
}

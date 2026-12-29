library(dplyr)
library(ggplot2)

# Riding charts. Needs R/theme_physdev.R and R/plot_engine.R (year colours).
#   plot_rides_cumulative  km so far by day of year, a line per year, the
#                          target years' even pace dashed
#   plot_rides_monthly     km per month, years side by side
#   plot_rides_long        endurance over time: every ride's distance with
#                          the longest of each month, and the average speed
#                          of the long rides with each year's median
#   plot_rides_efficiency  long rides at the same heart rate: the speed at
#                          the reference against the distance and against
#                          the climbing, a straight-line fit per year
#   plot_decoupling        aerobic decoupling per long ride, in still air
#                          and with the wind, each season's median
#   plot_flat_speed        flat speed at the reference heart rate per ride
#   plot_wind_fraction     how the wind fraction is chosen
#   plot_decoupling_checks decoupling against temperature, warming, wet roads
#   plot_benchmark         attempts on the benchmark climb: estimated W/kg
#                          with its range, time and heart rate as labels
#   plot_plan_bands        hours per week in the plan's heart-rate bands
#   plot_year_plan_rides   every ride over the plan's blocks, with the long
#                          rides leading up to the goal ride
#   plot_year_plan_months  km a month beside the plan's guide

plot_rides_cumulative <- function(cumulative, targets, years = NULL, pal = physdev) {
  d <- cumulative
  if (!is.null(years)) d <- filter(d, year %in% years)
  colours <- engine_year_colours(sort(unique(cumulative$year)), pal = pal)
  d <- d %>% mutate(year = factor(year, levels = names(colours)))
  ends <- d %>% slice_max(doy, n = 1, by = year)
  # Even pace to the target, for target years that are shown
  shown_years <- as.integer(as.character(unique(d$year)))
  pace <- targets %>%
    filter(year %in% shown_years) %>%
    tidyr::crossing(doy = c(1, 365)) %>%
    mutate(km = target_km * (doy - 1) / 364, year = factor(year, levels = names(colours)))
  p <- ggplot(d, aes(doy, km_cum, colour = year)) +
    geom_step(linewidth = 0.8) +
    geom_text(data = ends, aes(label = sprintf("%s: %s km", year, format(round(km_cum), big.mark = ","))),
              hjust = -0.05, size = 3, show.legend = FALSE) +
    scale_colour_manual(values = colours, name = NULL, drop = TRUE) +
    scale_x_continuous(breaks = c(1, 91, 182, 274, 365), labels = c("Jan", "Apr", "Jul", "Oct", "Dec"),
                       limits = c(1, 420)) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.05))) +
    labs(x = NULL, y = "Km so far this year") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
  if (nrow(pace) > 0) {
    p <- p + geom_line(data = pace, aes(doy, km, group = year), colour = pal$accent,
                       linetype = "22", linewidth = 0.6, inherit.aes = FALSE) +
      geom_text(data = filter(pace, doy == 365), aes(doy, km, label = sprintf("%s target %s km", year, format(target_km, big.mark = ","))),
                inherit.aes = FALSE, hjust = -0.05, size = 3, colour = pal$accent)
  }
  p
}

plot_rides_monthly <- function(rides, years = NULL, pal = physdev) {
  colours <- engine_year_colours(sort(unique(rides$year)), pal = pal)
  d <- rides
  if (!is.null(years)) d <- filter(d, year %in% years)
  d <- d %>% summarise(.by = c(year, month), km = sum(km)) %>%
    mutate(year = factor(year, levels = names(colours)))
  ggplot(d, aes(month, km, fill = year)) +
    geom_col(position = position_dodge2(preserve = "single", padding = 0.1), width = 0.85) +
    scale_fill_manual(values = colours, name = NULL, drop = TRUE) +
    scale_x_continuous(breaks = 1:12, labels = month.abb) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.05))) +
    labs(x = NULL, y = "Km per month") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

# Two panels on one date axis: above, every ride's km (faint) and the
# longest of each month (a line); below, the average moving speed of each
# ride of min_km or more (sized by km), with each year's median as a line
# over its long rides, labelled in a row above. Coloured by year.
plot_rides_long <- function(rides, years = NULL, min_km = 50, pal = physdev) {
  colours <- engine_year_colours(sort(unique(rides$year)), pal = pal)
  d <- rides %>% mutate(date = as.Date(date))
  if (!is.null(years)) d <- filter(d, year %in% years)
  d <- mutate(d, year = factor(year, levels = names(colours)))
  dist_lab <- "Distance, km"
  speed_lab <- sprintf("Average speed, km/h (rides of %g km or more)", min_km)
  panels <- c(dist_lab, speed_lab)
  monthly <- d %>%
    mutate(m = as.Date(format(date, "%Y-%m-01"))) %>%
    slice_max(km, n = 1, by = m, with_ties = FALSE) %>%
    arrange(date) %>%
    mutate(run = cumsum(c(TRUE, diff(m) > 31)), panel = dist_lab)   # a gap over a month breaks the line
  long <- filter(d, km >= min_km) %>% mutate(panel = speed_lab)
  yearly <- long %>%
    summarise(.by = year, from = min(date), to = max(date), kmh = stats::median(avg_kmh), n = n()) %>%
    mutate(panel = speed_lab, label = sprintf("%s: %.1f km/h, %d ride%s", year, kmh, n, ifelse(n == 1, "", "s")),
           top = max(long$avg_kmh) + 0.08 * diff(range(long$avg_kmh)))   # a row above the points
  ggplot() +
    geom_point(data = mutate(d, panel = dist_lab), aes(date, km, colour = year), size = 1.1, alpha = 0.3) +
    geom_hline(data = tibble(panel = factor(dist_lab, levels = panels), y = min_km), aes(yintercept = y),
               linetype = "22", colour = pal$fg_subtle) +
    geom_line(data = monthly, aes(date, km, group = run), colour = pal$fg_muted, linewidth = 0.5) +
    geom_point(data = monthly, aes(date, km, colour = year), size = 2) +
    geom_segment(data = yearly, aes(x = from, xend = to, y = kmh, yend = kmh, colour = year), linewidth = 0.9) +
    geom_text(data = yearly, aes(x = from, y = top, label = label, colour = year), hjust = 0, vjust = 0,
              size = 2.9) +
    geom_point(data = long, aes(date, avg_kmh, colour = year, size = km), alpha = 0.75) +
    facet_wrap(~ factor(panel, levels = panels), ncol = 1, scales = "free_y") +
    scale_colour_manual(values = colours, guide = "none", drop = TRUE) +
    scale_size_area(max_size = 4, name = "Km", breaks = function(l) pretty(l, 3)) +
    scale_x_date(date_labels = "%b %Y") +
    labs(x = NULL, y = NULL) +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left",
          strip.text = element_text(hjust = 0))
}

# lr: strava_long_rides (long_ride_efficiency()). Two panels, one y: the
# speed at the reference heart rate against the distance and
# against the climbing; a dot per ride (coloured by year), a straight line
# per year with its band. Higher at the same x: more speed per heartbeat;
# a steeper line: holds up better on longer or hillier rides.
plot_rides_efficiency <- function(lr, years = NULL, pal = physdev) {
  colours <- engine_year_colours(sort(unique(lr$year)), pal = pal)
  d <- lr
  if (!is.null(years)) d <- filter(d, year %in% years)
  dist_lab <- "Distance, km"
  climb_lab <- "Climbing, m"
  long <- bind_rows(
    d %>% mutate(panel = dist_lab, x = km),
    d %>% mutate(panel = climb_lab, x = elev_m)
  ) %>%
    mutate(panel = factor(panel, levels = c(dist_lab, climb_lab)), year = factor(year, levels = names(colours)))
  # A line only where a year has enough rides to draw one
  fitted <- long %>% filter(n() >= 5, .by = c(year, panel))
  ggplot(long, aes(x, kmh_at_ref, colour = year, fill = year)) +
    geom_smooth(data = fitted, method = "lm", formula = y ~ x, linewidth = 0.8, alpha = 0.12) +
    geom_point(size = 1.9, alpha = 0.8) +
    facet_wrap(~ panel, nrow = 1, scales = "free_x", strip.position = "bottom") +
    scale_colour_manual(values = colours, name = NULL, drop = TRUE) +
    scale_fill_manual(values = colours, name = NULL, drop = TRUE) +
    labs(x = NULL, y = sprintf("Average speed at %g bpm, km/h", d$ref_hr[1])) +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left", strip.placement = "outside",
          strip.text = element_text(hjust = 0.5))
}

plot_benchmark <- function(attempts, pal = physdev) {
  d <- attempts %>% mutate(date = as.Date(date), clean = status %in% c("clean", "top"),
                           wkg_low = wkg * power_low / power_w, wkg_high = wkg * power_high / power_w,
                           label = sprintf("%s · %s bpm%s", fmt_mmss(moving_s), round(hr_end),
                                           ifelse(stop_s > 2, sprintf(" · %ss stop", round(stop_s)), "")))
  ggplot(d, aes(date, wkg)) +
    geom_linerange(aes(ymin = wkg_low, ymax = wkg_high), colour = pal$accent, alpha = 0.35, linewidth = 0.8) +
    geom_point(data = filter(d, clean), shape = 21, size = 3.5, fill = pal$accent, colour = pal$bg) +
    geom_point(data = filter(d, !clean), shape = 21, size = 3.5, fill = pal$bg, colour = pal$accent, stroke = 1.2) +
    geom_text(aes(label = label), vjust = -1.4, size = 3, colour = pal$fg) +
    scale_x_date(date_labels = "%b %Y", expand = expansion(mult = 0.1)) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.2))) +
    labs(x = NULL, y = "Estimated W/kg") +
    theme_physdev(grid = "y", pal = pal)
}

plan_band_colours <- c("Zone 2" = "#5C8F2A", "Sweet spot" = "#1F7FB8", "Above the cap" = "#B5533C")

# One stack per week; under it a thin strip in the colour of the week's
# heart-rate sensor (hr_era: the one with the most heart-rate time), so the
# series stays one while showing what read it (R/wrist_calibration.R).
plot_plan_bands <- function(bands, from = NULL, pal = physdev) {
  d <- bands %>% mutate(date = as.Date(date), week = date - (as.integer(format(date, "%u")) - 1L))
  if (!is.null(from)) d <- filter(d, date >= from)
  stacks <- d %>%
    summarise(.by = week, `Zone 2` = sum(z2_s) / 3600, `Sweet spot` = sum(sweet_spot_s) / 3600,
              `Above the cap` = sum(above_cap_s) / 3600) %>%
    tidyr::pivot_longer(-week, names_to = "band", values_to = "hours") %>%
    mutate(band = factor(band, levels = names(plan_band_colours)))
  p <- ggplot(stacks, aes(week, hours, fill = band)) +
    geom_col(width = 5.5) +
    scale_fill_manual(values = plan_band_colours, name = NULL)
  if ("hr_era" %in% names(d) && nrow(d) > 0) {
    sensor <- d %>%
      summarise(.by = c(week, hr_era), hr_s = sum(hr_s)) %>%
      arrange(week, desc(hr_s)) %>%
      distinct(week, .keep_all = TRUE)
    top <- max(summarise(stacks, .by = week, h = sum(hours))$h, 0.1)
    cols <- source_colours(bands$hr_era, pal = pal)   # from every ride: the same colours as Analytics
    p <- p +
      geom_segment(data = sensor, aes(x = week - 2.75, xend = week + 2.75, y = -0.04 * top, yend = -0.04 * top,
                                      colour = hr_era), inherit.aes = FALSE, linewidth = 2.2) +
      scale_colour_manual(values = cols, labels = source_label(names(cols)), name = "Sensor") +
      guides(fill = guide_legend(order = 1), colour = guide_legend(order = 2))
  }
  p +
    scale_x_date(date_labels = "%b %Y", expand = expansion(mult = 0.01)) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.05))) +
    labs(x = "Week starting", y = "Hours in band") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

# Decoupling (R/decoupling.R): each long ride used, in two panels, still air
# and with the wind (the one the medians are of); each season's median as a
# line over its rides, labelled with its 95% interval. Shaded: 0 to 5%.
plot_decoupling <- function(dec, seasons, years = NULL, pal = physdev) {
  colours <- engine_year_colours(sort(unique(dec$year)), pal = pal)
  d <- dec %>% filter(used)
  if (!is.null(years)) d <- filter(d, year %in% years)
  wind_lab <- sprintf("With the wind (fraction %g)", d$wind_fraction[1])
  long <- bind_rows(d %>% mutate(panel = "Still air", y = decoupling_still),
                    d %>% mutate(panel = wind_lab, y = decoupling)) %>%
    mutate(panel = factor(panel, levels = c("Still air", wind_lab)), date = as.Date(date),
           year = factor(year, levels = names(colours)))
  med <- long %>% filter(panel == wind_lab) %>%
    summarise(.by = c(year, panel), x0 = min(date), x1 = max(date)) %>%
    inner_join(seasons %>% mutate(year = factor(year, levels = names(colours))), by = "year") %>%
    mutate(label = ifelse(is.na(decoupling_low), sprintf("%s: %.1f%%", year, decoupling),
                          sprintf("%s: %.1f%% (%.1f to %.1f)", year, decoupling, decoupling_low, decoupling_high)))
  lim <- stats::quantile(long$y, c(0.02, 0.98), na.rm = TRUE)
  ggplot(long, aes(date, y, colour = year)) +
    annotate("rect", xmin = min(long$date), xmax = max(long$date), ymin = 0, ymax = 5, fill = pal$accent_light, alpha = 0.25) +
    geom_hline(yintercept = 0, colour = pal$fg_muted, linewidth = 0.4) +
    geom_point(aes(size = km), alpha = 0.8) +
    geom_segment(data = med, aes(x = x0, xend = x1, y = decoupling, yend = decoupling, colour = year),
                 linewidth = 1.1, inherit.aes = FALSE) +
    geom_text(data = med, aes(x = x1, y = decoupling, label = label, colour = year), hjust = 1, vjust = -0.7,
              size = 3, inherit.aes = FALSE, show.legend = FALSE) +
    facet_wrap(~ panel, ncol = 1) +
    coord_cartesian(ylim = c(min(lim[1], -10), max(lim[2], 15))) +
    scale_colour_manual(values = colours, name = NULL, drop = TRUE) +
    scale_size_area(max_size = 3.5, name = "km") +
    labs(x = NULL, y = "Decoupling, % (+: less power per beat in the 2nd half)") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

# Flat speed at the reference heart rate (R/decoupling.R), per long ride
# used, with each season's median and its interval.
plot_flat_speed <- function(dec, seasons, years = NULL, pal = physdev) {
  colours <- engine_year_colours(sort(unique(dec$year)), pal = pal)
  d <- dec %>% filter(used, is.finite(flat_kmh_at_ref))
  if (!is.null(years)) d <- filter(d, year %in% years)
  d <- d %>% mutate(date = as.Date(date), year = factor(year, levels = names(colours)))
  med <- d %>% summarise(.by = year, x0 = min(date), x1 = max(date)) %>%
    inner_join(seasons %>% mutate(year = factor(year, levels = names(colours))), by = "year") %>%
    mutate(label = ifelse(is.na(flat_low), sprintf("%s: %.1f km/h", year, flat_kmh),
                          sprintf("%s: %.1f km/h (%.1f to %.1f)", year, flat_kmh, flat_low, flat_high)))
  ggplot(d, aes(date, flat_kmh_at_ref, colour = year)) +
    geom_point(aes(size = km), alpha = 0.8) +
    geom_segment(data = med, aes(x = x0, xend = x1, y = flat_kmh, yend = flat_kmh), linewidth = 1.1, inherit.aes = FALSE,
                 colour = colours[as.character(med$year)]) +
    geom_text(data = med, aes(x = x1, y = flat_kmh, label = label), hjust = 1, vjust = -0.7, size = 3,
              inherit.aes = FALSE, colour = colours[as.character(med$year)]) +
    scale_colour_manual(values = colours, name = NULL, drop = TRUE) +
    scale_size_area(max_size = 3.5, name = "km") +
    labs(x = NULL, y = sprintf("Km/h on the flat at %g bpm", d$ref_hr[1])) +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

# How the wind fraction is chosen: per fraction, the spread of the rides'
# decoupling and its link with the headwind difference between the halves.
# The chosen one is marked; the right one leaves no link and the least spread.
plot_wind_fraction <- function(fractions, dec, pal = physdev) {
  u <- dec %>% filter(used) %>% select(activity_id, headwind10_rise_ms)
  spread_lab <- "Spread of the rides (SD), %"; link_lab <- "Link with the headwind difference (r)"
  d <- fractions %>% inner_join(u, by = "activity_id") %>%
    summarise(.by = fraction, sd = stats::sd(decoupling),
              r = if (stats::sd(headwind10_rise_ms) > 0) stats::cor(decoupling, headwind10_rise_ms) else NA_real_) %>%
    tidyr::pivot_longer(c(sd, r), names_to = "what") %>%
    mutate(what = factor(ifelse(what == "sd", spread_lab, link_lab), levels = c(link_lab, spread_lab)))
  ggplot(d, aes(fraction, value)) +
    geom_hline(data = tibble(what = factor(link_lab, levels = c(link_lab, spread_lab)), y = 0), aes(yintercept = y),
               linetype = "22", colour = pal$fg_muted) +
    geom_vline(xintercept = dec$wind_fraction[1], colour = pal$accent, linewidth = 0.7) +
    geom_line(colour = pal$fg, linewidth = 0.7) + geom_point(colour = pal$fg, size = 1.8) +
    facet_wrap(~ what, scales = "free_y") +
    labs(x = "Share of the wind at 10 m felt at rider height", y = NULL) +
    theme_physdev(grid = "y", pal = pal)
}

# The checks: decoupling against the ride's temperature and its warming
# from half to half (a straight line with its band); wet rides marked.
plot_decoupling_checks <- function(dec, pal = physdev) {
  colours <- engine_year_colours(sort(unique(dec$year)), pal = pal)
  u <- dec %>% filter(used) %>% mutate(year = factor(year, levels = names(colours)))
  t_lab <- "Temperature of the ride, °C"; w_lab <- "Warming, 2nd half minus 1st, °C"
  d <- bind_rows(u %>% mutate(panel = t_lab, x = temp_c), u %>% mutate(panel = w_lab, x = temp_rise_c)) %>%
    mutate(panel = factor(panel, levels = c(t_lab, w_lab)))
  ggplot(d, aes(x, decoupling)) +
    geom_smooth(method = "lm", formula = y ~ x, colour = pal$fg_muted, fill = pal$fg_subtle, linewidth = 0.6) +
    geom_point(aes(colour = year, shape = wet), size = 2.2, alpha = 0.85) +
    facet_wrap(~ panel, scales = "free_x", strip.position = "bottom") +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17), labels = c(`FALSE` = "dry", `TRUE` = "wet roads"),
                       name = NULL, drop = FALSE) +
    scale_colour_manual(values = colours, name = NULL, drop = TRUE) +
    labs(x = NULL, y = "Decoupling with the wind, %") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left", strip.placement = "outside")
}

# blocks, steps: riding_plan_blocks, riding_plan_steps (R/year_plan.R). The
# blocks as shaded bands, named along the top; a dot per ride; the plan's
# long rides as diamonds on their day, filled once ridden.
plot_year_plan_rides <- function(rides, blocks, steps, pal = physdev) {
  blocks <- blocks %>% mutate(from = as.Date(from), to = as.Date(to), mid = from + as.numeric(to - from) / 2,
                              shade = seq_len(n()) %% 2 == 1)
  span <- c(min(blocks$from), max(blocks$to))
  d <- rides %>% mutate(date = as.Date(date)) %>% filter(date >= span[1], date <= span[2])
  steps <- steps %>% mutate(by = as.Date(by), done = !is.na(ridden_on),
                            label = as.character(mapply(ride_step_text, km, gain_m)),
                            clear = 1 + 2.5 / nchar(label))   # about two characters left of the diamond, at any width
  top <- max(c(steps$km, d$km, 50)) * 1.6   # room for the blocks' names above the marks
  p <- ggplot() +
    geom_rect(data = filter(blocks, shade), aes(xmin = from, xmax = to + 1, ymin = 0, ymax = top),
              fill = pal$fg_subtle, alpha = 0.18) +
    geom_text(data = blocks, aes(mid, top * 0.99, label = label), angle = 90, hjust = 1, size = 3, colour = pal$fg_muted) +
    geom_point(data = d, aes(date, km), colour = pal$fg_muted, size = 2, alpha = 0.8)
  if (nrow(steps)) {
    p <- p +
      geom_vline(xintercept = as.Date(steps$as_of[1]), linetype = "dotted", colour = pal$fg_muted) +
      geom_point(data = steps, aes(by, km, fill = done), shape = 23, size = 4, stroke = 1.1, colour = pal$accent) +
      geom_text(data = steps, aes(by, km, label = label, hjust = clear), size = 3.2, colour = pal$fg) +
      scale_fill_manual(values = c(`TRUE` = pal$accent, `FALSE` = pal$bg), guide = "none")
  }
  p +
    scale_x_date(date_labels = "%b", date_breaks = "1 month", limits = span + c(0, 1), expand = expansion(mult = 0.01),
                 guide = guide_axis(check.overlap = TRUE)) +
    scale_y_continuous(limits = c(0, top), expand = expansion(mult = c(0.01, 0))) +
    labs(x = NULL, y = "Km per ride") +
    theme_physdev(grid = "y", pal = pal)
}

# months: riding_plan_months. Bars: km ridden. The guide: a line across the
# month, or a band where it is a range, its number above (over the bar when
# more was ridden).
plot_year_plan_months <- function(months, pal = physdev) {
  d <- months %>% mutate(month = as.Date(month), lab = format(month, "%b"), lab = factor(lab, levels = lab), x = seq_len(n()),
                         guide = ifelse(km_low == km_high, fmt_num(km_high), paste0(fmt_num(km_low), "\u2013", fmt_num(km_high))))
  ggplot(d) +
    geom_col(data = filter(d, !is.na(ridden)), aes(x, ridden, fill = "Ridden"), width = 0.62) +
    geom_rect(aes(xmin = x - 0.42, xmax = x + 0.42, ymin = km_low, ymax = km_high), fill = pal$fg_muted, alpha = 0.25) +
    geom_segment(aes(x = x - 0.42, xend = x + 0.42, y = km_high, yend = km_high, colour = "The plan's guide"), linewidth = 0.9) +
    geom_text(aes(x, pmax(km_high, ridden, na.rm = TRUE), label = guide), vjust = -0.6, size = 3, colour = pal$fg) +
    scale_fill_manual(values = c("Ridden" = pal$accent), name = NULL) +
    scale_colour_manual(values = c("The plan's guide" = pal$fg_muted), name = NULL) +
    scale_x_continuous(breaks = d$x, labels = d$lab, guide = guide_axis(check.overlap = TRUE)) +
    scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.1))) +
    labs(x = NULL, y = "Km per month") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

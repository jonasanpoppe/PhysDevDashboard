library(dplyr)
library(ggplot2)

# Strength charts. Needs R/theme_physdev.R.
#   plot_strength_lifts      e1RM per session for the lifts of one group, the
#                            main lift's target dashed
#   plot_strength_targets    each group's main lift now (best of the recent
#                            window) against its target and the ceilings
#   plot_strength_standards  the same, as multiples of bodyweight, against
#                            public standards
#   plot_strength_ratios     each variant's ratio to its parent lift:
#                            measured from your pairs (R/lift_ratios.R)
#                            beside the one set in goals.yml

# "Now" for a lift: the best e1RM in the last `window_days` before the latest
# session of any lift; if the lift has none there, its last session (dated).
strength_now <- function(sessions, window_days = 84) {
  latest <- max(as.Date(sessions$date))
  sessions %>%
    mutate(date = as.Date(date)) %>%
    filter(as.logical(main)) %>%
    mutate(recent = date > latest - window_days) %>%
    group_by(group, lift) %>%
    group_modify(\(d, k) {
      pick <- if (any(d$recent)) d[d$recent, ] else d[d$date == max(d$date), ]
      pick[which.max(pick$e1rm), c("date", "e1rm", "x_bodyweight", "bodyweight_kg", "recent")]
    }) %>%
    ungroup()
}

# target_kg: where the main lift's e1RM must be (strength_targets$target_e1rm_kg);
# target_label: what it means (the target on the bar)
plot_strength_lifts <- function(sessions, group_name, target_kg = NA, target_label = NULL, pal = physdev) {
  d <- sessions %>% filter(group == group_name) %>%
    mutate(date = as.Date(date),
           target_rpe = if ("rir_basis" %in% names(.)) coalesce(rir_basis == "target RPE", FALSE) else FALSE)
  # Fixed colour per lift: main lift first, then by number of sessions
  order <- d %>% count(lift, main) %>% arrange(desc(as.logical(main)), desc(n)) %>% pull(lift)
  colours <- stats::setNames(rep_len(pal$cat, length(order)), order)
  # Lines only between sessions less than 6 weeks apart: a long gap is a
  # break, not a trend
  d <- d %>% mutate(lift = factor(lift, levels = order)) %>%
    arrange(lift, date) %>%
    mutate(run = cumsum(c(TRUE, diff(date) > 42)), .by = lift)
  p <- ggplot(d, aes(date, e1rm, colour = lift)) +
    geom_line(aes(linewidth = as.logical(main), group = interaction(lift, run)), alpha = 0.8) +
    # Hollow: the top set's RIR is the program's target, not what was logged
    geom_point(aes(shape = target_rpe), size = 1.8, fill = pal$bg) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), guide = "none") +
    scale_linewidth_manual(values = c(`TRUE` = 1.1, `FALSE` = 0.5), guide = "none") +
    scale_colour_manual(values = colours, name = NULL) +
    scale_x_date(date_labels = "%b %Y", expand = expansion(mult = 0.02)) +
    labs(x = NULL, y = "Estimated 1RM, bar weight (kg)") +
    theme_physdev(grid = "y", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
  if (!is.na(target_kg)) {
    p <- p + geom_hline(yintercept = target_kg, colour = pal$accent, linetype = "22", linewidth = 0.6) +
      annotate("text", x = min(d$date), y = target_kg,
               label = paste0("target ", target_label %||% paste(target_kg, "kg"), ", main lift"),
               hjust = 0, vjust = -0.6, size = 3, colour = pal$accent)
  }
  p
}

plot_strength_targets <- function(now, targets, ceilings, pal = physdev) {
  groups <- targets$group
  d <- now %>% filter(group %in% groups) %>%
    left_join(targets %>% select(group, target_kg = target_e1rm_kg), by = "group") %>%   # on the e1RM scale
    mutate(label = sprintf("%s: %.0f kg%s", lift, e1rm, ifelse(recent, "", format(date, " (last: %b %Y)"))))
  ce <- ceilings %>% filter(group %in% groups)
  profiles <- unique(ce$profile)
  shades <- stats::setNames(c(pal$bg_card, pal$fg_subtle)[seq_along(profiles)], profiles)
  y <- function(g) match(g, groups)
  ggplot() +
    geom_rect(data = ce, aes(xmin = low, xmax = high, ymin = y(group) - 0.3, ymax = y(group) + 0.3, fill = profile),
              alpha = 0.6) +
    geom_segment(data = d, aes(x = target_kg, xend = target_kg, y = y(group) - 0.35, yend = y(group) + 0.35),
                 colour = pal$accent, linewidth = 1) +
    geom_point(data = d, aes(x = e1rm, y = y(group)), size = 3.5, colour = pal$fg) +
    geom_text(data = d, aes(x = e1rm, y = y(group) + 0.42, label = label), size = 3, colour = pal$fg,
              hjust = 0.5) +
    scale_y_continuous(breaks = seq_along(groups), labels = groups, expand = expansion(add = 0.6)) +
    scale_x_continuous(expand = expansion(mult = c(0.15, 0.05))) +   # room for labels at the left
    scale_fill_manual(values = shades, name = "Ceiling (3–5 years)",
                      labels = gsub("_", " ", names(shades))) +
    labs(x = "Estimated 1RM, bar weight (kg)", y = NULL) +
    theme_physdev(grid = "x", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

plot_strength_standards <- function(now, standards, pal = physdev) {
  groups <- intersect(c("Bench", "Squat", "Deadlift and hinge"), now$group)
  y <- function(g) match(g, groups)
  bands <- standards %>% filter(group %in% groups, !is.na(high))
  ticks <- standards %>% filter(group %in% groups, is.na(high))
  d <- now %>% filter(group %in% groups) %>%
    mutate(label = sprintf("%s: %.2f×", lift, x_bodyweight))
  tick_kinds <- unique(ticks$standard)
  tick_cols <- stats::setNames(c(pal$cat[[2]], pal$cat[[4]])[seq_along(tick_kinds)], tick_kinds)
  ggplot() +
    geom_rect(data = bands, aes(xmin = low, xmax = high, ymin = y(group) - 0.3, ymax = y(group) + 0.3,
                                fill = standard)) +
    scale_fill_manual(values = stats::setNames(pal$bg_card, unique(bands$standard)), name = NULL) +
    geom_segment(data = ticks, aes(x = low, xend = low, y = y(group) - 0.35, yend = y(group) + 0.35,
                                   colour = standard), linewidth = 1) +
    geom_point(data = d, aes(x = x_bodyweight, y = y(group)), size = 3.5, colour = pal$fg) +
    geom_text(data = d, aes(x = x_bodyweight, y = y(group) + 0.42, label = label), size = 3,
              colour = pal$fg) +
    scale_colour_manual(values = tick_cols, name = NULL) +
    scale_y_continuous(breaks = seq_along(groups), labels = groups, expand = expansion(add = 0.6)) +
    scale_x_continuous(expand = expansion(mult = c(0.12, 0.05))) +
    labs(x = "Estimated 1RM ÷ trend weight", y = NULL) +
    theme_physdev(grid = "x", pal = pal) +
    theme(legend.position = "top", legend.justification = "left")
}

# ratios, pairs: measure_lift_ratios() (strength_variant_ratios,
# strength_ratio_pairs), usually one lift group's. Per variant: its pairs
# (faint dots), their median with its interval (ink; hollow while there are
# too few pairs to offer it), and the ratio set in goals.yml (tick; dashed
# while a placeholder; none for a variant only measured).
plot_strength_ratios <- function(ratios, pairs, pal = physdev) {
  # One parent: named on the axis; several: beside each variant
  one_parent <- length(unique(ratios$parent)) == 1
  r <- ratios %>% mutate(label = if (one_parent) variant else sprintf("%s (%s)", variant, lift))
  rows <- r$label
  y <- function(v) match(r$label[match(v, r$variant)], rows)
  pairs <- filter(pairs, variant %in% r$variant)
  set <- filter(r, !is.na(configured))
  p <- pairs %>% mutate(y = y(variant))
  m <- r %>% filter(n_pairs > 0) %>% mutate(y = y(variant))
  note <- r %>% mutate(y = y(variant),
                       text = ifelse(n_pairs == 0, "no pairs",
                                     sprintf("%d pair%s · %s", n_pairs, ifelse(n_pairs == 1, "", "s"), status)))
  xr <- range(c(p$ratio, r$configured, m$low, m$high), na.rm = TRUE)
  ggplot() +
    geom_point(data = p, aes(x = ratio, y = y), colour = pal$accent_light, alpha = 0.6, size = 1.6,
               position = position_jitter(height = 0.12, width = 0, seed = 1)) +
    geom_segment(data = filter(set, !placeholder) %>% mutate(y = y(variant)),
                 aes(x = configured, xend = configured, y = y - 0.32, yend = y + 0.32),
                 colour = pal$accent, linewidth = 1.1) +
    geom_segment(data = filter(set, placeholder) %>% mutate(y = y(variant)),
                 aes(x = configured, xend = configured, y = y - 0.32, yend = y + 0.32),
                 colour = pal$accent, linewidth = 0.8, linetype = "22") +
    geom_segment(data = filter(m, !is.na(low)), aes(x = low, xend = high, y = y, yend = y),
                 colour = pal$fg, linewidth = 0.8) +
    geom_point(data = m, aes(x = measured, y = y, fill = enough), shape = 21, colour = pal$fg, size = 3.2,
               stroke = 1) +
    scale_fill_manual(values = c(`TRUE` = pal$fg, `FALSE` = pal$bg), guide = "none") +
    geom_text(data = note, aes(x = xr[2], y = y + 0.4, label = text), hjust = 1, size = 2.9, colour = pal$fg_muted) +
    scale_y_continuous(breaks = seq_along(rows), labels = rows, expand = expansion(add = 0.6)) +
    scale_x_continuous(expand = expansion(mult = 0.04)) +
    labs(x = if (one_parent) sprintf("Ratio: variant e1RM ÷ %s e1RM", ratios$parent[1])
             else "Ratio: variant e1RM ÷ parent lift e1RM", y = NULL) +
    theme_physdev(grid = "x", pal = pal)
}

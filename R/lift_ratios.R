library(dplyr)

# Lift variant ratios from your own sessions (Milestone 1.2: Cross-device, C). A variant's
# ratio is its e1RM over its parent lift's. The variants: those in
# strength_forecast.variants (config/goals.yml: which lift, the ratio set
# there; in_model, the ones the forecast and Analytics use), and every other
# lift of a group in config/lifts.csv against the group's main lift,
# measured only (no ratio set, until you add it to goals.yml). Measured from
# pairs: each session of the variant with the parent's session nearest in
# time, at most `window_days` apart; the pair's ratio is variant e1RM /
# parent e1RM (each the session's best, strength_sessions).
#
# Per variant: the median of its pairs and a bootstrap interval of that
# median (pairs resampled; pairs that share a parent session aren't
# independent, so the interval is if anything too narrow), the median of
# the pairs in the last year of pairs (a ratio drifts with what was
# trained), and whether there are enough pairs (`min_pairs`) to offer it.
#
# A measured ratio is a proposal, never applied by the build: the ratio in
# goals.yml stays the one used until you set a new one with the updater
# (just ratio-set, python/goals_update.py), which logs the change.
#
# How to read a ratio: it also reflects which lift was the priority then,
# and the rep range (variants are often done at higher reps, which reads a
# few percent low): the pairs' top sets are kept to check.
#
# settings: strength in config/athlete.yml (ratio_window_days,
# ratio_min_pairs); defaults below.

lift_ratio_defaults <- list(ratio_window_days = 14, ratio_min_pairs = 8)

# Every variant with its parent: goals.yml's first (in_model), then each
# other lift of a lifts.csv group with one main lift. lift: the forecast's
# key for the parent (bench, squat, ...), else the group's name; group: the
# lifts.csv group (the page shows one group at a time).
lift_variants <- function(fc, lifts = NULL) {
  refs <- unlist(fc$exercises %||% list())
  v <- fc$variants %||% list()
  group_of <- function(ex) if (is.null(lifts)) NA_character_ else lifts$group[match(ex, lifts$exercise)]
  configured <- tibble(variant = names(v) %||% character(),
                       lift = unname(vapply(v, \(x) x$lift %||% NA_character_, "")),
                       configured = unname(vapply(v, \(x) as.numeric(x$ratio %||% NA), 0)),
                       placeholder = unname(vapply(v, \(x) isTRUE(x$placeholder), TRUE))) %>%
    mutate(parent = unname(refs[lift]), in_model = TRUE)
  listed <- if (is.null(lifts)) NULL else {
    mains <- lifts %>% filter(main %in% TRUE) %>% filter(n() == 1, .by = group) %>%
      select(group, parent = exercise)
    lifts %>%
      filter(!main %in% TRUE, !exercise %in% configured$variant) %>%
      inner_join(mains, by = "group") %>%
      transmute(variant = exercise,
                lift = unname(vapply(parent, \(x) names(refs)[match(x, refs)] %||% NA_character_, "")),
                lift = coalesce(lift, group),
                configured = NA_real_, placeholder = FALSE, parent, in_model = FALSE)
  }
  bind_rows(configured, listed) %>%
    filter(!is.na(parent)) %>%
    mutate(group = unname(coalesce(group_of(variant), group_of(parent), lift)))
}

lift_ratio_pairs <- function(sessions, fc, window_days = 14, lifts = NULL) {
  v <- lift_variants(fc, lifts)
  empty <- tibble(variant = character(), lift = character(), parent = character(), date = as.Date(character()),
                  parent_date = as.Date(character()), gap_days = numeric(), e1rm = numeric(),
                  parent_e1rm = numeric(), ratio = numeric(), top_set = character(), parent_top_set = character())
  s <- sessions %>% mutate(date = as.Date(date)) %>% filter(is.finite(e1rm), e1rm > 0)
  out <- purrr::pmap(list(v$variant, v$lift, v$parent), function(name, key, parent) {
    a <- s %>% filter(lift == name) %>% select(date, e1rm, top_set)
    p <- s %>% filter(lift == parent) %>% select(parent_date = date, parent_e1rm = e1rm, parent_top_set = top_set)
    if (nrow(a) == 0 || nrow(p) == 0) return(NULL)
    a %>%
      cross_join(p) %>%
      mutate(gap_days = abs(as.numeric(date - parent_date))) %>%
      filter(gap_days <= window_days) %>%
      arrange(date, gap_days, parent_date) %>%
      distinct(date, .keep_all = TRUE) %>%                 # the nearest parent session (earlier on a tie)
      transmute(variant = name, lift = key, parent, date, parent_date, gap_days, e1rm, parent_e1rm,
                ratio = e1rm / parent_e1rm, top_set, parent_top_set)
  })
  bind_rows(empty, purrr::list_rbind(purrr::compact(out))) %>% arrange(variant, date)
}

# lifts: config/lifts.csv (exercise, group, main); without it, only the
# variants in goals.yml
measure_lift_ratios <- function(sessions, fc, settings = list(), boot = 2000, seed = 1, lifts = NULL) {
  s <- utils::modifyList(lift_ratio_defaults, settings[intersect(names(settings), names(lift_ratio_defaults))])
  pairs <- lift_ratio_pairs(sessions, fc, s$ratio_window_days, lifts)
  configured <- lift_variants(fc, lifts)
  summ <- if (nrow(pairs) == 0) {
    tibble(variant = character(), n_pairs = integer(), measured = numeric(), first_pair = as.Date(character()),
           last_pair = as.Date(character()), recent_n = integer(), recent = numeric())
  } else pairs %>%
    summarise(.by = variant, n_pairs = n(), measured = stats::median(ratio),
              first_pair = min(date), last_pair = max(date),
              recent_n = sum(date > max(date) - 365), recent = stats::median(ratio[date > max(date) - 365]))
  ci <- purrr::map(split(pairs$ratio, pairs$variant), function(r) {
    if (length(r) < 2) return(c(low = NA_real_, high = NA_real_))
    b <- withr::with_seed(seed, replicate(boot, stats::median(sample(r, replace = TRUE))))
    c(low = unname(stats::quantile(b, 0.025)), high = unname(stats::quantile(b, 0.975)))
  })
  ci <- tibble(variant = as.character(names(ci)), low = unname(vapply(ci, `[[`, 0, "low")),
               high = unname(vapply(ci, `[[`, 0, "high")))
  ratios <- configured %>%
    left_join(summ, by = "variant") %>%
    left_join(ci, by = "variant") %>%
    mutate(n_pairs = coalesce(n_pairs, 0L), enough = n_pairs >= s$ratio_min_pairs,
           status = case_when(!enough ~ "too few pairs",
                              !in_model ~ "not in goals.yml",
                              configured >= low & configured <= high ~ "set ratio within the interval",
                              TRUE ~ "set ratio outside the interval"),
           window_days = s$ratio_window_days, min_pairs = s$ratio_min_pairs) %>%
    arrange(group, desc(in_model), variant)
  list(ratios = ratios, pairs = pairs)
}

write_lift_ratio_tables <- function(r, db_path = "db/health.db") {
  con <- DBI::dbConnect(duckdb::duckdb(), db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "strength_variant_ratios", r$ratios, overwrite = TRUE)
  DBI::dbWriteTable(con, "strength_ratio_pairs", r$pairs, overwrite = TRUE)
  invisible(r)
}

# Lift variant ratios measured from sessions (R/lift_ratios.R), on invented
# sessions: a variant at 0.9 of its parent, one with too few pairs, one
# never paired.

source(testthat::test_path("..", "..", "R", "lift_ratios.R"))

day <- function(d) as.Date("2030-01-01") + d
fc <- list(exercises = list(bench = "Bench", squat = "Squat"),
           variants = list("Pause Bench" = list(lift = "bench", ratio = 0.95),
                           "Front Squat" = list(lift = "squat", ratio = 0.8, placeholder = TRUE),
                           "Close Grip" = list(lift = "bench", ratio = 0.9)))
sessions <- dplyr::bind_rows(
  tibble::tibble(date = day(seq(0, 140, 7)), lift = "Bench", e1rm = 100 + seq(0, 20, 1)),
  tibble::tibble(date = day(seq(2, 142, 7)), lift = "Pause Bench",
                 e1rm = (100 + seq(0, 20, 1)) * withr::with_seed(1, 0.9 + rnorm(21, 0, 0.01))),
  tibble::tibble(date = day(c(0, 3, 60)), lift = "Squat", e1rm = 120),
  tibble::tibble(date = day(c(5, 90)), lift = "Front Squat", e1rm = 96)          # day 90: no squat within 14 days
) %>% dplyr::mutate(top_set = "100 x 5 @ 2 RIR")

test_that("each variant session pairs with the parent's nearest session within the window", {
  p <- lift_ratio_pairs(sessions, fc, window_days = 14)
  pb <- p[p$variant == "Pause Bench", ]
  expect_equal(nrow(pb), 21)
  expect_true(all(pb$gap_days == 2))                       # the nearest, not the best in the window
  fs <- p[p$variant == "Front Squat", ]
  expect_equal(fs$date, day(5))                            # day 90 has no squat within 14 days
  expect_equal(fs$parent_date, day(3))
  expect_equal(fs$ratio, 0.8)
  expect_equal(nrow(p[p$variant == "Close Grip", ]), 0)
})

test_that("the median with its interval, enough pairs or not, beside the ratio set", {
  r <- measure_lift_ratios(sessions, fc, list(ratio_window_days = 14, ratio_min_pairs = 8), boot = 500)$ratios
  pb <- r[r$variant == "Pause Bench", ]
  expect_equal(pb$measured, 0.9, tolerance = 0.01)
  expect_lt(pb$low, pb$measured); expect_gt(pb$high, pb$measured)
  expect_true(pb$enough)
  expect_equal(pb$status, "set ratio outside the interval")   # 0.95 set, 0.90 measured
  fs <- r[r$variant == "Front Squat", ]
  expect_false(fs$enough); expect_equal(fs$status, "too few pairs"); expect_true(fs$placeholder)
  cg <- r[r$variant == "Close Grip", ]
  expect_equal(cg$n_pairs, 0L); expect_equal(cg$configured, 0.9)
  # The window and the minimum from athlete.yml's strength block
  r2 <- measure_lift_ratios(sessions, fc, list(e1rm_formula = "wathen", ratio_window_days = 1), boot = 100)$ratios
  expect_equal(r2$n_pairs[r2$variant == "Pause Bench"], 0L)
})

test_that("the figure builds: pairs, intervals, the ratio set (dashed while a placeholder)", {
  source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
  source(testthat::test_path("..", "..", "R", "plot_strength.R"))
  m <- measure_lift_ratios(sessions, fc, boot = 100)
  b <- ggplot2::ggplot_build(plot_strength_ratios(m$ratios, m$pairs))
  expect_equal(length(unique(b$layout$panel_params[[1]]$y$get_labels())), 3)
  dashed <- purrr::keep(b$data, \(l) "linetype" %in% names(l) && any(l$linetype == "22"))
  expect_equal(dashed[[1]]$x, 0.8)                         # the front squat placeholder
})

# lifts.csv: every other lift of a group with one main lift is measured too
lifts <- tibble::tribble(~exercise, ~group, ~main,
                         "Bench", "Bench", TRUE, "Pause Bench", "Bench", FALSE, "Close Grip", "Bench", FALSE,
                         "Incline", "Bench", FALSE,
                         "Squat", "Squat", TRUE, "Front Squat", "Squat", FALSE, "Hack Squat", "Squat", FALSE,
                         "Row", "Pulling", FALSE, "Pulldown", "Pulling", FALSE)
incline <- tibble::tibble(date = day(seq(1, 141, 7)), lift = "Incline",
                          e1rm = (100 + seq(0, 20, 1)) * 0.8, top_set = "80 x 5 @ 2 RIR")

test_that("lifts.csv: every lift of a group against its main lift, measured only unless in goals.yml", {
  v <- lift_variants(fc, lifts)
  expect_setequal(v$variant, c("Pause Bench", "Front Squat", "Close Grip", "Incline", "Hack Squat"))   # no main: no Pulling
  expect_equal(v$parent[v$variant == "Hack Squat"], "Squat")
  expect_equal(v$lift[v$variant == "Incline"], "bench")              # the forecast's key for its main lift
  expect_equal(v$group[v$variant == "Incline"], "Bench")
  expect_false(v$in_model[v$variant == "Incline"]); expect_true(v$in_model[v$variant == "Pause Bench"])
  r <- measure_lift_ratios(dplyr::bind_rows(sessions, incline), fc, boot = 100, lifts = lifts)$ratios
  inc <- r[r$variant == "Incline", ]
  expect_equal(inc$measured, 0.8); expect_true(is.na(inc$configured))
  expect_equal(inc$status, "not in goals.yml")
  hack <- r[r$variant == "Hack Squat", ]
  expect_equal(hack$n_pairs, 0L); expect_equal(hack$status, "too few pairs")
  expect_equal(unique(r$group), c("Bench", "Squat"))
  # One group's figure: the parent on the axis, no tick for a variant only measured
  source(testthat::test_path("..", "..", "R", "theme_physdev.R"))
  source(testthat::test_path("..", "..", "R", "plot_strength.R"))
  m <- measure_lift_ratios(dplyr::bind_rows(sessions, incline), fc, boot = 100, lifts = lifts)
  bench <- m$ratios[m$ratios$group == "Bench", ]
  g <- plot_strength_ratios(bench, m$pairs)
  expect_equal(g$labels$x, "Ratio: variant e1RM ÷ Bench e1RM")
  b <- ggplot2::ggplot_build(g)
  expect_equal(b$layout$panel_params[[1]]$y$get_labels(), bench$variant)
  ticks <- purrr::keep(b$data, \(l) "xend" %in% names(l) && all(l$x == l$xend))
  expect_setequal(unlist(purrr::map(ticks, "x")), c(0.95, 0.9))      # the ratios set; none for Incline
  # The table: a command only for a variant in goals.yml
  library(shiny)
  source(testthat::test_path("..", "..", "app", "modules", "ratios.R"))
  html <- as.character(ratio_table(bench))
  expect_match(html, "– \\(not in goals.yml\\)")
  expect_match(html, 'just ratio-add (&quot;|")Incline(&quot;|") bench 0.80')
  expect_match(html, 'just ratio-set &quot;Pause Bench&quot;|just ratio-set "Pause Bench"')
})

test_that("the updater sets a ratio in goals.yml, keeps the rest as written, and logs it", {
  testthat::skip_if(Sys.which("uv") == "", "no uv")
  root <- normalizePath(testthat::test_path("..", ".."))
  dir <- withr::local_tempdir()
  goals <- file.path(dir, "goals.yml"); log <- file.path(dir, "goal_log.csv")
  file.copy(file.path(root, "config", "goals.example.yml"), goals)
  file.copy(goals, file.path(dir, "goals.logged.yml"))      # its snapshot: nothing unlogged
  before <- readLines(goals)
  run <- function(...) suppressWarnings(system2("uv", c("run", "--quiet", "--project", shQuote(root),
                                                        shQuote(file.path(root, "python", "goals_update.py")),
                                                        "--goals", shQuote(goals), "--log", shQuote(log), ...),
                                                stdout = TRUE, stderr = TRUE))
  run("ratio", shQuote("Front Squat"), "0.82", "--reason", shQuote("measured, 9 pairs"))
  after <- readLines(goals)
  changed <- which(before != after)
  expect_length(changed, 1)                                # one line, the rest as written
  expect_match(after[changed], '"Front Squat":\\s+\\{lift: squat, ratio: 0.82\\}')   # placeholder cleared
  l <- read.csv(log)
  expect_equal(l$goal, c("strength_forecast.variants.Front Squat.ratio", "strength_forecast.variants.Front Squat.placeholder"))
  expect_equal(l$new[1], "0.82"); expect_equal(l$reason[1], "measured, 9 pairs")
  # Refused: an unknown variant, an empty reason; nothing written
  out <- run("ratio", shQuote("Nope"), "0.5", "--reason", "x")
  expect_equal(attr(out, "status"), 1L)
  run("ratio", shQuote("Front Squat"), "0.7", "--reason", shQuote(" "))
  expect_identical(readLines(goals), after)
  expect_equal(nrow(read.csv(log)), 2)
  # --lift adds a variant not there yet: one new line after the last, logged
  run("ratio", shQuote("Hack Squat"), "1.05", "--lift", "squat", "--reason", shQuote("measured, 8 pairs"))
  added <- readLines(goals)
  expect_equal(length(added), length(after) + 1)
  expect_identical(added[-(which(grepl('"Hack Squat"', added)))], after)
  expect_match(added[grepl('"Hack Squat"', added)], '^\\s+"Hack Squat":\\s+\\{lift: squat, ratio: 1.05\\}$')
  expect_equal(yaml::read_yaml(goals)$strength_forecast$variants$`Hack Squat`, list(lift = "squat", ratio = 1.05))
  expect_equal(tail(read.csv(log)$goal, 2), c("strength_forecast.variants.Hack Squat.lift", "strength_forecast.variants.Hack Squat.ratio"))
  # Refused: already there, or an unknown lift
  expect_equal(attr(run("ratio", shQuote("Hack Squat"), "1", "--lift", "squat", "--reason", "x"), "status"), 1L)
  expect_equal(attr(run("ratio", shQuote("Belt Squat"), "1", "--lift", "legs", "--reason", "x"), "status"), 1L)
  expect_identical(readLines(goals), added)
})

test_that("the updater moves a lift's checkpoint to another lift, its value unchanged, and logs it", {
  testthat::skip_if(Sys.which("uv") == "", "no uv")
  root <- normalizePath(testthat::test_path("..", ".."))
  dir <- withr::local_tempdir()
  goals <- file.path(dir, "goals.yml"); log <- file.path(dir, "goal_log.csv")
  file.copy(file.path(root, "config", "goals.example.yml"), goals)
  file.copy(goals, file.path(dir, "goals.logged.yml"))      # its snapshot: nothing unlogged
  before <- readLines(goals)
  run <- function(...) suppressWarnings(system2("uv", c("run", "--quiet", "--project", shQuote(root),
                                                        shQuote(file.path(root, "python", "goals_update.py")),
                                                        "--goals", shQuote(goals), "--log", shQuote(log), ...),
                                                stdout = TRUE, stderr = TRUE))
  run("lift", "checkpoints_kg", shQuote("Barbell Back Squat"), shQuote("Front Squat"), "--reason", shQuote("the quest moved"))
  after <- readLines(goals)
  changed <- which(before != after)
  expect_length(changed, 1)
  expect_match(after[changed], '"Front Squat": \\[\\{date: 2030-03-31, value: 115\\}, \\{date: 2030-06-30, value: 125\\}\\]')
  l <- read.csv(log)
  expect_equal(l$goal, "strength.checkpoints_kg")
  expect_equal(c(l$old, l$new), c("Barbell Back Squat", "Front Squat"))
  # Refused: a lift not there, a lift already there, another mapping; nothing written
  expect_equal(attr(run("lift", "checkpoints_kg", shQuote("Nope"), "X", "--reason", "x"), "status"), 1L)
  expect_equal(attr(run("lift", "checkpoints_kg", shQuote("Front Squat"), shQuote("Front Squat"), "--reason", "x"), "status"), 1L)
  expect_equal(attr(run("lift", "targets_kg", "Squat", "X", "--reason", "x"), "status"), 2L)
  expect_identical(readLines(goals), after)
  expect_equal(nrow(read.csv(log)), 1)
})

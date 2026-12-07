# Milestone 2.1: Goal setting, step 1: any value in goals.yml set and logged
# (python/goals_update.py set / accept), and the build's guard against an
# edit not logged (check_goals_logged(), R/plan_config.R).

source(testthat::test_path("..", "..", "R", "plan_config.R"))

goal_run <- function(root, goals, log) {
  function(...) suppressWarnings(system2("uv", c("run", "--quiet", "--project", shQuote(root),
                                                 shQuote(file.path(root, "python", "goals_update.py")),
                                                 "--goals", shQuote(goals), "--log", shQuote(log), ...),
                                         stdout = TRUE, stderr = TRUE))
}

test_that("set changes one value on its own line, keeps the rest as written, and logs it", {
  testthat::skip_if(Sys.which("uv") == "", "no uv")
  root <- normalizePath(testthat::test_path("..", ".."))
  dir <- withr::local_tempdir()
  goals <- file.path(dir, "goals.yml"); log <- file.path(dir, "goal_log.csv")
  snap <- file.path(dir, "goals.logged.yml")
  file.copy(file.path(root, "config", "goals.example.yml"), goals)
  run <- goal_run(root, goals, log)
  # No snapshot yet: refused until the first one is taken (a log row)
  expect_equal(attr(run("set", "weight_goal.target_kg", "79", "--reason", "x"), "status"), 1L)
  run("accept", "--reason", shQuote("the first snapshot"))
  expect_true(file.exists(snap))
  expect_equal(read.csv(log)$new, "the first snapshot")
  before <- readLines(goals)
  # A scalar on its line; an entry of a flow mapping; a range; a new flow entry
  run("set", "weight_goal.target_kg", "79", "--reason", "a")
  run("set", "strength.targets_kg.Bench", "102.5", "--reason", "b")
  run("set", shQuote("strength.targets_kg.Deadlift and hinge"), shQuote("[175, 180]"), "--reason", "c")
  run("set", shQuote("strength.checkpoints_kg.Barbell Bench Press"), shQuote("[{date: 2030-03-31, value: 95}]"),
      "--reason", "d")
  after <- readLines(goals)
  expect_equal(length(after), length(before))
  expect_equal(sum(before != after), 3)                     # three lines: target_kg, targets_kg, checkpoints_kg
  expect_match(after[grepl("^\\s+targets_kg:", after)],
               '^\\s+targets_kg: \\{Bench: 102.5, Squat: 140, "Deadlift and hinge": \\[175, 180\\]\\}\\s+# heavy single on the bar$')
  g <- yaml::read_yaml(goals)
  expect_equal(g$weight_goal$target_kg, 79)
  expect_equal(g$strength$checkpoints_kg$`Barbell Bench Press`[[1]]$value, 95)
  l <- read.csv(log)
  expect_equal(l$goal[-1], c("weight_goal.target_kg", "strength.targets_kg.Bench",
                             "strength.targets_kg.Deadlift and hinge", "strength.checkpoints_kg.Barbell Bench Press"))
  expect_equal(l$old[2:4], c("75", "100", "[170, 175]"))
  expect_equal(l$new[4], "[175, 180]")
  expect_equal(readLines(snap), after)                      # the snapshot follows each logged change
  # Refused, nothing written: a whole mapping, a key not there, the same value, no reason
  n <- nrow(read.csv(log))
  expect_equal(attr(run("set", "strength.targets_kg", "1", "--reason", "x"), "status"), 1L)
  expect_equal(attr(run("set", "strength.nope.x", "1", "--reason", "x"), "status"), 1L)
  expect_equal(attr(run("set", "weight_goal.target_kg", "79", "--reason", "x"), "status"), 1L)
  expect_equal(attr(run("set", "weight_goal.target_kg", "80", "--reason", shQuote(" ")), "status"), 2L)
  expect_identical(readLines(goals), after)
  expect_equal(nrow(read.csv(log)), n)
})

test_that("an edit by hand: every change refused until accepted, then logged old and new; the build's guard agrees", {
  testthat::skip_if(Sys.which("uv") == "", "no uv")
  root <- normalizePath(testthat::test_path("..", ".."))
  dir <- withr::local_tempdir()
  goals <- file.path(dir, "goals.yml"); log <- file.path(dir, "goal_log.csv")
  file.copy(file.path(root, "config", "goals.example.yml"), goals)
  run <- goal_run(root, goals, log)
  # Without a log: nothing to guard (the demo, a fresh clone)
  expect_length(check_goals_logged(goals), 0)
  run("accept", "--reason", shQuote("the first snapshot"))
  expect_length(check_goals_logged(goals), 0)
  # A comment or the layout changed: not a change
  writeLines(c("# a note", readLines(goals)), goals)
  expect_length(check_goals_logged(goals), 0)
  # A value changed by hand: the build stops, naming it; the updater refuses
  txt <- readLines(goals)
  txt <- sub("^(\\s+protein_g_per_day:) [0-9]+", "\\1 999", txt)
  writeLines(txt, goals)
  expect_error(check_goals_logged(goals), "changed without a log entry \\(nutrition.protein_g_per_day\\)")
  expect_equal(attr(run("set", "weight_goal.target_kg", "79", "--reason", "x"), "status"), 1L)
  run("accept", "--reason", shQuote("more protein"))
  l <- read.csv(log)
  expect_equal(tail(l$goal, 1), "nutrition.protein_g_per_day")
  expect_equal(tail(l$new, 1), "999"); expect_equal(tail(l$reason, 1), "more protein")
  expect_length(check_goals_logged(goals), 0)
  # A log without a snapshot: the build says how to take one
  file.remove(file.path(dir, "goals.logged.yml"))
  expect_error(check_goals_logged(goals), "no snapshot yet")
})

test_that("differences are named by path; lists count as a whole", {
  a <- list(x = list(y = 1, z = c(1, 2)), w = "a")
  expect_length(goals_differences(a, a), 0)
  expect_equal(goals_differences(a, list(x = list(y = 2, z = c(1, 3)), w = "a")), c("x.y", "x.z"))
  expect_equal(goals_differences(a, c(a, list(v = 1))), "v")
})

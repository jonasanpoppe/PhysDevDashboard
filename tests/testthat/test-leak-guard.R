# The leak guard (tools/check_leaks.py) on a throwaway repository with
# invented private files: a word from a real config, a secret in .env, a
# force-added config file, coordinates next to a private climb, a name from
# config/leak_guard.csv, an allowed word, a session link, and the pre-push
# hook's mode. HOME points at an empty folder, so the guard never reads this
# machine's token files; what it finds by itself (user and host name, the
# tailnet) only adds needles that the invented commits don't contain.

skip_if_not(nzchar(Sys.which("uv")) && nzchar(Sys.which("git")), "needs uv and git")

guard <- normalizePath(testthat::test_path("..", "..", "tools", "check_leaks.py"))
root  <- withr::local_tempdir()
home  <- file.path(root, "home")
repo  <- file.path(root, "work")
dir.create(home)

run <- function(cmd, args, input = NULL, env = character()) {
  out <- suppressWarnings(system2(cmd, shQuote(args), stdout = TRUE, stderr = TRUE,
                                  input = input, env = env))
  list(status = attr(out, "status") %||% 0L, text = paste(out, collapse = "\n"))
}
git <- function(...) {
  r <- run("git", c("-C", repo, ...))
  if (r$status != 0) stop("git ", paste(c(...), collapse = " "), ": ", r$text)
  r$text
}
write <- function(path, lines) {
  dir.create(dirname(file.path(repo, path)), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file.path(repo, path))
}
# Runs the guard from inside the repository, as the hook does
check <- function(args = c("origin/main..HEAD"), input = NULL) {
  withr::with_dir(repo, run("uv", c("run", "--quiet", "--no-project", guard, args),
                            input = input, env = paste0("HOME=", shQuote(home))))
}
# A branch from main with one commit that adds `lines` to `path`
commit_on_branch <- function(branch, path, lines, message = "Add notes") {
  git("checkout", "-q", "-B", branch, "main")
  write(path, lines)
  git("add", "-f", path)
  git("commit", "-q", "-m", message)
}

run("git", c("init", "-q", "--bare", "-b", "main", file.path(root, "remote.git")))
run("git", c("init", "-q", "-b", "main", repo))
git("config", "user.name", "Tester")
git("config", "user.email", "12345+tester@users.noreply.github.com")
git("config", "commit.gpgsign", "false")
write(".gitignore", c("config/*", "!config/*.example.*", "private/*", ".env", "data/"))
write("README.md", "A public readme about rides, climbs and lifting.")
write("config/climbs.example.csv", c("name,start_lat,start_lon", "Example hill,45.0000,-30.0000"))
git("add", ".")
git("commit", "-q", "-m", "Public base")
git("remote", "add", "origin", file.path(root, "remote.git"))
git("push", "-q", "origin", "main")

# The private side: invented, at open sea like the demo's climbs
write("config/climbs.csv", c("name,start_lat,start_lon", "Zorbleberg,40.1234,-40.5678"))
write("config/goals.yml", "note: the Allowedword plan")
write("config/leak_guard.csv", c("kind,value,note",
                                 "identifier,Quentin Testperson,the name",
                                 "allow,Allowedword,a false alarm"))
write(".env", "API_KEY=s3cr3t-value-for-tests")

test_that("a commit with nothing private passes", {
  commit_on_branch("clean", "notes.md", "More public text about rides.")
  r <- check()
  expect_equal(r$status, 0L)
  expect_match(r$text, "nothing private found")
})

test_that("a word from a real config file stops the push", {
  commit_on_branch("word", "notes.md", "We rode the Zorbleberg today.")
  r <- check()
  expect_equal(r$status, 1L)
  expect_match(r$text, 'notes.md:1  private word: "zorbleberg" \\(in config/climbs.csv\\)')
})

test_that("a secret is found by its value and never printed", {
  commit_on_branch("secret", "settings.R", 'key <- "s3cr3t-value-for-tests"')
  r <- check()
  expect_equal(r$status, 1L)
  expect_match(r$text, "secret: the value of API_KEY in .env")
  expect_no_match(r$text, "s3cr3t", fixed = TRUE)
})

test_that("a file that .gitignore keeps out stops the push, even when forced", {
  commit_on_branch("forced", "data/landing/raw.json", "{}")   # commit_on_branch adds with -f
  r <- check()
  expect_equal(r$status, 1L)
  expect_match(r$text, "data/landing/raw.json  ignored path")
})

test_that("coordinates near a private climb, names and session links are found", {
  link <- paste0("https://claude.ai/code/", "session_abc123")   # in two parts, or the guard stops this file
  commit_on_branch("place", "climbs.csv", "Hill,40.1301,-40.5602",
                   message = paste0("Thanks Quentin Testperson\n\n", link))
  r <- check()
  expect_equal(r$status, 1L)
  expect_match(r$text, "place: coordinates near one of your climbs")
  expect_match(r$text, 'message  identifier: "Quentin Testperson"')
  expect_match(r$text, "session link")
})

test_that("an allowed word passes", {
  commit_on_branch("allowed", "notes.md", "The Allowedword is fine in public.")
  expect_equal(check()$status, 0L)
})

test_that("--text checks text bound elsewhere, such as a pull request's description", {
  body <- file.path(root, "pr.md")
  writeLines(c("## Summary", "A ride up the Zorbleberg."), body)
  r <- check(c("--text", body))
  expect_equal(r$status, 1L)
  expect_match(r$text, 'pr.md:2  private word: "zorbleberg"')
})

test_that("as the pre-push hook, it checks what the remote doesn't have yet", {
  commit_on_branch("hook", "notes.md", "Zorbleberg again.")
  sha <- git("rev-parse", "HEAD")
  push <- paste("refs/heads/hook", sha, "refs/heads/hook", strrep("0", 40))
  r <- check(c("--pre-push", "origin", file.path(root, "remote.git")), input = push)
  expect_equal(r$status, 1L)
  expect_match(r$text, "1 finding\\(s\\) in 1 commit\\(s\\)")
  # A deletion pushes nothing
  r <- check(c("--pre-push", "origin", file.path(root, "remote.git")),
             input = paste("(delete)", strrep("0", 40), "refs/heads/old", sha))
  expect_equal(r$status, 0L)
})

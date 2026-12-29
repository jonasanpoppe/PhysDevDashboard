# The cycle in PhysDevDashboard

**When.** The owner starts one; most changes don't need it. It fits a change to a number
the app shows, to the pipeline, or to how private data is kept out of the repo. A
label, a colour or a layout goes the usual way.

**Private data.** The repo is public. Plans, audits and reviews are in `private/review-cycle/`
and may name personal values; code, tests, docs, branch names, commit messages and pull
requests may not. Gemini audits and reviews, so the plan, the change and the re-run output
go to Google: the owner's choice, 25 Dec 2026 (`external`). The leak guard runs first; if it
stops one, fix the text and never send it another way. It does not see personal numbers, so
name one in a plan only where the plan needs it. Secrets never go in a plan.

**The worktree** has no personal data, config or secrets: build and test on the fixtures.
Golden tests skip there. If "done" needs the real data, write in the plan which command
the architect runs in the main checkout, and only read there.

**Start.** Read ROADMAP.md, and the milestone's plan in `private/`. The plan names the milestone.

**Commits.** Starting a cycle is the owner's go for commits on `cycle/<topic>` only, never
for a push.

**Merge**, only after a yes: not into `main` here, but as a pull request, the usual way.
Push from the main checkout, so that the guard sees the private files; run
`just leaks --text` on the pull request's text first. The owner merges it.
`cycle end <topic>` keeps the branch until then.

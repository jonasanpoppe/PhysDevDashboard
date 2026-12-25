- Rules: CLAUDE.md, and ROADMAP.md's checklist for every PR. The repo is public: no personal
  value in code, tests, docs or commit messages, even if the plan names one. Invent the
  values in tests.
- The worktree has synthetic data only: `just build-fixture`, then `just test`. Do not fetch,
  back up, restart the app, or run `just build`; do not open the main checkout's `data/`,
  `db/`, `config/`, `private/` or `.env`. Your plan and report are the exception.
- In R use `%>%`, not `|>`.
- A new number that two views show needs a check in `R/consistency.R`.
- Never use `--no-verify`, and never push.

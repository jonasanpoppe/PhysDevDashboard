# Architecture

How the project is built **today**: the tools, how data flows from the APIs
to the app, and the conventions each layer follows. ROADMAP.md holds the
plan and the milestones; `docs/sources.md` holds the per-source details
(system of record, landing paths, day convention).

## Data flow

```
 Strava API ─┐                                      config/*.yml, *.csv
 Garmin API ─┼─ python/ (uv) ─▶ data/landing/<source>/      │
 exports ────┘   writes files     raw files, never edited    │
 (MacroFactor,    MacroFactor's by       │                   │
  Fitbit Takeout,  rclone, from Drive    │                   │
  Garmin export)                         ▼                   ▼
                     SQL staging, R marts and analysis, run by targets (_targets.R)
                                         │  the only writer
                                         ▼
                                   db/health.db (DuckDB)
                                         │  read-only, one connection per query
                                         ▼
                                  app/ (Shiny + bslib)
                                         │
                       localhost:3838 ───┴─── Tailscale (tailnet only)
```

Three rules hold the flow together:

1. **Raw files are the truth.** Python and manual exports only add files to
   `data/landing/`. Nothing edits them; the database can always be rebuilt.
2. **One writer.** Only the R pipeline writes `db/health.db`. Python never
   touches it; the app only reads it.
3. **Days are local dates; sleep belongs to the wake-up day.** Conversion
   happens in staging (see `docs/sources.md`).

## Tools

| Layer | Tool | Role here |
|---|---|---|
| Fetching | Python 3.12 via `uv` (`httpx`, `garminconnect`, `fitdecode`) | `python/fetch_*.py` write JSON to `data/landing/`; `python/extract_garmin_monitoring_hr.py` reads FIT files from the Garmin export; `rclone` copies MacroFactor's exports from a Google Drive folder unchanged (`just fetch-macrofactor`, docs/sources.md). Dependencies in `pyproject.toml`, locked in `uv.lock`; the interpreter is uv's own (`.python-version`), never an active conda environment's |
| Pipeline | R 4.6 + `targets` | `_targets.R` lists every step; only changed inputs are rebuilt |
| R packages | `renv` | Versions locked in `renv.lock`; `renv::snapshot()` after adding a package |
| Database | DuckDB (R package `duckdb`) | One file, `db/health.db`. R's duckdb version decides the file format; every other reader must be the same version or newer |
| App | Shiny + `bslib` | `app/`, one module per view |
| Charts | `ggplot2` with `R/theme_physdev.R` | Static for now |
| Tests | `testthat` | `tests/testthat/`, synthetic data only |
| Task runner | `just` | The entry point for everything; see below |
| Backups | `restic` to an S3-compatible bucket | Encrypted snapshots of `data/`, `config/`, `private/`, `.env` |
| Remote access | Tailscale (`tailscale serve`) | The app on the tailnet only; never `funnel` |
| Running it | systemd user units (`tools/systemd/`) | The app as a service; the weekly routine on a timer (see "Running it") |
| Leak guard | Python (standard library) in a git pre-push hook | `tools/check_leaks.py` checks every push for private data (see "Secrets and private data") |

## Commands

`just --list` prints every recipe with what it does; the justfile is the one
place they are defined. The everyday ones: `doctor` (tools, secrets, personal
config and that the plan's config agrees with itself), `fetch`, `build`,
`test`, `app`, `backup`; with the app as a service, `app-restart`,
`service-status` and `weekly`.

## Environment

Everything lives inside WSL2's Linux filesystem, never under `/mnt/c`: file
locks across the Windows/WSL boundary are unreliable and I/O is slow.

## Running it

The app and the weekly routine run as systemd user units of this user
(`tools/systemd/`). `just service-install` puts them in place, once per
machine; `just service-remove` takes them out again.

- **`pdd-app.service`** runs `just app`. It restarts itself after a crash
  and, with linger on (the install turns it on), starts when WSL starts.
  Its log: `journalctl --user -u pdd-app`. R code loads at start, so after
  a change to `R/` or `app/`: `just app-restart`. The CSS is read live, and
  the data follows a rebuild by itself (see "The app").
- **`pdd-weekly.timer`** starts `just weekly` on Monday at 04:00, so
  Sunday's training is in, or as soon as WSL runs again after a missed
  Monday: fetch, build, backup, a restore test every 28 days, doctor; a
  log per run in `logs/` (gitignored). It builds only on `main` with nothing uncommitted (a build from a work
  branch could write tables the running app doesn't know), then restarts
  the app, so the app runs the code that built the database. A failed step
  (Garmin asking for a new login, say) doesn't stop the others; `just
  service-status` shows how the last run ended.
- **WSL has to keep running.** systemd services don't keep a WSL instance
  alive: WSL stops it once its last terminal has been closed for
  `instanceIdleTimeout` (`[general]` in `%UserProfile%\.wslconfig`,
  default 15 s), and the services with it; `-1` turns that off. After a
  Windows restart, WSL starts with the first terminal, or with a task at
  logon.

## Repository layout

```
python/            fetchers (write files only)
data/landing/      raw files per source (gitignored): garmin/ strava/ macrofactor/ fitbit/ garmin_export/
R/                 marts, analysis and plot functions; sourced by _targets.R
sql/               staging/, checks/ and marts/: plain SQL, run by R/run_sql.R
_targets.R         the pipeline
db/                the database (gitignored, disposable)
app/               app.R, db.R, modules/<view>.R
config/            personal config (gitignored); *.example.* twins committed (see "Config")
tests/testthat/    tests
docs/              this file, sources.md
tools/             the leak guard (check_leaks.py, dump_db_text.R) and the git hook that runs it;
                   make_app_manifest.R: the web manifest and its icons;
                   systemd/: the app as a service, the weekly routine's timer (see "Running it")
logs/              the weekly routine's logs (gitignored)
demo/              the public demo: synthetic data generator, demo.db (see "The demo")
app.R              the demo's entry point (Posit Connect Cloud)
private/           private specs and plans (gitignored)
```

## The pipeline

`_targets.R` has seven kinds of target, in this order:

1. **File targets** (`format = "file"`): the landing files and folders. A
   changed file makes its downstream targets rerun; folders that receive new
   files are re-listed on every run.
2. **Staging** (`sql/staging/*.sql`, run by `R/run_sql.R`): read one source
   and write one table per kind of data, prefixed by source (`fitbit_*`,
   `garmin_*`, `strava_*`). The target returns the table as well, so marts
   can depend on it. Two stay in R: MacroFactor (`R/load_macrofactor*.R`;
   DuckDB would need its `excel` extension) and the HR histograms
   (`R/strava_streams.R`, one branch per ride, only new rides).
3. **Data checks** (`sql/checks/`, `run_data_checks()` in `R/run_sql.R`),
   after staging: `expected_columns.sql` is the contract (the columns and
   types the marts read from each source table); `data_checks.sql` stops the
   build on a missing column, a changed type or a duplicate date or ID, and
   warns on values outside a plausible range (kept, listed in the table
   `data_checks`).
4. **Marts** (`sql/marts/*.sql`, or `R/build_*.R` where a mart needs R):
   combine staging outputs into what a view needs, with their own structural
   checks. `sql/marts/vitals_daily.sql` stops on overlapping device eras;
   `sql/marts/device_steps.sql` gives each day to one device (Garmin from
   its first day with steps).
5. **Analysis**: climb matching, effort metrics, the fitness and strength
   models, the Quest Board, relics, roadmap and scenarios.
6. **The consistency check** (`view_checks`, on every build, after every
   target that writes the database): numbers that two tabs show must agree
   (`R/consistency.R`); the build stops when they don't.
7. **Publishing** (`publish_db`, last): the checked database replaces
   `db/health.db` when its content changed (see "The database").

Loading is plain SQL run by DuckDB (`sql/staging`, `sql/marts`); `targets`
keeps the analysis. `R/run_sql.R` runs one file; `{{name}}` placeholders take
landing paths as quoted literals, and a missing or unused name stops the run.
The `.sql` file and its landing files or folders are file targets, so either
change reruns the step. A staging file reads only the fields it lists, so a
new field in an export changes nothing until it is added. A glob that finds
no files stops the build.

DuckDB's `json` and `icu` extensions are not built into R's duckdb: they are
downloaded on first use into `~/.duckdb` (once per machine, once per CI run).

## The database

- One DuckDB file, rebuilt from `data/landing/` by `just build`. Deleting it
  loses nothing.
- DuckDB allows **one read-write process or several read-only ones**, never
  both. The pipeline is the writer; the app opens a read-only connection per
  query and closes it at once, so a running app never blocks a build.
- The pipeline writes every table into a staging file
  (`db/health.db.staging`), runs `view_checks` against it, checkpoints the
  WAL, and publishes onto `db/health.db` via an atomic rename (`publish_db`
  in `_targets.R`, `publish_duckdb()` in `R/run_sql.R`). A running app never
  sees a half-rebuilt database or hits cross-process write locks; a failed
  build leaves `db/health.db` untouched. `view_checks` runs on every build
  and returns the staging file's md5 (`fingerprint_duckdb()`): when it
  changed, `publish_db` runs; when it didn't, `db/health.db` keeps its
  modification time, and the app its cache. `just build-clean` rebuilds the
  staging file from scratch to drop any removed tables while `db/health.db`
  stays live. A build stops and asks for it when `_targets` has records of an
  earlier build but the staging file is missing: `targets` would skip the
  tables it has on record.

## The app

```
app/app.R             page_navbar; sources R/ helpers and modules (local = TRUE)
app/pages.R           app_pages: every page and the navbar tab that holds it
app/db.R              query(sql): read-only connection per query, answers cached until the database
                      file changes; plot_key() for the figures' cache; PDD_DB overrides the path
app/modules/<view>.R  <view>_ui(id) / <view>_server(id)
R/plot_<view>.R       the chart as a plain function, testable without Shiny
```

- A page's module starts when the page is first opened (Home at once), and
  reads its marts once per session. After a rebuild with a session open, a
  page opened for the first time shows the new build while those opened
  before keep the old one (Track record also reads the measured values again
  when you pick another series); a reload brings all pages to the same build.
  `query()` answers from a per-process cache keyed by the database file's
  modification time, so a new session doesn't reopen the database ~55
  times, and a rebuild empties it. Figures are cached app-wide with
  `bindCache(plot_key(input, "<output>"))`: the figure, its module's
  inputs, the session's look and the database's time.
- Phones: sidebars start closed (`sidebar_open`); a dropped connection
  reloads the page when it is visible again (`reconnect_js`), and the tab
  and page live in the URL (`?tab=body&page=weight`), so the reload opens
  where you were. Busy indicators mark a figure while it redraws.
  On phones (< 576 px) a figure has one frame, the card's, with small
  padding (`app_rules()`); Vitals draws one panel a row when its figure is
  under 500 px wide. The app is installable: `app/www/manifest.json`
  and its icons, written from the palette by `tools/make_app_manifest.R`.
  A service worker (`app/www/sw.js`) is there only so Chrome on Android
  offers "Install app": it passes page loads through and stores nothing.
- **Four navbar tabs by kind:** Oath (pills: Quest Board, Reliquary,
  Roadmap, Scenarios), Body (pills: Weight, Strength, Vitals), Engine (its
  own view selector in the sidebar) and Analytics. Home, the Quest Board,
  is the hub: a Today strip (level, the roadmap's current phase and next
  gate), a This week strip (`home_week`, `R/home_week.R`: the week's change
  in trend weight against its plan, the same bar as on Weight; sessions and
  km so far against the week's goals), the quest cards, the relic shelf,
  each linking to its full page, and a Sources strip (below).
  A card shows its number over time against the target (`quest_history`:
  `quest_now()` week by week, so the chart ends on the card's number;
  inline SVG from `R/plot_quests.R`), or one pip per stage; its notes fold
  under Details. From 1400 px wide Home fits one screen: the poster (title,
  Today, main quest, relics) left; This week, the board and the rules right
  (This week sits there, not under Today, because the board column has room
  to spare: under Today Home scrolled at 1400 to 1600 px), three cards a row
  (four from 1800 px), charts sized by the screen's height. On phones This
  week follows Today.
  Statuses override a projection's verdict (`quest_status()`): Preparing
  before `progress_start`, then Met or Missed once a numeric quest's
  deadline has passed (its value that day against the target), and
  Awaiting data while nothing is logged;
  a card whose source is stale reads Provisional (freshness, below).
  A link names a page (`link: {tab}` in `config/oath.yml`); `oath_follow()`
  opens its tab and pill through `app_pages`.
- **Freshness** (`R/freshness.R`, `app/freshness.R`): the build writes
  `data_freshness`, per source (MacroFactor, the lifting log, Garmin,
  Strava) its last refresh (from the newest raw file's name) and its newest
  day with data. `source_freshness()` judges it on the day a page is
  viewed: stale once the refresh is older than the source's
  `freshness: stale_after_days` (`config/app.yml`). Judged on the refresh,
  not the last day, since a week without a ride is not stale data. One
  function for every place that says so: Home's Sources strip, the stamp
  above each page for the sources it reads (`page_sources`,
  `app/pages.R`; a warning when one is stale) and a card's Provisional
  tag. `R/consistency.R` checks the cards and the strip read the same
  refresh.
- Two looks, one per app process, set at start: the oath look, or with
  `PDD_LOOK=corporate` (the demo) the corporate one; no switch
  (`ui_mode()`). Plot functions take the palette as `pal` (`ui_palette()`
  in the app, the oath look by default) and never read a global one
  (`tests/testthat/test-plot-looks.R` checks). Tab and pill names exist in
  both looks (`look_label()`); the corporate look sets `body.pdd-corporate`
  in the browser to show the plain ones.
- A figure's footer is one sentence, what the figure shows, with the rest
  folded under "How to read this", closed by default: `read_footer()`, or
  `read_footer_output()` with `renderUI(read_this(...))` for one built in
  the server (`app/read_this.R`). The same on every page.
- Shared helpers (formatters, the session count) are in `R/common.R`; the
  colours in `R/theme_physdev.R`, which also writes the CSS colour tokens
  that `app/www/oath.css` uses.
- Files are sourced with `local = TRUE`: `runApp()` evaluates `app.R` in its
  own environment, and helpers sourced into the global one can't see it.
- Charts follow the data conventions: one y-axis per panel, a quantity as
  one series coloured by device era (`source_colours()`: a device keeps one
  colour everywhere; in Analytics the era, or `source` in analytics_daily),
  derived values and model outputs labelled as such.

## Testing

- Everything in `tests/testthat/` runs on synthetic data shaped like the real
  files and tables, never on personal data.
- Loaders are tested on small files with the real headers; marts on small
  data frames; plots through `ggplot_build()`; the app through
  `shiny::testServer(shinyAppDir("app"))` against a temporary database.
- Golden tests on real data (`test-golden-*.R`, expected values in
  `private/`) run locally only and skip elsewhere, as does the check that the
  real database's tabs agree.
- The leak guard runs on a throwaway git repository with invented private
  files (`test-leak-guard.R`), with HOME pointed at an empty folder.
- `shinytest2` drives the app in a headless Chrome (`test-app-snapshots.R`):
  snapshots of the rendered pages in both looks (`tests/testthat/_snaps/`)
  and what only a browser runs. A changed page fails with a diff; accept it
  with `testthat::snapshot_accept()`. Skips without Chrome.

## The demo

A public demo of the app on invented data, deployed to Posit Connect Cloud
from the `demo` branch.

- `just build-demo` writes synthetic raw files for every source
  (`demo/make_demo_landing.R`: Fitbit, then Garmin; Strava rides past the
  example climbs, which sit at open sea; the lifting backfill, then MacroFactor) and the example configs into
  `demo/.build/`, and runs the real pipeline there. The result is
  `demo/demo.db`, committed on the `demo` branch only (with
  `manifest.json`). It never reads `data/`, `config/` or `db/`.
- The build is frozen on one day (`PDD_AS_OF`, read by `pdd_as_of()` in
  `R/common.R`), so the plan's year stays in progress.
- `app.R` at the root starts `app/` on `demo/demo.db`, locked to the
  corporate look (`PDD_LOOK`) and without relic art. `just app-demo` runs it locally.
- `manifest.json` (`just demo-manifest`) gives Connect Cloud the R version
  and packages from `renv.lock`; rerun it when the lockfile changes.

## Config

Personal settings live in `config/` (gitignored), each with an invented
`*.example.*` twin that documents every option. One home per fact:

- `goals.yml`: **what you aim for**: the weight goal (target, pause, rate,
  start), sessions a week, lift targets (the heavy single on the bar, per
  group's main lift in `lifts.csv`) and single ratios, km a year, the goal
  ride, the forecast's settings.
- `oath.yml`: **how it is shown and judged**: the Home copy, quests,
  relics, roadmap, deadlines, `adherence_met` (80% counts as met) and the
  scenario assumptions. Its numbers are filled from goals.yml
  (`R/plan_config.R`); text names them as `{weight_goal.target_kg}`.
- `athlete.yml`: zones, the climb matching and power model settings, the
  e1RM method, how variant ratios are measured, and the wrist-against-strap
  calibration (`hr_calibration`).
- `app.yml`: **the app's own choices**: Analytics' presets (a pair of
  variables, the lag, the smoothing; the build checks them against the
  data's variables and stops on one it doesn't have), and the data checks'
  settings (`data_checks`).
- `data_flags_reviewed.csv` (optional): flagged values you reviewed and
  accept as real (date, variable, era, note). Written by hand or by the
  app (Analytics › Data checks, "Accept as real"): the one file the app
  writes; never the database. The demo takes no reviews.
- `goal_log.csv`: **every deliberate change to goals.yml**, append-only
  (date, goal, old, new, reason). Written by `python/goals_update.py`,
  which edits the one line in goals.yml (comments and alignment kept),
  checks that nothing else changed, and logs it; never edited by hand.
  First use: `just ratio-set` sets a lift variant's ratio (`just ratio-add`
  adds one not there yet), after Analytics ›
  "Variant ratios" shows it measured from your sessions (`R/lift_ratios.R`,
  one lift group at a time: the variants in goals.yml and every other lift
  of the group in `lifts.csv` against its main lift, those measured only
  until added to goals.yml; each variant session against the parent's nearest session within
  `strength.ratio_window_days` in athlete.yml, the median and a bootstrap
  interval, offered from `ratio_min_pairs` pairs). The build only measures;
  the ratio used stays the one in goals.yml.
  `just goal-lift` moves a lift's goal (a checkpoint, a single ratio) to
  another lift, its value unchanged (when a quest moves to another lift).
  `just goal-set` sets any value (keys joined by dots, the value as YAML)
  on its own line, logged with a reason. Every change through the updater
  keeps a snapshot, `config/goals.logged.yml` (goals.yml as of its last
  logged change); where a goal log is kept, the build stops when
  goals.yml's values differ from it (`check_goals_logged()`,
  R/plan_config.R), and `just goal-accept` logs such a hand edit, value by
  value, old and new.

**Comparability** (`R/comparability.R`, table `comparability`): every
series that crosses a device, sensor, model or exercise switch, with its
eras and a status: homogenised (the step or ratio, with its interval),
comparable as measured (checked: the step's interval spans zero) or not
comparable (the reason). Each comes from the evidence already built: the
steps at the switch (`vitals_era_steps`, `no_step_ok` in `homogenise_spec`),
the wrist calibration (`hr_wrist_*`), the variant ratios
(`strength_variant_ratios`); the switches with no estimate behind them
(MacroFactor's reset) have a fixed reason there. The build stops when a
series crosses a switch with no rule, so the list can't go stale. Shown in
Analytics › Comparability (`app/modules/comparability.R`): a timeline of
every series' eras coloured by status (`comparability_eras`,
`R/plot_comparability.R`), the table with the reasons, or the wrist
against the strap.

**The forecasts' track record** (`R/backtest.R`, tables
`forecast_backtest`, `forecast_track_record` and
`forecast_backtest_series`): every build refits the strength forecast and
the weight forecast from past dates, with only the data up to each, and
checks them at each horizon against what was measured: the median error,
the bias, how often the outcome fell inside the band (against its nominal
share) and the skill against a naive forecast (the last value carried
forward). Strength covers every lift category with a target, on its main
lift (the plateau curve with that lift's ceiling, or its parent's scaled
by the variant ratio), each round of the history fitted from its own start
(a break of more than `round_gap_days` starts a round); weight is the
recent pace (`trend_rate()`) in a straight line. Each check carries the
target, for the figure; a category with no checks says why. A pair that
doesn't beat the naive forecast, or whose band is far too narrow, is
marked as failing; the forecast itself is not changed. Settings:
`backtest` in `config/app.yml`. Shown in Analytics › Track record
(`app/modules/backtest.R`, figures in `R/plot_backtest.R`): a grid of
every forecast against every horizon, coloured by skill, or one forecast
over time at one horizon, with its target.

**Calibrated bands** (`forecast_calibration`, `calibrated_offsets()`):
from the same checks, how far the outcome fell from the forecast at each
horizon (the quantiles that hold the band's nominal share), interpolated
from zero now and never narrowing further ahead. A model output, labelled
"calibrated by the backtest" wherever it is shown: on Strength's forecast
beside the aptitude band (which says where a lift could top out), with the
dates to a target from it; in the Scenarios, the lift quests' band and the
recent pace's weight range. The weight chip also says when its deadline
lies beyond the longest horizon at which the pace has beaten "no change".

**Target odds** (`forecast_miss_quantiles`, `target_odds()`,
`strength_target_odds`): the same misses kept at every 5% share, per
horizon, and per phase (all checks; those made in a cut or not, from the
trend weight's pace before the origin, `cut_rate_kg_per_week`). The
corrected middle is the curve plus the median miss (`median_offset` in
`forecast_calibration`, the long-dashed line on Strength). `target_odds()`
gives the odds of a number by a date and its inverse (the number reached
with a given probability), read between 5% and 95%; Strength's forecast
table and the Scenarios' lift quests both call it, and `R/consistency.R`
checks they agree. The weight quest's odds (at most the target:
`direction = "down"`) follow the recent pace's path with the plan's pause,
in the Scenarios. Track record shows the median miss in a cut beside the
one outside, as a hint (few rounds).

**Checkpoints** (`checkpoint_list()`, `quest_checkpoints()`, table
`quest_checkpoints`): a lift's stages on the way to its target, on the
bar, in `goals.yml` `strength.checkpoints_kg` (one `{date, value}` or a
list; the target stays in `targets_kg`). The quest card lists each, ticked
when the card's own number reaches it by its date; a Roadmap gate names one
(`checkpoint: <quest id>`, `stage: n`); the Scenarios give the next one
(not met, not past) with its odds by its date (`next_checkpoint()`), and
`R/consistency.R` checks its value is the card's.

**Data checks** (`R/data_flags.R`, tables `data_flags` and
`data_check_series`): every build judges
each sensor reading (scale weight, resting HR, HRV, breathing rate, SpO2,
skin temperature; each device era on its own) against the days within a
window around it: a value many robust SDs from their median is flagged,
with the reason, and never dropped. The robust SD is never under the
series' reading resolution (whole-number readings: 1), so a device that
reads in whole steps still has every day judged. Analytics › Data checks (its own pill,
`app/modules/checks.R`) draws each series with its band of normal values
and the flags marked, and lists them; the build says how many are new.
The pages that show a checked variable say so too: Vitals and Weight ring
its flagged values in their figure (`geom_flag_marks()`) and list each
with its reason under it (`app/flag_notes.R`), from the same `data_flags`.
Intake has a rule of its own (`underreported_intake()`): a day logged at
under a share of the typical intake around it is flagged as underreported
(0 kcal: nothing logged); the Weight page leaves those days out of its
averages and shows what they would be with them, unless a day is accepted
as real. The two pages use the one function, and `R/consistency.R` checks
they count the same days. Steps and sleep have a floor each
(`device_not_worn()`): a day under it says the device was off, not that you
sat still; the Weight page's weekly steps leave those days out, with their
effect shown, and `R/consistency.R` checks the count.

`just doctor` and the start of `just build` stop when a number is written in
both files and differs, a reference leads nowhere, or a plan number is typed
into text instead of named.

## Secrets and private data

- `.env` (chmod 600) holds API and backup credentials; tokens live in the
  home directory (`~/.strava`, `~/.garminconnect`: folders 700, files 600,
  set by the fetchers and checked by `just doctor`).
- `config/` and `private/` are gitignored; each config file has a committed
  `*.example.*` twin with invented values.
- No personal values in code, tests, docs or commit messages.
- **The leak guard** (`tools/check_leaks.py`, run by the pre-push hook in
  `tools/hooks/`; `just hooks` turns it on, once per clone) stops a push
  that carries a secret, a personal identifier, a word of the real config
  files, a place near the real climbs, a real Strava id or a file
  `.gitignore` keeps out; on `demo`, it also reads the text inside
  `demo/demo.db` (`tools/dump_db_text.R`). The full list, and how
  `config/leak_guard.csv` adds names and allows false alarms, is at the top
  of the script. It reads the private files, so it runs here, never in CI;
  `just leaks --worktree` checks uncommitted changes. Values (targets,
  results) are numbers like any other: those stay a review item.
- On GitHub: secret scanning and push protection (provider tokens), Dependabot
  alerts, and version updates for the actions and the Python packages
  (`.github/dependabot.yml`).

## Adding things

**A source:** a fetcher or export drop into `data/landing/<source>/`; a
staging file `sql/staging/<source>_*.sql` writing `<source>_*` tables; a file
target, the `.sql` file target and a `run_sql()` target in `_targets.R`; a section in `docs/sources.md` (system of
record, day convention); a test on a synthetic file.

**A view:** a mart in `sql/marts/<view>.sql` (or `R/build_<view>.R`) with
its structural checks, and every source column it reads added to
`sql/checks/expected_columns.sql`; a plot function in
`R/plot_<view>.R`; a module in `app/modules/<view>.R`, a `nav_panel` in
`app/app.R` (a pill under the tab of its kind) and its line in `app/pages.R`; tests for the mart, the plot and the app.

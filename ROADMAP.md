# Roadmap

A learning project: a personal health data pipeline and Shiny dashboard, built
with the best tool for each layer rather than the most familiar one.

Earlier Claude dashboards (a weight and strength tracker; strength and cycling
projections) were the design reference for which views matter. The Shiny app
has replaced them (Milestone 1.0.7: Scenarios).

## Principles

1. **Vertical slices.** Every milestone after the first ends with something new
   visible in the app. No layer is built ahead of a view that needs it.
2. **Claude drafts, you review, Claude double-checks.** Claude Code writes the
   first version and explains the non-obvious choices. You review it and change
   what you'd do differently. Claude then checks the result (tests, conventions,
   your edits), ideally in a fresh session that didn't write it. The learning
   note in each PR, in your own words, is what makes the review stick.
3. **Raw files are the truth; the database is disposable.** Every source lands
   as dated files that are never edited. The database is rebuilt from them on
   every build.
4. **One writer, one DuckDB version.** Python never writes the database; it only
   writes files. R runs the SQL build and serves the app.
5. **Public repo, private data.** No personal data, values or targets in code,
   tests, docs or commit messages. Personal config (`config/*.yml`,
   `config/*.csv`: goals, zones, bikes, climbs, overrides) is gitignored; each
   file has a committed `*.example.*` twin with invented values.
6. **Keep the old tracker running** until the app covers each of its views.
   Met in Milestone 1.0.7: Scenarios; the old dashboards and `mf_refresh.py`
   are retired.

## Architecture

How it is built today (data flow, tools, layout, the database, the app,
testing, config) is in `docs/architecture.md`, the one description. The
direction: loading is plain SQL run by DuckDB (`sql/staging` →
`sql/marts`), `targets` keeps the analysis (projections, climb matching,
models), and the app stays read-only.

## Data conventions

**Systems of record.** One per kind of data; everything else is deduplicated
against it (match on start time within a tolerance).

| Data | System of record | Notes |
|---|---|---|
| Intake, body weight, lifting sets | MacroFactor export | From its first day on, strength sessions logged elsewhere are ignored |
| Lifting sets before MacroFactor | Strong export, training templates | One-off backfills in MacroFactor's layout; they end where MacroFactor starts |
| Body weight before MacroFactor | Fitbit Takeout | Weigh-ins, used only before MacroFactor's first one, in a labelled series |
| Rides and runs (activities, streams) | Strava | Complete history; never sum rides across sources. intervals.icu is a settings source (HR zones), not a data source |
| Climb efforts | Own matching on Strava GPS streams | Strava segments seed the climb list once; reduced polylines are not enough |
| Sleep, HRV, resting HR | Garmin, via the own fetcher | |
| Steps | The wrist device: Fitbit, then Garmin from its first day with a count | Two eras, never pooled; a homogenised series beside them (the step at the switch, as for the vitals). MacroFactor's steps are not used (no sync = 0) |
| History before the Garmin era | Fitbit Takeout | One-off backfill |
| Session counts | Lifting: the set log (templates, Strong, MacroFactor); BJJ: Strava `Workout` | Strava fills lifting days without logged sets. A kind starts at its first recorded session: before it is "not recorded", not 0 |

**Measurements vs. model outputs.** Scale weight and intake are measurements.
MacroFactor's trend weight and expenditure are model outputs that get
recalculated after past edits and algorithm changes: store them with their
export date and never treat them as measurements. Diff two exports to see how
much past values move.

**What a day is.** One convention for every source: the local calendar date in
the home timezone (set in config). Sleep and overnight HRV belong to the date
you wake up. Store UTC timestamps next to the local date. Document each source's
native convention in `docs/sources.md` and convert in staging.

**No silent splicing.** Values from different devices or measurement windows
(Fitbit vs. Garmin; wrist vs. chest-strap HR; morning chest-strap HRV vs.
overnight watch HRV) are never silently put on one scale. Each record carries
its device era, every computation (smoothing, trends, models, data checks)
runs within an era, and models filter on era, not on year. Shown, a quantity
is **one series coloured by era**: each value as its device read it, the
colour saying which, and a note where colours aren't on one scale. Where a
step between eras is estimated, a homogenised series sits beside it: derived,
labelled a model output, coloured by the device each value came from. Where
no correction fixes the difference, the note gives the reason (time in the
plan's bands across heart-rate sensors, `R/wrist_calibration.R`).

**Heart-rate zones.** Two named sets, never mixed: `hr_zones` (descriptive,
from intervals.icu) and `plan_bands` (training-plan compliance). Both are
computed from the same per-activity HR histogram.

**Estimated power** (no power meter) is a physics model for comparing efforts
with each other: directional, with its uncertainty shown in the app. Measured
power and Strava's own estimate stay separate series; heart rate remains the
primary intensity metric.

**Table names.** Source tables carry their source as prefix (`strava_*`,
`garmin_*`), including analysis tables derived from a single source
(`strava_climb_efforts`, `strava_daily_load`).

**Loading in SQL.** Every source is loaded by a staging file in
`sql/staging/`, except MacroFactor (xlsx, in R) and the per-ride HR
histograms (in R, incremental). The analysis stays in `targets`.

## Milestones

A milestone takes as many branches and PRs as it needs. Each heading carries
the milestone's number, its short name (say "Milestone 1.3: Backtest", never
the number alone) and its state, and the line under it lists the PRs that
built it, so every PR can be traced to the milestone it fits. Each PR has a
short note on what you learned.

A milestone's number says which release it belongs to: the release, then
its place in it. v1.0's are 1.0.1 to 1.0.10; from v1.1 on, the release's
major number and a count (v1.1's 1.1 to 1.5, v2.0's 2.1 onwards).

**v1.0** is every milestone done by its own "done when", the app dependable
on a phone, and the release: a README for the public repo (what it is, the
demo, the quick start with `just`), the tag `v1.0` on `main`, the demo
updated. Every milestone was done on 30 Nov 2026; the tag `v1.0` marks
the release. The
always-on machine and new features come after, in v1.x.

### Milestone 1.0.1: Foundations · done

*Learn: Linux filesystem and permissions, `uv`, `just`, `restic`. PRs: #3.*

- Back up `data/` with `restic` before touching anything, and test a restore.
- Move the repo and data into WSL's filesystem; run Claude Code from there.
- Remove SEC-dashboard leftovers (`app.R`, `init_db.R`); fix or remove the
  template `DESCRIPTION` and `NAMESPACE`.
- `.gitignore`: add `*.html`, `*_files/`, `.env`, `config/goals.yml`.
- `config/goals.example.yml` with invented values (committed);
  `config/goals.yml` with real ones (ignored).
- `pyproject.toml` with `uv` for both fetchers (Garmin, Strava); move the
  existing data folders to `data/landing/<source>/` and point fetchers,
  `_targets.R` and the backup check at them.
- `justfile` with `doctor` (tool versions, including DuckDB), `fetch`, `build`,
  `build-fixture`, `test`, `app`.
- Synthetic fixture: a script generates a fake MacroFactor export with the real
  sheet and column structure and invented values, in `fixtures/`.
- `CLAUDE.md` with the principles and data conventions above, so every Claude
  Code session follows them.

**Done when:** a fresh clone runs `just doctor && just build-fixture && just test`
green without any real data.

### Milestone 1.0.2: Weigh-in · done

*Slice: weight vs. plan.*

*Learn: SQL layering, loading files with DuckDB, GitHub Actions. PRs: #9.*

- Drop each MacroFactor export, unchanged, into
  `data/landing/macrofactor/<export-date>/`.
- Load sheets with DuckDB's `read_xlsx`; fall back to Python only if the layout
  fights it.
- `sql/staging/` and `sql/marts/mart_weight.sql`: scale weight and intake as
  measurements; trend weight and expenditure as model outputs with export date.
- SQL data checks: expected columns present (catches export format changes), no
  duplicate dates, plausible ranges.
- Shiny module: weight against the planned rate and checkpoints from
  `config/goals.yml`.
- GitHub Actions runs `just test` on the fixture for every PR.

**Done when:** dropping a new export and running `just build` updates the view,
and CI is green.

### Milestone 1.0.3: Strength gate · done

*Slice: strength, golden-tested against the reference.*

*Learn: SQL window functions, golden testing. PRs: #7, #10, #12, #22, #23.*

- Copy the reference implementation (`mf_refresh.py`) into `reference/`. Freeze
  one real export in `data/golden/` (local only) and run the reference on it to
  produce the expected output.
- `seeds/exercises.csv`: map MacroFactor exercise names to canonical lifts, so a
  rename doesn't break a series.
- Set-level e1RM in SQL: Wathen (1994), 100 × load / (48.8 + 53.8 ×
  e^(−0.075 × (reps + RIR))), with load = bar + machine base weight, or
  bodyweight − assistance for assisted lifts. Standard and Failure sets only,
  RIR ≤ 3. Session bests with window functions. (The R version is
  `R/e1rm.R`.)
- Golden test (local only, skipped in CI) against the reference output;
  synthetic tests run everywhere.
- Shiny module: e1RM per canonical lift against targets from config.
- Lifting history from before MacroFactor (one-off backfills in its layout),
  stacked with one e1RM rule; corrections as overrides, never in raw files.
- Forecast per main lift: a plateau curve with ceiling = aptitude × an elite
  line (fat-free mass per cm), fitted on months spent training the lift;
  dates to targets with a p10–p90 band, and loads actually lifted ("on the
  bar") against thresholds. All in plain R functions with golden tests.

**Done when:** the golden test matches to within rounding. If it doesn't, stop
and resolve the difference before anything else.

### Milestone 1.0.4: Rides · done

*Learn: REST APIs, incremental pulls, timezones. PRs: #10.*

- Strava is the system of record. The fetcher writes one JSON file per
  activity to `data/landing/strava/`, fetching only what is new.
- Staging converts timestamps to UTC plus local date.
- Test: a ride present in two sources counts once.
- Shiny module: distance year-to-date against the annual target from config;
  best rides.

**Done when:** a new ride appears after `just fetch && just build`.

### Milestone 1.0.5: Climbs · done

*Slice: climbs (OAuth2).*

*Learn: OAuth2 authorization-code flow, refresh tokens, rate limits. PRs: #6.*

- Register a Strava API app; run the authorization-code flow once, then refresh
  tokens automatically.
- Store tokens in a file with `chmod 600`, outside the repo.
- Climb library in `config/climbs.csv`, seeded once from Strava segments and
  reviewed by hand.
- Own climb matching on full GPS streams; effort metrics and a status per
  effort (clean or with stops), with manual overrides.
- Power model per effort (estimate, see data conventions).
- Later: fill each climb's surface (cobbles, part cobbles, asphalt) by
  matching the climb library against an external climb database such as
  Climbfinder, instead of by hand. Check its terms of use before any
  automated access; until then the surface stays empty and the power model
  says which rolling resistance it assumed.
- Golden tests on known efforts (local only, skipped in CI).
- Shiny module: climb record.

**Done when:** an expired token refreshes without manual steps, and the
golden tests pass.

### Milestone 1.0.6: Recovery · done

*Slice: recovery and history.*

*Learn: messy bulk exports, one-off backfills, Parquet. PRs: #4, #12, #18.*

- Convert the Fitbit Takeout once to Parquet in `data/landing/fitbit/` with the
  existing R loaders; never rebuilt after that.
- Garmin wellness via the existing fetcher.
- Apply the day convention to sleep and HRV.
- Shiny module (Vitals, built early, right after M1): resting HR, HRV against
  its baseline band, sleep, breathing rate, SpO2, skin temperature, with device
  eras as separate series and the device switch visible.

**Done when:** the old loaders in `_targets.R` are gone.

### Milestone 1.0.7: Scenarios · done

*Learn: modelling inside an app, `targets` for analysis, `shinytest2`. PRs:
#8, #15, #16, #17.*

- Projection models in R, orchestrated by `targets` (analysis only).
- Scenario inputs: rate of change, target date, adherence.
- `shinytest2` for at least one module.
- Quests: named goals with stages and checkpoints, defined in config (a new
  quest is a config entry, not code). An overview of all quests plus one tab
  each, with each condition checked against what was actually done. Manual
  done flags first; automatic checks once the data is in the database.

**Done when:** the app answers "am I on track?" under adjustable assumptions,
and `mf_refresh.py` and the old Claude dashboards are no longer needed. Met:
the Scenarios tab and the verdicts on Home's cards; what `mf_refresh.py` did
(trend weight, e1RM) is in the app with golden tests.

### Milestone 1.0.8: Remote access · done

*Learn: private networking, services and timers, containers. PRs: #33,
#37 (Tailscale is set up outside the repo).*

- Tailscale for access from your phone; nothing exposed to the public
  internet. Done: the app is served to the tailnet only.
- For v1.0, on this PC: the app as a systemd user service (it restarts by
  itself and starts with WSL), and the weekly update on a timer (fetch,
  build, backup, doctor; a restore test every 28 days). WSL itself runs
  while a terminal is open and starts with the first one after a restart:
  nothing on the Windows side keeps it running. Done: the first weekly run
  on `main` (30 Nov 2026, the timer's unit started ahead of its Sunday)
  fetched, built, restarted the app, backed up and ran the doctor.
- After v1.0: a Dockerfile, and the app on an always-on machine at home.

**Done when:** whenever WSL runs, the app opens on your phone over Tailscale
only, without being started by hand, and the weekly update runs by itself.

### Milestone 1.0.9: Polish · done

*Finishing touches.*

*Learn: design systems, configurable apps. PRs: #15, #19, #24, #26, #27,
#31, #34, #35.*

- Styling: one visual identity across tabs, figures and tables. Done: the
  oath look everywhere, corporate mode as the plain alternative.
- Organisation: four tabs with pills, Home as the hub. Done.
- Two screens at once: the corporate switch per browser session, not for the
  whole app. Done.
- The phone: every figure drawn without a refresh; Weight's tiles two per row.
  Done: the tiles, and Engine's figure that waited for its closed sidebar;
  checked on the phone.
- Integration: modules share selections where it helps. Done: Home's cards
  open their page with the card's selection, and a weekly check row on Home
  (this week's trend weight against its plan, sessions and km), linking to
  Weight and Engine. A date window shared across pages comes after v1.0.
- Customisability: an inventory of what is still decided in code; what you
  would change moves to config. Done: Analytics' presets in `config/app.yml`;
  page starts, Weight's tiles and Engine's order stay in code.

**Done when:** the app looks and behaves as one product, on a laptop and a
phone at once, and what the inventory marks as yours to change is set in
config, not code.

### Milestone 1.0.10: Analytics · done

*Learn: lagged correlation, detrending, homogenising across devices. PRs:
#11, #13, #14.*

- One tab to compare daily variables: over time (up to three series
  stacked), a scatter (X against Y, with a lag and Spearman's rho) and an
  overview of all pairs.
- Smoothing (daily, 7-day, weekly) and detrending, one setting for all views.
- Device eras as separate series, a homogenised series beside them (the step
  at the switch, with its interval), marked as a model.
- Variables and presets in one place (`R/analytics.R`).

**Done when:** any two daily variables can be compared over time and against
each other, with device eras kept apart.

## v1.1: Lose the noise

v1.0 built every view; v1.1 makes the numbers in them trustworthy and the
plan's numbers deliberate. In this order (1.5 whenever you audit, 1.8
alongside 1.6 and 1.7); the small items of Milestone 1.4: Readability ride
along whenever they fit.

### Milestone 1.1: Clean inputs · done

*Learn: data validation, anomaly detection. PRs: #41, #42, #43, #44, #45, #46, #47, #48, #49, #50, #85.*

- A check per source for implausible values and jumps, every build:
  flagged in the database with a reason, overrides in config, raw files
  untouched (builds on `sql/checks/`). A "Data checks" page in Analytics
  lists what is flagged and whether it was accepted; the build says when
  something new is flagged.
- Underreported intake days flagged, not dropped, with their effect on the
  weekly averages shown.
- MacroFactor's expenditure from before its reset, backfilled once and
  labelled as a model output.

**Done when:** every variable a page shows has its anomaly check, and a
flagged value says why on the page that shows it.

### Milestone 1.2: Cross-device · done

*Comparable across devices.*

*Learn: measurement error, calibration. PRs: #52, #53, #54.*

- Heart-rate zones from intervals.icu; the time in each zone made
  comparable across heart-rate sensors.
- Sleep stages homogenised across Fitbit and Garmin, as the vitals and
  steps are: each device era kept, a derived series beside them. Where the
  eras step (REM and awake time, in minutes and as a share), a ratio on the
  log scale; where they don't (total, deep, light), comparable as measured.
- Lift ratios from your own data: each variant against its parent lift
  where both were trained close in time, with an interval, beside the
  planned ratio (a figure in Strength); the config updated only where you
  approve. With them, the homogenised e1RM series cover the variants left
  out so far.

**Done when:** every series that crosses a device or exercise switch is
homogenised with its interval, or marked as not comparable, with the
reason.

### Milestone 1.3: Backtest · next

*The forecasts' track record.*

*Learn: forecast validation, calibration. PRs: #58, #61.*

- The forecasts' track record: the strength and weight forecasts refitted
  from past dates and checked against what happened (error, how often the
  outcome fell inside the band, skill against a naive forecast), so the
  goals review knows which forecasts to trust.
- A band that fails its check gets a band calibrated by the backtest
  beside it, labelled as such, on every page that shows the forecast.

**Done when:** every forecast shows its track record, and one whose band
fails its check shows the calibrated band beside it.

### Milestone 1.4: Readability · done

*Reading the numbers.*

*Learn: presenting uncertainty. PRs: #40, #55, #56, #62, #63, #84.*

- Analytics: one fit per year in the scatter, as an option.
- Home: how fresh each source is, at a glance.
- Long footers folded into "How to read this".
- One look for the app, the corporate look for the demo only (no switch).
- Variant ratios in Analytics, one lift group at a time; watts at the same
  heart rate as a box per season with a dot per week.

**Done when:** a page says how current its numbers are and how to read them
without a wall of text.

### Milestone 1.5: Graph audit

*Learn: reviewing figures, visual design. PRs: #65, #67, #68, #69, #70, #72.*

- An inventory of every figure in the app: its page, what it shows, the
  data behind it, its footer.
- You audit each one: keep, change, move to another page, or drop. The
  changes follow page by page, one PR each; figures in your own style
  (a follow-up from #11) belong here.

**Done when:** every figure has been audited, and the changes the audit
asks for are in.

### Milestone 1.6: Target odds

*Learn: bias correction, probabilistic targets. PRs: #76, #77, #78.*

- The forecast corrected by its typical miss in the backtest, so its
  middle is an honest 50%.
- The odds of a number by a date, and the number that is 50% by a date.
- Progress during a cut compared with outside one, so a stage set during
  a cut expects what a cut allows.

**Done when:** for any lift or the weight, the app gives the corrected
forecast and the odds of a number by a date, from the track record.

### Milestone 1.7: Staged quests

*Learn: multi-stage goals, configurable gates. PRs: #79.*

- A quest can have several stages, each a number by a date, set in
  `config/goals.yml` (one source) and each a gate on the Roadmap.
- The quest card and the Scenarios show the stage you are on and the odds
  of the next.

**Done when:** a quest with stages shows them on its card, in the
Scenarios and on the Roadmap, and the build checks they agree.

### Milestone 1.8: Variant sessions

*Learn: pooling related measurements.*

- A variant's sessions, converted by its ratio, count toward its parent
  lift's forecast fit, labelled, once the ratio is set; the measured
  sessions stay apart.

**Done when:** a lift trained mostly as a variant has a forecast fit
from the converted sessions, with its source shown.

### Milestone 1.9: Goals review

*Learn: goal setting, decision records. PRs: #83.*

- A list generated from `config/goals.yml` (so nothing is missed): every
  number, where it came from, and beside it a proposal with its odds by
  its date (1.6) and stages (1.7). You mark each keep, change or
  placeholder; the changes are written and logged.
- Then what depends on them: the Scenarios follow-ups, the Reliquary's
  defaults checked against the data.
- The year plan as config (`riding.year_plan` in `goals.yml`): its blocks,
  the long rides leading up to the goal ride, and the km a month as a
  guide, not a target. Shown in Engine › Riding › Year plan; the long
  rides are ticked on the Quest Board.

**Done when:** every number in `config/goals.yml` is one you chose on
purpose, with its odds beside it, and the views that judge it agree.

### Milestone 1.10: Target check

*Learn: calibrating goals.*

- Over the year, how many of the targets set at 50% were hit by their
  date: about half means they were set well; nearly all, too easy; almost
  none, too hard. Shown beside the forecasts' track record.

**Done when:** the targets' own hit rate is shown and updates with every
build.

### Milestone 1.11: Drive intake

*Learn: OAuth for a personal app, unattended ingestion. PRs: #71.*

- MacroFactor exports reach the pipeline without a hand on the PC: the
  phone exports into a Google Drive folder, `just fetch-macrofactor`
  copies new files unchanged into landing (rclone, read-only, its own
  Google client), in `just fetch` and the weekly run.
- The weekly run moves to Monday early morning, so a Sunday's training
  and export are in it.

**Done when:** an export made on the phone is in the dashboard after the
next weekly run with no step on the PC, and a broken login shows as a
failed step in the weekly log and in `just doctor`.

## v2.0: Pivot Potentiator

Its other milestones are still being planned; each comes here once agreed.

### Milestone 2.1: Goal setting

*Learn: an audit trail for configuration, guarding a hand-edited file.
PRs: #80.*

- Any value in `goals.yml` set from the command line (`just goal-set`),
  on its own line, logged with a reason in `goal_log.csv`.
- A snapshot of `goals.yml` as of its last logged change; the build stops
  when the file's values differ from it, and `just goal-accept` logs a
  hand edit value by value, old and new.
- A page under Oath, beside Scenarios, that proposes a goal: what it
  takes and its odds from the forecasts, and the `goals.yml` change to
  apply. The app never writes the file.
- Each goal's history shown where the goal is, against the original plan.

**Done when:** a goal can be proposed, judged against your history and the
forecasts, and applied with its reason logged; every goal shows its
history, and nothing in `goals.yml` changes without a log entry.

### Milestone 2.4: Phone

*Learn: measuring a web app as a phone sees it, bslib's layout on small
screens, installable web apps, drawing a figure when it scrolls into view.
PRs: #73, #74, #75, #81.*

- Pill switches measured as a phone (headless Chrome, the phone's width,
  pixel density and a slower CPU) and on the phone itself, before and
  after each change.
- On phones the figure gets the width: one frame around it, small
  padding.
- Installable: a web manifest and a home-screen icon, so the app opens
  full screen.
- Scenarios scrolls through every quest's figure, each drawn when it comes
  into view; the assumptions all in the sidebar, each moving its own
  quest's figure.
- Pill switches without a visible wait: a figure kept when its page is
  shown again, figures at 2x at most, fonts served by the app, a woken
  phone rejoining its session.

**Done when:** a pill switch on the phone shows its page without a visible
wait, a figure uses the phone's width, and both are measured before and
after.

## Checklist for every PR

- Names the milestone it fits, if any, in its description, and adds its
  number to that milestone's PR line above (a commit once the PR is open).
- No personal values in code, tests, docs or commit messages; fixtures are
  synthetic. The pre-push leak guard checks what it can (`just hooks`, once
  per clone; `docs/architecture.md`); values stay a review item.
- No rendered outputs committed.
- Every new source has a system-of-record decision, a day convention, a fixture
  and a data check.

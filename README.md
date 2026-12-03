# PhysDevDashboard

A personal health and training dashboard: weight against a plan, strength,
vitals, cycling and a board of the year's goals, built from my own data
(MacroFactor, Strava, Garmin, Fitbit). R and Shiny for the pipeline and the
app, Python for the fetchers, DuckDB in between. A project to explore R
Shiny, SQL databases and working with AI agents.

**Live demo, on invented data:**
https://01a22304-e1ca-7c9a-ef31-63d76739b3cb.share.connect.posit.cloud/

**Public code, private data.** This repository holds the code, the tests
and example configs with invented values. Personal data, configs and
results never enter it; a pre-push hook checks every push for them.

## What it shows

- **Oath:** the year's goals as a quest board (Home): each goal's number
  now against its target, a chart of the way there and a verdict from the
  scenarios; this week's check; milestones ("relics") and the roadmap.
- **Body:** weight against the plan's pace (MacroFactor's trend, a model
  output, beside the weigh-ins); strength (estimated 1RM, a forecast with
  its band); vitals per device (Fitbit and Garmin, never spliced).
- **Engine:** everything on the bike: estimated power by duration on named
  climbs, the climb record, fitness at the same heart rate, training load,
  distance, time in the plan's heart-rate bands.
- **Analytics:** any two daily variables over time and against each other,
  with a lag, smoothing and detrending.

The public demo shows a plain "corporate" look instead of the themed one.

## How it is built

```
APIs and exports ─▶ python/ (uv) ─▶ data/landing/   raw files, never edited
                                          │
              SQL staging and R marts, run by targets (_targets.R)
                                          ▼
                                db/health.db (DuckDB) ─▶ app/ (Shiny, bslib)
```

The database is rebuilt from the raw files at any time; only the R pipeline
writes it and the app only reads it. A number that two pages show comes
from one function, and the build stops when they disagree. More in
[docs/architecture.md](docs/architecture.md); the plan and its milestones
in [ROADMAP.md](ROADMAP.md); each data source in [docs/sources.md](docs/sources.md).

## Quick start

You need R (its packages come through `renv`), [uv](https://docs.astral.sh/uv/)
and [just](https://github.com/casey/just); Chrome for the browser tests.

```bash
git clone https://github.com/jonasanpoppe/PhysDevDashboard.git
cd PhysDevDashboard
Rscript -e 'renv::restore()'
just doctor        # tools, versions, configs: what is missing and how to add it
just build-demo    # the demo database, from invented data
just app-demo      # the app on it: http://localhost:3839
just test          # the tests, on synthetic data
```

With your own data: copy each `config/*.example.*` to the same name without
`.example` and fill it in; put the API credentials in `.env` (chmod 600:
`STRAVA_CLIENT_ID`, `STRAVA_CLIENT_SECRET`, `GARMIN_EMAIL`,
`GARMIN_PASSWORD`) and your exports under `data/landing/`
([docs/sources.md](docs/sources.md)); then `just fetch`, `just build` and
`just app`. `just --list` shows every command.

## License

MIT, see [LICENSE](LICENSE).

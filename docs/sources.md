# Sources

One section per source: what it is the system of record for, where its raw
files land, and how its native dates map onto the project's day convention.
Every new source gets a section here (see the PR checklist in ROADMAP.md).

## The day convention

- A **day** is the local calendar date in `home_timezone`
  (`config/athlete.yml`). UTC timestamps are kept next to the local date.
- **Sleep and overnight measurements** (sleep, overnight HRV, sleeping
  breathing rate, SpO2, skin temperature) belong to the day you **wake up**.
- When a source already gives one value per night with a wake-up date, that
  date is used as is.
- When a source gives samples during the night, the wake-up day is the local
  date of `local time + 12 h`: everything from noon to noon belongs to the
  morning it ends in.
- A timestamp that *is* a wake-up time is dated by its own local date (adding
  12 h would push a late morning into the next day).
- Nights whose sleep ends after 12:00 local are not moved; the table
  `vitals_late_wakes` lists them for review.

## Device eras

Each record carries the device era it was measured in (`fitbit`, `garmin`;
`fitbit_wrist`, `chest_strap` for heart rate during rides). Eras are set by
source and device, never by date. Shown as one series coloured by era, never
put on one scale silently; a homogenised series is derived and labelled,
beside it (ROADMAP.md, "No silent splicing").

## MacroFactor (export)

- **System of record for:** intake, body weight, lifting sets. Its steps are
  not used: 0 on days without a sync and a changing mix of sources; steps
  come from the device (Fitbit, then Garmin).
- **Landing:** `data/landing/macrofactor/MacroFactor-<YYYYMMDDhhmmss>.<ext>`,
  copied unchanged from a Google Drive folder by `just fetch-macrofactor`
  (in `just fetch` and the weekly run; below), or dropped there by hand. Four kinds share one name pattern: summary `.xlsx`
  (always the full history), quick export `.xlsx` (a food log and a workout
  log for a chosen range), food log `.csv`, workout log `.csv` (the CSVs told
  apart by header, the workbooks by their sheets). The summary comes from the
  newest summary export. The food and workout logs come from all their
  exports, merged per day: an export covers its first to its last day, and
  each day comes from the newest export covering it. A partial export adds
  to the history and never shortens it; an edit or a deletion in a newer
  export replaces that day.
- **Dates:** local calendar dates as logged in the app; no conversion.
- **Model outputs:** trend weight and expenditure are recalculated by
  MacroFactor after edits; store them with the export date.
- **Quirks:** the workout CSV is double-encoded UTF-8 (BOM and text), handled
  in `load_macrofactor_workouts()`.
- **Expenditure before the reset:** a reset of MacroFactor's expenditure
  restarts its estimates; later exports hold them only from the reset on
  (intake and weight keep their history). A summary export from before the
  reset lands once in `data/landing/backfill/`, frozen; only its expenditure
  is read, for the days before the current estimates start
  (`macrofactor_expenditure_backfill`, with its export date). Two runs of a
  model, so two series: Analytics shows "before reset" and "since reset".
  `load_macrofactor_expenditure_backfill()`.

### From the phone, through Google Drive

MacroFactor has no API: an export is a tap in the app, saved into a Google
Drive folder (default `MacroFactor exports`; `MACROFACTOR_DRIVE` in `.env`
names another, as `<remote>:<folder>`). `just fetch-macrofactor` copies new
files from it with [rclone](https://rclone.org): only the export names
(`MacroFactor-*.csv`, `MacroFactor-*.xlsx`), at least 5 minutes old (not
still uploading), and never over a file already in landing. rclone writes
to landing as restic writes the backups: a tool, not a second fetcher.

Set up once:

1. A Google Cloud project of your own, with the Google Drive API enabled,
   and Google Auth Platform in **Personal mode** (one user, you: no app
   verification, and logins don't expire after 7 days as in Testing).
   Personal mode is chosen when the app is first configured; an existing
   app can't switch to it. rclone's shared Google client is being retired,
   so a client of your own is needed.
2. An OAuth client of type **Desktop app**; its ID and secret go to rclone:
   `rclone config create pdd-drive drive scope=drive.readonly client_id=<id> client_secret=<secret>`
   (type it in a terminal, so the secret stays out of logs), then sign in.
   Read-only: the fetch can't change Drive.
3. `just doctor` checks rclone, the remote and that its config file is
   readable by you only. The login lives in rclone's config
   (`~/.config/rclone/`), outside the repo and the backup: signing in again
   restores it.

## Lifting history (one-off backfills)

- **System of record for:** lifting sets before MacroFactor's first day, from
  two sources: training templates (spreadsheets) and the Strong app.
- **Landing:** `data/landing/backfill/`, frozen:
  `drive_templates_workout_log.csv` and `strong_workout_log.csv` (beside
  them, MacroFactor's export from before its expenditure reset, above). Both are
  already converted to MacroFactor's workout-log layout (its 12 columns, names
  and units), followed by provenance columns: source workout and exercise
  name, how the MacroFactor exercise name was chosen, where the RIR came from
  (`RIR Basis`) and how sure the date is (`Date Confidence`, with a window).
- **Conversion rules** (done before landing): effort as RIR = 10 − RPE; AMRAP
  and rep-out sets are failure sets at RIR 0, marked as assumed; assistance
  weights negative, as MacroFactor stores them; template slots that don't say
  which option was done keep a name ending in "(template slot)", so they never
  enter a real lift's series.
- **Loading:** `sql/staging/lifting_history_sets.sql` gives
  `drive_templates_workout_sets` and `strong_workout_sets`; R stacks them with
  `macrofactor_workout_sets` into `lifting_sets` (column `source`), with one
  bodyweight join and one e1RM rule. A duplicate set stops the build.
- **Frozen:** the two CSVs were built once, outside the pipeline, from the
  template sheets and a Strong export, with a hand-made map from source
  exercise names to MacroFactor names; each row's provenance columns say
  where it came from. They are never rebuilt: corrections go in overrides.
- **Dumbbells:** MacroFactor stores the weight of both dumbbells, Strong and
  the templates one (the same curl reads about twice as heavy right after the
  switch). Staging doubles two-dumbbell exercises; `source_weight_kg` keeps the
  logged value. One-dumbbell exercises stay as logged.
- **Overrides:** `config/lifting_overrides.csv` corrects a logged RIR, rep
  count or weight for one set (for example an RPE typo), with the value the
  set must have now, so a stale override stops the build. The raw files stay
  untouched; `override_note` marks the changed sets.

## Strava (API, own fetcher)

- **System of record for:** rides and runs (activities, laps, streams).
- **Landing:** `data/landing/strava/`: activity summaries per fetch, details,
  segments and streams one JSON file per activity.
- **Dates:** `start_date` is UTC; `start_date_local` is local wall time with a
  misleading `Z`. `date` is the date part of `start_date_local`.
- **IDs** are 64-bit integers, stored as text and read exactly (segment effort
  IDs are above 2^53, where a double rounds them).
- **Recording device** (`device_name`) sets the heart-rate era of a ride
  (`hr_device_eras` in `config/athlete.yml`: wrist or chest strap). The
  fitness model uses one era. Time in the plan's bands is one series, each
  ride as its sensor read it and coloured by its era: wrist and strap agree
  in level but the wrist scatters (the calibration, Garmin Connect export
  below), which an offset can't correct.
  Elevation gain also depends on the device (barometric or GPS); the bike
  computer is the reference.

## Weather (Open-Meteo, own fetcher)

- **System of record for:** the weather along each outdoor ride: wind speed,
  direction and gusts at 10 m, temperature, surface pressure, humidity and
  precipitation, hourly. Strava has no weather; its streams say where and
  when, this says the wind there and then. A **model output** (Open-Meteo's
  historical archive, a reanalysis on a grid of about 10–25 km), not a
  measurement: hedges and buildings shelter you from part of it.
- **Landing:** `data/landing/weather/open_meteo/{activity_id}.json`: the
  cells and dates asked for, and the response unchanged.
- **What leaves the machine:** per ride, the grid cells the route passes
  through, rounded to 0.1° (about 10 km), and the UTC dates of the ride from
  the day before (rain before the start wets the roads). No ids, names or
  routes.
- **Dates:** UTC hours (`timezone=GMT`); join on the ride's `start_date` (UTC)
  plus the stream's seconds.
- **Licence:** free for non-commercial use, data under CC BY 4.0: a figure
  that uses it credits "Weather data by Open-Meteo.com".

## Garmin Connect (API, own fetcher)

- **System of record for:** sleep, HRV, resting HR, breathing rate, SpO2, skin
  temperature and steps, from the switch to Garmin onwards (steps: from
  Garmin's first day with a count, the switch day included).
- **Landing:** `data/landing/garmin/<from>_<to>_garmin_api.json`, one record
  per calendar date; overlapping ranges are merged in staging (per field,
  the non-missing value from the fetch with the latest end date). So a repair
  of an older range (`--start`, `--end`) fills only missing fields: a value
  from a file with a later end date stays.
- **Dates:** Garmin's `calendarDate`. Garmin assigns a night to the date you
  wake up, which matches the convention. Sleep start and end are stored as
  UTC and local.
- **Model outputs:** HRV baseline band, HRV status, sleep score, VO2max.

## Garmin Connect (one-off export)

- **Role:** one thing, the watch's all-day heart rate: its daily
  monitoring FIT files (in `DI-Connect-Uploaded-Files/*.zip`), about one
  reading a minute from the wrist, also during rides the bike computer
  records with the chest strap. That makes them the calibration of wrist
  against strap (`R/wrist_calibration.R`). Everything else is not loaded.
- **Landing:** `data/landing/garmin_export/DI_CONNECT/` (the export, never
  changed); `just garmin-monitoring-hr` (`python/extract_garmin_monitoring_hr.py`)
  reads its zips in place and writes
  `data/landing/garmin_monitoring/<first>_<last>_monitoring_hr.csv.gz`
  (time_utc in Unix seconds, hr, the device's FIT product). Once per new
  export.
- **Dates:** `calendarDate`, same convention as the API. Monitoring
  readings: UTC; their 16-bit timestamps are completed from the file's
  last full one.
- **A reading** behaves like an average of the last few minutes: it matches
  the strap's mean over the preceding ~3 minutes best (`strap_window_s` in
  `hr_calibration`, `config/athlete.yml`).
- **Why the rest was dropped:** its `healthStatusData` files are Garmin's Health
  Status: overnight averages of HRV, heart rate, SpO2, skin temperature and
  breathing rate, each with Health Status's own baseline and status. On the
  days both exist, every value matches the API exactly (HRV = last-night
  average, HR = average sleeping HR, not resting HR). The baselines are a
  different Garmin model from the HRV status band.

## Fitbit (Google Takeout, one-off backfill)

- **System of record for:** sleep, HRV, resting HR, breathing rate, SpO2, skin
  temperature and steps, before the switch to Garmin; body weight before MacroFactor's
  first weigh-in.
- **Landing:** `data/landing/fitbit/Takeout/Fitbit/`, frozen.
- **Weight:** `Physical Activity_GoogleData/weight.csv` (grams) and
  `body_fat_*.csv`, read by `sql/staging/fitbit_weight.sql` into
  `fitbit_weight`. Timestamps are real UTC instants; the day is the local date
  in `home_timezone`. Body fat was typed in, so it is an estimate. The derived
  `bodyweight_for_ratios` (R/bodyweight.R) uses these weigh-ins only before
  MacroFactor starts, labelled `fitbit scale` next to `macrofactor trend`, and
  a weight older than 45 days is not used.
- **Dates:** two kinds of file, with different conventions:

  | Files | Timestamp | Wake-up day |
  |---|---|---|
  | `Physical Activity_GoogleData/daily_*.csv` (resting HR, HRV, breathing rate, SpO2, skin temperature) | Date label `YYYY-MM-DDT00:00:00Z`; the `Z` is not a real UTC midnight | The date part. Checked against the per-sample HRV and per-sleep breathing-rate files: they line up with no offset |
  | `heart_rate_variability_*.csv`, `oxygen_saturation_*.csv` (per sample) | Real UTC instants | Local date of `local time + 12 h` |
  | `respiratory_rate_sleep_summary_*.csv` (per sleep, naps included) | Wake-up time, UTC | Local date of the wake-up time |
  | `Global Export Data/sleep-*.json` | `dateOfSleep` | `dateOfSleep` as is |

- **Prefer the daily files** for daily values: they hold one value per night
  for the main sleep. The per-sample and per-sleep files are for detail only;
  averaging them by UTC date mixes two half-nights, and the per-sleep files
  include naps.
- **Quirks:** the per-sleep breathing-rate columns are named "milli breaths
  per minute" but hold breaths per minute. Daily HRV is 0 on nights that were
  recorded but had no usable HRV (non-REM heart rate is normal on those
  rows); staging reads 0 as missing. Skin temperature is an absolute
  nightly value, with Fitbit's 30-day baseline beside it; Garmin gives a
  deviation instead.

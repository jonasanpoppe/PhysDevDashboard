# Task runner for PhysDevDashboard. See ROADMAP.md.
# Recipes: doctor, fetch, build, build-fixture, test, app, backup, weekly, hooks,
# leaks; the app as a service: service-install, service-status, app-restart.
#
# Backups: an encrypted restic repository in a Backblaze B2 bucket, reached
# through B2's S3-compatible API (restic's recommended route for B2).
# Configure in .env (gitignored, chmod 600), with absolute paths:
#
#   RESTIC_REPOSITORY=s3:https://s3.<region>.backblazeb2.com/<bucket>/pha
#   RESTIC_PASSWORD_FILE=/home/<you>/.config/restic/pha.pass
#   AWS_ACCESS_KEY_ID=<B2 keyID, scoped to this bucket>
#   AWS_SECRET_ACCESS_KEY=<B2 applicationKey>
#   AWS_DEFAULT_REGION=<region>
#
# The bucket needs a lifecycle rule that deletes hidden files (restic's S3
# backend only hides what prune removes), or storage grows forever.
#
# The password file is chmod 600, lives outside the repo, and its contents are
# also kept in a password manager. Without it the backup cannot be opened.

set dotenv-load

# Raw data, personal config, private reports and secrets. db/ is rebuilt
# from data/, so it is never backed up.
backup_paths := "data config private CLAUDE.local.md .env"

default:
    @just --list

# Check tools, versions, secrets and personal config
doctor:
    #!/usr/bin/env bash
    set -uo pipefail
    fail=0
    ok()   { printf '  ok    %s\n' "$*"; }
    warn() { printf '  warn  %s\n' "$*"; }
    bad()  { printf '  FAIL  %s\n' "$*"; fail=1; }
    echo "Tools"
    for t in R Rscript uv; do
        command -v "$t" >/dev/null && ok "$t" || bad "$t not found"
    done
    command -v rclone >/dev/null && ok "rclone" || warn "rclone not found (needed for just fetch-macrofactor)"
    # Only needed for backups
    command -v restic >/dev/null && ok "restic" || warn "restic not found (needed for just backup)"
    r_duckdb=$(Rscript -e 'cat(as.character(packageVersion("duckdb")))' 2>/dev/null | tail -n1) \
        && ok "R duckdb $r_duckdb (decides the database file format)" \
        || bad "R package duckdb not installed"
    for p in targets testthat; do
        Rscript -e "quit(status = !requireNamespace('$p', quietly = TRUE))" 2>/dev/null \
            && ok "R $p" || bad "R package $p not installed"
    done
    # Every other DuckDB reader must be the same version as R's or newer
    if command -v duckdb >/dev/null; then
        cli=$(duckdb --version | grep -oE '[0-9]+\.[0-9]+\.[0-9]+' | head -1)
        if [[ "$(printf '%s\n' "$r_duckdb" "$cli" | sort -V | head -1)" == "$r_duckdb" ]]; then
            ok "duckdb CLI $cli"
        else
            bad "duckdb CLI $cli is older than R's $r_duckdb: it can't read the database"
        fi
    else
        warn "duckdb CLI not installed (optional)"
    fi
    uv sync --quiet && ok "Python env in sync (uv.lock)" || bad "uv sync failed"
    echo "Secrets"
    if [[ -f .env ]]; then
        [[ "$(stat -c %a .env)" == 600 ]] && ok ".env (600)" || bad ".env should be chmod 600"
    else
        warn ".env missing (needed for just fetch and just backup)"
    fi
    [[ -f ~/.strava/tokens.json ]] && ok "Strava tokens" \
        || warn "no Strava tokens: uv run python/fetch_strava_api.py auth"
    [[ -f ~/.garminconnect/garmin_tokens.json ]] && ok "Garmin tokens" \
        || warn "no Garmin tokens: the first fetch will ask for a login"
    mf_remote="${MACROFACTOR_DRIVE:-pdd-drive:MacroFactor exports}"; mf_remote="${mf_remote%%:*}:"
    if command -v rclone >/dev/null && rclone listremotes | grep -qx "$mf_remote"; then
        ok "rclone remote $mf_remote (MacroFactor exports)"
        rc=$(rclone config file | tail -n 1)
        [[ "$(stat -c %a "$rc")" == 600 ]] || bad "$rc should be chmod 600"
    else
        warn "no rclone remote $mf_remote: rclone config create ${mf_remote%:} drive scope=drive.readonly"
    fi
    # Tokens grant account access: readable by this user only
    for d in ~/.strava ~/.garminconnect; do
        [[ -d "$d" && "$(stat -c %a "$d")" != 700 ]] && bad "$d should be chmod 700"
    done
    for f in ~/.strava/tokens.json ~/.garminconnect/garmin_tokens.json; do
        [[ -f "$f" && "$(stat -c %a "$f")" != 600 ]] && bad "$f should be chmod 600"
    done
    if [[ "$(git config --get core.hooksPath)" == tools/hooks ]]; then
        ok "pre-push leak guard (just leaks --summary says what it looks for)"
    else
        warn "the pre-push leak guard is off: just hooks"
    fi
    echo "Personal config"
    for ex in config/*.example.*; do
        real="${ex/.example/}"
        [[ -f "$real" ]] && ok "$real" || warn "$real missing: copy $ex and fill it in"
    done
    # One source of truth: oath.yml takes its numbers from goals.yml; a number
    # written in both and differing, or a reference to nothing, fails here
    # (R/plan_config.R). The examples always; the personal files if present.
    echo "Plan config"
    for v in .example ""; do
        o="config/oath$v.yml"; g="config/goals$v.yml"; l="config/lifts$v.csv"
        [[ -f "$o" && -f "$g" && -f "$l" ]] || continue
        out=$(Rscript -e "source('R/common.R'); source('R/plan_config.R'); l <- readr::read_csv('$l', show_col_types = FALSE); \
            p <- check_plan_config(yaml::read_yaml('$o'), resolve_goals(yaml::read_yaml('$g'), l), l); \
            if (nrow(p)) { cat(paste0(p\$where, ': ', p\$problem), sep = '\n'); quit(status = 1) }" 2>&1) \
            && ok "$o agrees with $g" || { bad "$o and $g disagree:"; printf '        %s\n' "$out"; }
    done
    exit $fail

# Fetch new data: Strava (incremental), Garmin (since last fetch with 21d
# overlap, at most 90 days), the weather along new rides (after Strava: it reads the streams),
# and new MacroFactor exports from Google Drive
fetch: fetch-strava fetch-garmin fetch-weather fetch-macrofactor

fetch-strava:
    uv run python/fetch_strava_api.py

fetch-garmin:
    uv run python/fetch_garmin_api.py

# Open-Meteo's hourly weather along each outdoor ride (rounded cells, dates)
fetch-weather:
    uv run python/fetch_weather.py

# New MacroFactor exports from a Google Drive folder, copied unchanged into
# data/landing/macrofactor/ with rclone (an rclone remote, read-only; set up
# once: docs/sources.md, "MacroFactor"). Only files named as MacroFactor names
# its exports, at least 5 minutes old (not still uploading); a file already in
# landing is never overwritten. The folder: MACROFACTOR_DRIVE in .env.
fetch-macrofactor:
    #!/usr/bin/env bash
    set -euo pipefail
    src="${MACROFACTOR_DRIVE:-pdd-drive:MacroFactor exports}"
    remote="${src%%:*}:"
    if ! rclone listremotes | grep -qx "$remote"; then
        echo "no rclone remote ${remote%:}: rclone config create ${remote%:} drive scope=drive.readonly (docs/sources.md)" >&2
        exit 1
    fi
    rc=0
    out=$(rclone copy "$src" data/landing/macrofactor \
        --ignore-existing --min-age 5m --max-depth 1 \
        --include "MacroFactor-*.csv" --include "MacroFactor-*.xlsx" -v 2>&1) || rc=$?
    grep -E 'Copied|ERROR|CRITICAL|NOTICE' <<<"$out" || echo "no new MacroFactor exports in $src"
    exit $rc

# The watch's all-day heart rate from a Garmin export (once per new export):
# the wrist against the chest strap (R/wrist_calibration.R)
garmin-monitoring-hr *args:
    uv run python/extract_garmin_monitoring_hr.py {{args}}

# Rebuild the database from data/landing/ (builds into db/health.db.staging,
# validates, then swaps onto db/health.db atomically if anything changed)
build:
    Rscript -e 'targets::tar_make()'

# Clean rebuild from scratch (drops _targets and staging DB to remove any
# orphaned tables; db/health.db stays live until publish_db succeeds). Also
# when just build says the staging DB is missing.
build-clean:
    rm -rf _targets db/health.db.staging db/health.db.staging.wal
    Rscript -e 'targets::tar_make()'

# Build db/fixture.db from a synthetic MacroFactor export (no personal data)
build-fixture:
    Rscript fixtures/build_fixture.R

# Build demo/demo.db: synthetic raw files and the example configs through the real pipeline (no personal data)
build-demo:
    Rscript demo/build_demo.R

# Write manifest.json for Posit Connect Cloud (rerun after renv.lock changes)
demo-manifest:
    Rscript demo/write_manifest.R

# Start the demo app (demo/demo.db, corporate look) on http://localhost:3839, as Connect Cloud runs it
app-demo:
    Rscript -e 'shiny::runApp(".", port = 3839, launch.browser = FALSE)'

# Start the Shiny app on http://localhost:3838 (reads db/ read-only)
app:
    Rscript -e 'shiny::runApp("app", port = 3838, launch.browser = FALSE)'

# Restart the app service and wait until it answers (after a change to R/ or app/: R code loads at start)
app-restart:
    #!/usr/bin/env bash
    set -uo pipefail
    systemctl --user restart pdd-app
    for i in $(seq 90); do
        curl -fs -o /dev/null http://127.0.0.1:3838/ && { echo "app up after ${i} s"; exit 0; }
        sleep 1
    done
    echo "the app isn't answering after 90 s: journalctl --user -u pdd-app -n 30" >&2
    exit 1

# Install the app as a user service and the weekly routine's timer (tools/systemd/; once per machine, again after a unit changes)
service-install:
    #!/usr/bin/env bash
    set -euo pipefail
    if ! systemctl --user --quiet is-active pdd-app && ss -ltn | grep -q ':3838 '; then
        echo "port 3838 is taken, by an app started by hand? Stop it first (its PID: ss -ltnp | grep 3838)" >&2
        exit 1
    fi
    dir="${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user"
    mkdir -p "$dir"
    for unit in tools/systemd/*.service tools/systemd/*.timer; do
        sed "s|@REPO@|{{justfile_directory()}}|g" "$unit" > "$dir/$(basename "$unit")"
    done
    systemctl --user daemon-reload
    systemctl --user enable pdd-app.service pdd-weekly.timer
    systemctl --user restart pdd-app.service pdd-weekly.timer
    # Linger: this user's services start when WSL starts and keep running with
    # no terminal open. WSL itself must keep running: docs/architecture.md.
    loginctl enable-linger "$USER"
    just service-status

# Whether the app service runs, when the weekly routine runs next, and how its last run ended
service-status:
    #!/usr/bin/env bash
    systemctl --user --no-pager status pdd-app.service | head -n 3
    systemctl --user --no-pager list-timers pdd-weekly.timer
    log=$(ls -t logs/weekly-*.log 2>/dev/null | head -n 1)
    if [[ -n "$log" ]]; then echo "--- $log, the end:"; tail -n 3 "$log"; else echo "no weekly run yet"; fi
    echo "linger: $(loginctl show-user "$USER" -p Linger --value)"

# Undo service-install: stop and remove the units, linger off
service-remove:
    -systemctl --user disable --now pdd-app.service pdd-weekly.timer
    cd "${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user" && rm -f pdd-app.service pdd-weekly.service pdd-weekly.timer
    systemctl --user daemon-reload
    loginctl disable-linger "$USER"

# Set a lift variant's ratio in config/goals.yml and log it with a reason
# (config/goal_log.csv); Analytics > Variant ratios shows the measured ones.
# Example: just ratio-set "Pause Barbell Bench Press" 0.88 "measured, 25 pairs"
ratio-set variant ratio reason:
    uv run python/goals_update.py ratio "{{ variant }}" {{ ratio }} --reason "{{ reason }}"

# Add a lift variant to goals.yml (strength_forecast.variants) with its ratio, logged
# Example: just ratio-add "Hack Squat" squat 1.05 "measured, 8 pairs"
ratio-add variant lift ratio reason:
    uv run python/goals_update.py ratio "{{ variant }}" {{ ratio }} --lift {{ lift }} --reason "{{ reason }}"

# Move a lift's goal to another lift (strength.checkpoints_kg or single_ratio),
# logged in config/goal_log.csv with the reason
# Example: just goal-lift checkpoints_kg "Front Squat" "Barbell Back Squat" "the quest moved"
goal-lift mapping old new reason:
    uv run python/goals_update.py lift {{ mapping }} "{{ old }}" "{{ new }}" --reason "{{ reason }}"

# Set any value in goals.yml (keys joined by dots; the value as YAML), logged with the reason
# Example: just goal-set strength.targets_kg.Bench 132.5 "the goals review"
goal-set path value reason:
    uv run python/goals_update.py set "{{ path }}" '{{ value }}' --reason "{{ reason }}"

# Log a hand edit of goals.yml (each changed value, old and new), or take the first snapshot;
# the build stops on an edit not logged
# Example: just goal-accept "the first snapshot"
goal-accept reason:
    uv run python/goals_update.py accept --reason "{{ reason }}"

# Run the Python fetcher tests
test-python:
    uv run python -m unittest discover -s tests/python -v

# Run the R and Python tests
test:
    Rscript -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'
    just test-python

# Turn on the pre-push leak guard (tools/hooks), once per clone
hooks:
    git config core.hooksPath tools/hooks
    @echo "pre-push leak guard on: tools/check_leaks.py checks every push"

# Look for private data by hand: commits not on origin yet, or --worktree, --text <file>, a range, --demo <rev>, --summary
leaks *args:
    uv run --quiet --no-project tools/check_leaks.py {{ args }}

# Create the restic repository (run once)
backup-init:
    restic init

# Snapshot raw data, goals and secrets, then apply the retention policy
backup:
    #!/usr/bin/env bash
    set -euo pipefail
    paths=()
    for p in {{ backup_paths }}; do
        if [[ -e "$p" ]]; then
            paths+=("$PWD/$p")   # absolute, so restore-test knows where files land
        else
            echo "skip: $p (not found)"
        fi
    done
    restic backup --tag pha "${paths[@]}"
    restic forget --tag pha --keep-last 20 --keep-monthly 24 --prune

# List snapshots
snapshots:
    restic snapshots --tag pha

# Restore data/ from the latest snapshot to a temp dir and compare with the live copy
restore-test:
    #!/usr/bin/env bash
    set -euo pipefail
    tmp="$(mktemp -d)"
    trap 'rm -rf "$tmp"' EXIT
    restic restore latest --tag pha --target "$tmp" --include "$PWD/data"
    if diff -r "$PWD/data" "$tmp$PWD/data"; then
        echo "restore-test: OK, data/ restored identically"
    else
        echo "restore-test: FAILED, see differences above (run 'just backup' first if data/ changed since)" >&2
        exit 1
    fi
    # Once 'just build' exists: build from "$tmp$PWD/data" and compare mart row counts.

# Verify repository structure and re-read a random 5% of stored data
backup-check:
    restic check --read-data-subset=5%

# The weekly routine (pdd-weekly.timer, Monday 04:00): fetch (Strava, Garmin, weather, MacroFactor), build, backup, a restore test every 28 days, doctor
weekly:
    #!/usr/bin/env bash
    # A log per run in logs/ (gitignored). A failed step doesn't stop the
    # others; the run fails if any did. It builds only on main with nothing
    # uncommitted: a build from a work branch could write tables the running
    # app doesn't know. After the build it restarts the app service, so the
    # app runs the code that built the database.
    set -uo pipefail
    mkdir -p logs
    routine() {
        local failed=()
        step() { echo "== $(date '+%F %T') $*"; "$@" || { failed+=("$*"); return 1; }; }
        step just fetch-strava
        step just fetch-garmin
        step just fetch-weather
        step just fetch-macrofactor
        local branch
        branch=$(git rev-parse --abbrev-ref HEAD)
        if [[ "$branch" != main || -n "$(git status --porcelain)" ]]; then
            echo "== build skipped: the working tree is on $branch or has uncommitted files"
            failed+=("build (skipped)")
        elif step just build && systemctl --user --quiet is-active pdd-app; then
            step systemctl --user restart pdd-app
        fi
        step just backup
        local last
        last=$(cat logs/restore-test.last 2>/dev/null || echo 1970-01-01)
        if (( $(date +%s) - $(date -d "$last" +%s) >= 28 * 86400 )); then
            step just restore-test && date +%F > logs/restore-test.last
        fi
        step just doctor
        if (( ${#failed[@]} )); then
            printf '== failed: %s\n' "${failed[@]}"
            return 1
        fi
        echo "== $(date '+%F %T') done"
    }
    routine 2>&1 | tee -a "logs/weekly-$(date +%F).log"
    exit "${PIPESTATUS[0]}"

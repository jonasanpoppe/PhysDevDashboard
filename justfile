# Task runner for PhysDevDashboard. See ROADMAP.md.
# Recipes: doctor, fetch, build, build-fixture, test, app, backup, hooks, leaks.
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

# Fetch new data: Strava (incremental) and Garmin (last 30 days)
fetch: fetch-strava fetch-garmin

fetch-strava:
    uv run python/fetch_strava_api.py

fetch-garmin:
    uv run python/fetch_garmin_api.py

# Rebuild the database from data/landing/ (R loaders in _targets.R for now)
build:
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

# Run the R tests
test:
    Rscript -e 'testthat::test_dir("tests/testthat", stop_on_failure = TRUE)'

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

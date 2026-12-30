"""
Fetch daily wellness data from the Garmin Connect API: RHR, HRV, intensity
minutes, steps and other daily totals, SpO2, breathing rate, sleep and VO2max.

Saves daily JSON files to data/landing/garmin/ for ingestion by the R targets pipeline.
Tokens are cached in ~/.garminconnect/garmin_tokens.json after the first login
(credentials from GARMIN_EMAIL / GARMIN_PASSWORD, or prompted; MFA is prompted).

Usage:
  uv run python/fetch_garmin_api.py                          # since last fetch (with 21d overlap, at most 90 days)
  uv run python/fetch_garmin_api.py --days 30                # explicit rolling window
  uv run python/fetch_garmin_api.py --start 2024-07-20       # from date to yesterday
  uv run python/fetch_garmin_api.py --start 2024-07-20 --end 2025-08-21  # specific range
"""

import argparse
import fcntl
import json
import os
import re
import sys
import time
from datetime import date, datetime, timedelta, timezone
from pathlib import Path
from getpass import getpass

from garminconnect import Garmin, GarminConnectTooManyRequestsError

TOKEN_DIR = Path.home() / ".garminconnect"
OUTPUT_DIR = Path(__file__).resolve().parent.parent / "data" / "landing" / "garmin"
LOCK_FILE = OUTPUT_DIR / ".fetch.lock"
RETRY_WAITS = (60, 180, 600)  # seconds to back off after a rate-limit error
# Re-fetch recent days: on a weekly run each day is fetched about four times, so
# a late watch sync or a field whose call failed is still filled in
DEFAULT_OVERLAP_DAYS = 21
DEFAULT_INITIAL_DAYS = 30     # window when no prior fetch exists
MAX_AUTO_DAYS = 90            # cap automatic gap-bridging; use --start for older backfills
END_DATE_RE = re.compile(r"(\d{4}-\d{2}-\d{2})_garmin_api\.json$")


def write_json(path: Path, data) -> None:
    """Write atomically: a crash leaves either the old file or the new one."""
    tmp = path.with_suffix(path.suffix + ".tmp")
    tmp.write_text(json.dumps(data, indent=2))
    os.replace(tmp, path)


def latest_fetched_date(output_dir: Path) -> date | None:
    """Newest end date across existing *_garmin_api.json files, or None."""
    if not output_dir.exists():
        return None
    dates = []
    for p in output_dir.glob("*_garmin_api.json"):
        m = END_DATE_RE.search(p.name)
        if m:
            try:
                dates.append(date.fromisoformat(m.group(1)))
            except ValueError:
                continue
    return max(dates) if dates else None


def resolve_date_range(
    *,
    start: str | None = None,
    end: str | None = None,
    days: int | None = None,
    today: date | None = None,
    output_dir: Path = OUTPUT_DIR,
    overlap_days: int = DEFAULT_OVERLAP_DAYS,
    initial_days: int = DEFAULT_INITIAL_DAYS,
    max_auto_days: int = MAX_AUTO_DAYS,
) -> tuple[date, date]:
    """Compute inclusive (start_date, end_date).

    Without start or days: from overlap_days before the last fetch's end, at
    most max_auto_days in all. Days between the last fetch and the range that
    the cap leaves out are printed with the command that fetches them: the next
    run starts from this one's end and doesn't return to them.
    """
    today = today or date.today()
    end_date = date.fromisoformat(end) if end else today - timedelta(days=1)
    if start is not None:
        start_date = date.fromisoformat(start)
    elif days is not None:
        if days < 1:
            raise ValueError("--days must be at least 1")
        start_date = end_date - timedelta(days=days - 1)
    else:
        last_end = latest_fetched_date(output_dir)
        if last_end is None:
            start_date = end_date - timedelta(days=initial_days - 1)
        else:
            # Re-fetch overlap_days of the prior range and bridge missed weeks, up to the cap
            anchor = min(last_end, end_date)
            start_date = anchor - timedelta(days=overlap_days - 1)
            earliest = end_date - timedelta(days=max_auto_days - 1)
            if start_date < earliest:
                start_date = earliest
            gap_start, gap_end = last_end + timedelta(days=1), start_date - timedelta(days=1)
            if gap_start <= gap_end:
                print(f"⚠ Not fetched: {gap_start} → {gap_end} (an automatic fetch covers at most "
                      f"{max_auto_days} days). To fetch them:\n"
                      f"  uv run python/fetch_garmin_api.py --start {gap_start} --end {gap_end}")
    if start_date > end_date:
        raise ValueError(f"start date ({start_date}) is after end date ({end_date})")
    return start_date, end_date


def call(fn, *args):
    """Call a Garmin endpoint, backing off and retrying when rate limited.

    Re-raises after the last retry so the day's field is reported, not silently
    left empty.
    """
    for wait in (*RETRY_WAITS, None):
        try:
            return fn(*args)
        except GarminConnectTooManyRequestsError:
            if wait is None:
                raise
            print(f"\n  ⏸ rate limited, waiting {wait}s …", end=" ", flush=True)
            time.sleep(wait)


def lock_token_dir() -> None:
    """Tokens grant account access: keep the folder and its files private to this user.

    Runs on every login, not only when the folder is made: mkdir's mode applies
    to a new folder only, and the library rewrites the token file on refresh.
    """
    TOKEN_DIR.mkdir(mode=0o700, parents=True, exist_ok=True)
    TOKEN_DIR.chmod(0o700)
    for f in TOKEN_DIR.iterdir():
        if f.is_file():
            f.chmod(0o600)


def authenticate(non_interactive: bool = False) -> Garmin:
    """Authenticate with Garmin Connect, reusing saved tokens when possible."""
    lock_token_dir()
    tokenstore = str(TOKEN_DIR)
    try:
        garmin = Garmin()
        garmin.login(tokenstore)
        lock_token_dir()
        print("✓ Authenticated with saved tokens")
        return garmin
    except Exception as e:
        print(f"No usable saved session ({e}) — logging in with credentials.")

    interactive = (not non_interactive) and sys.stdin.isatty()
    email = os.getenv("GARMIN_EMAIL")
    password = os.getenv("GARMIN_PASSWORD")
    if not interactive:
        if not email or not password:
            sys.exit(
                "Garmin saved tokens expired and no interactive terminal is available; "
                "run `just fetch-garmin` in a terminal to sign in."
            )
        def _fail_mfa():
            sys.exit(
                "Garmin login requires MFA in non-interactive mode; "
                "run `just fetch-garmin` in a terminal to refresh tokens."
            )
        prompt_mfa = _fail_mfa
    else:
        email = email or input("Garmin email: ")
        password = password or getpass("Garmin password: ")
        prompt_mfa = lambda: input("Garmin MFA code: ")

    garmin = Garmin(
        email=email,
        password=password,
        prompt_mfa=prompt_mfa,
    )
    garmin.login()

    garmin.client.dump(tokenstore)
    lock_token_dir()
    print(f"✓ Logged in and tokens saved to {TOKEN_DIR}")
    return garmin


def ms_to_utc(ms):
    """Garmin GMT epoch milliseconds -> ISO 8601 UTC string."""
    if ms is None:
        return None
    return datetime.fromtimestamp(ms / 1000, tz=timezone.utc).isoformat()


def ms_to_local(ms):
    """Garmin "local" epoch milliseconds -> ISO 8601 local wall time, no offset.

    Garmin encodes local wall-clock time as if it were UTC, so decoding it as
    UTC gives the local time.
    """
    if ms is None:
        return None
    return datetime.fromtimestamp(ms / 1000, tz=timezone.utc).replace(tzinfo=None).isoformat()


def fetch_day(garmin: Garmin, d: date) -> dict:
    """Fetch all daily wellness metrics for a single date. Returns a flat dict."""
    cdate = d.isoformat()
    record = {"date": cdate, "rhr": None, "hrv": None,
              "im_moderate": None, "im_vigorous": None}

    # ── RHR ──────────────────────────────────────────────────────────────────
    try:
        rhr_resp = call(garmin.get_rhr_day, cdate)
        # Response shape varies; dig into allMetrics or direct fields
        if isinstance(rhr_resp, dict):
            metrics = rhr_resp.get("allMetrics", {}).get("metricsMap", {})
            rhr_entry = metrics.get("WELLNESS_RESTING_HEART_RATE", [{}])
            if rhr_entry and isinstance(rhr_entry, list) and len(rhr_entry) > 0:
                record["rhr"] = rhr_entry[0].get("value")
            # Fallback: direct key
            if record["rhr"] is None:
                record["rhr"] = rhr_resp.get("restingHeartRate")
    except Exception as e:
        print(f"  ⚠ RHR {cdate}: {e}")

    # ── HRV ──────────────────────────────────────────────────────────────────
    try:
        hrv_resp = call(garmin.get_hrv_data, cdate)
        if isinstance(hrv_resp, dict):
            summary = hrv_resp.get("hrvSummary", {})
            if summary:
                baseline = summary.get("baseline") or {}
                record["hrv"] = summary.get("weeklyAvg")
                record["hrv_last_night"] = summary.get("lastNight")
                record["hrv_last_night_avg"] = summary.get("lastNightAvg")
                record["hrv_last_night_5_min_high"] = summary.get("lastNight5MinHigh")
                # Balanced range of the personal baseline (Garmin's green band)
                record["hrv_baseline_low"] = baseline.get("balancedLow")
                record["hrv_baseline_high"] = baseline.get("balancedUpper")
                record["hrv_status"] = summary.get("status")
    except Exception as e:
        print(f"  ⚠ HRV {cdate}: {e}")

    # ── Intensity minutes ────────────────────────────────────────────────────
    # Garmin's "zone minutes": moderate and vigorous minutes for the day.
    # Garmin counts vigorous double toward the weekly goal.
    try:
        im_resp = call(garmin.get_intensity_minutes_data, cdate)
        if isinstance(im_resp, dict):
            record["im_moderate"] = im_resp.get("moderateMinutes")
            record["im_vigorous"] = im_resp.get("vigorousMinutes")
            record["im_week_goal"] = im_resp.get("weekGoal")
    except Exception as e:
        print(f"  ⚠ Intensity minutes {cdate}: {e}")

    # ── Daily summary: steps, distance, floors, calories, SpO2, breathing ───
    try:
        s = call(garmin.get_user_summary, cdate)
        if isinstance(s, dict):
            record["steps"] = s.get("totalSteps")
            record["step_goal"] = s.get("dailyStepGoal")
            record["distance_m"] = s.get("totalDistanceMeters")
            record["floors_ascended"] = s.get("floorsAscended")
            record["kcal_total"] = s.get("totalKilocalories")
            record["kcal_active"] = s.get("activeKilocalories")
            record["kcal_bmr"] = s.get("bmrKilocalories")
            # Whole day (24 h), not just sleep
            record["spo2_avg"] = s.get("averageSpo2")
            record["spo2_lowest"] = s.get("lowestSpo2")
            record["resp_waking_avg"] = s.get("avgWakingRespirationValue")
            record["resp_lowest"] = s.get("lowestRespirationValue")
            record["resp_highest"] = s.get("highestRespirationValue")
    except Exception as e:
        print(f"  ⚠ Summary {cdate}: {e}")

    # ── Sleep ────────────────────────────────────────────────────────────────
    # Garmin assigns a night to the date you wake up (same as our convention).
    try:
        sl = call(garmin.get_sleep_data, cdate)
        dto = (sl or {}).get("dailySleepDTO") or {}
        if dto.get("sleepTimeSeconds") is not None:
            scores = dto.get("sleepScores") or {}
            record["sleep_start_utc"] = ms_to_utc(dto.get("sleepStartTimestampGMT"))
            record["sleep_end_utc"] = ms_to_utc(dto.get("sleepEndTimestampGMT"))
            record["sleep_start_local"] = ms_to_local(dto.get("sleepStartTimestampLocal"))
            record["sleep_end_local"] = ms_to_local(dto.get("sleepEndTimestampLocal"))
            record["sleep_s"] = dto.get("sleepTimeSeconds")
            record["sleep_deep_s"] = dto.get("deepSleepSeconds")
            record["sleep_light_s"] = dto.get("lightSleepSeconds")
            record["sleep_rem_s"] = dto.get("remSleepSeconds")
            record["sleep_awake_s"] = dto.get("awakeSleepSeconds")
            record["sleep_unmeasurable_s"] = dto.get("unmeasurableSleepSeconds")
            record["nap_s"] = dto.get("napTimeSeconds")
            record["sleep_awake_count"] = dto.get("awakeCount")
            record["sleep_score"] = (scores.get("overall") or {}).get("value")
            record["sleep_avg_hr"] = dto.get("avgHeartRate")
            record["sleep_avg_stress"] = dto.get("avgSleepStress")
            record["sleep_spo2_avg"] = dto.get("averageSpO2Value")
            record["sleep_spo2_lowest"] = dto.get("lowestSpO2Value")
            record["sleep_resp_avg"] = dto.get("averageRespirationValue")
            record["sleep_resp_lowest"] = dto.get("lowestRespirationValue")
            record["sleep_resp_highest"] = dto.get("highestRespirationValue")
            record["sleep_skin_temp_dev_c"] = sl.get("avgSkinTempDeviationC")
            record["sleep_restless_moments"] = sl.get("restlessMomentsCount")
    except Exception as e:
        print(f"  ⚠ Sleep {cdate}: {e}")

    # ── VO2max ───────────────────────────────────────────────────────────────
    # Only present on days Garmin produced a new estimate (a qualifying run, or
    # a ride with a power meter), so most days are empty. Garmin model output.
    try:
        mm = call(garmin.get_max_metrics, cdate)
        entry = mm[0] if isinstance(mm, list) and mm else {}
        generic = entry.get("generic") or {}
        cycling = entry.get("cycling") or {}
        record["vo2max"] = generic.get("vo2MaxPreciseValue")
        record["vo2max_cycling"] = cycling.get("vo2MaxPreciseValue")
    except Exception as e:
        print(f"  ⚠ VO2max {cdate}: {e}")

    return record


def has_any_data(record: dict) -> bool:
    return any(v is not None for k, v in record.items()
               if k != "date" and not k.endswith("goal"))


def main():
    parser = argparse.ArgumentParser(description="Fetch Garmin RHR, HRV & intensity minutes")
    parser.add_argument("--start", type=str, default=None,
                        help="Start date (YYYY-MM-DD). Default: 21-day overlap with the last fetch, "
                             "at most 90 days in all.")
    parser.add_argument("--end", type=str, default=None,
                        help="End date (YYYY-MM-DD). Default: yesterday.")
    parser.add_argument("--days", type=int, default=None,
                        help="Number of days ending on --end (overrides automatic overlap).")
    parser.add_argument("--pause", type=float, default=1.0,
                        help="Seconds to wait between days. Default: 1.")
    parser.add_argument("--non-interactive", action="store_true",
                        help="Never prompt for credentials or MFA (for scheduled runs).")
    args = parser.parse_args()

    try:
        start_date, end_date = resolve_date_range(
            start=args.start, end=args.end, days=args.days, output_dir=OUTPUT_DIR
        )
    except ValueError as e:
        sys.exit(f"Invalid date range: {e}")

    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    with open(LOCK_FILE, "w") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            sys.exit("Another Garmin fetch is already running.")
        # Clean up leftovers from any prior crashed write
        for stale in OUTPUT_DIR.glob("*.json.tmp"):
            stale.unlink()

        garmin = authenticate(non_interactive=args.non_interactive)

        total_days = (end_date - start_date).days + 1
        print(f"Fetching {total_days} days: {start_date} → {end_date}")

        records = []
        for i in range(total_days):
            d = start_date + timedelta(days=i)
            print(f"  [{i+1}/{total_days}] {d}", end=" … ")
            record = fetch_day(garmin, d)
            records.append(record)
            has_data = has_any_data(record)
            print("✓" if has_data else "—", flush=True)
            time.sleep(args.pause)

        # Write atomically so a crash never leaves a truncated JSON in landing/
        out_file = OUTPUT_DIR / f"{start_date}_{end_date}_garmin_api.json"
        write_json(out_file, records)

        filled = sum(1 for r in records if has_any_data(r))
        print(f"\n✓ Wrote {len(records)} records ({filled} with data) → {out_file}")


if __name__ == "__main__":
    main()

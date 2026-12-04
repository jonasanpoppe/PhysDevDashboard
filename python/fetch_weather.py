"""
Fetch the hourly weather along each outdoor ride from Open-Meteo's historical
archive (https://open-meteo.com, model reanalysis; free for non-commercial
use, no key): wind speed, direction and gusts at 10 m, temperature, surface
pressure, humidity and
precipitation (rain and snow, mm in the hour). Strava has no weather; its streams give where and when
you rode, this gives the wind there and then.

What leaves the machine: per ride, the grid cells the route passes through,
rounded to GRID_DEG (about 10 km, no finer than the weather model), and the
UTC dates of the ride, from the day before. No activity ids, names or exact routes.

Saves, per ride, data/landing/weather/open_meteo/{activity_id}.json:
  {"cells": [[lat, lon], ...], "dates": [...], "response": [...]}
the response unchanged, one entry per cell in the order of "cells".
Only rides without a file, or whose file lacks a cell, a date or a variable
added since, are requested; just run it again after a crash or
a rate limit (HTTP 429: it stops and says so).

Usage:
  uv run python/fetch_weather.py           # every outdoor ride with a stream
  uv run python/fetch_weather.py --dry-run # count what it would request
"""

import argparse
import json
import os
import sys
import time
from datetime import datetime, timedelta, timezone
from pathlib import Path

import httpx

REPO_DIR = Path(__file__).resolve().parent.parent
STRAVA_DIR = REPO_DIR / "data" / "landing" / "strava"
OUTPUT_DIR = REPO_DIR / "data" / "landing" / "weather" / "open_meteo"
API = "https://archive-api.open-meteo.com/v1/archive"
HOURLY = ["wind_speed_10m", "wind_direction_10m", "wind_gusts_10m",
          "temperature_2m", "surface_pressure", "relative_humidity_2m", "precipitation"]
RIDE_TYPES = {"Ride", "GravelRide", "MountainBikeRide", "EBikeRide"}
GRID_DEG = 0.1
PAUSE_S = 0.5


def log(msg: str) -> None:
    print(f"{datetime.now():%H:%M:%S} {msg}", flush=True)


def write_json(path: Path, data) -> None:
    """Write atomically: a crash leaves either no file or the whole one."""
    tmp = path.with_suffix(path.suffix + ".tmp")
    tmp.write_text(json.dumps(data))
    os.replace(tmp, path)


def cell(x: float) -> float:
    return round(round(x / GRID_DEG) * GRID_DEG, 4)


def complete(path: Path, req: dict) -> bool:
    """A file for the same cells and dates, with every variable in HOURLY."""
    if not path.exists():
        return False
    old = json.loads(path.read_text())
    resp = old.get("response") or [{}]
    return (old.get("cells") == req["cells"] and old.get("dates") == req["dates"]
            and all(v in resp[0].get("hourly", {}) for v in HOURLY))


def ride_request(detail: dict, stream: dict) -> dict | None:
    """The cells and UTC dates of one ride, or None without a GPS track."""
    ll = (stream.get("latlng") or {}).get("data") or []
    if not ll:
        return None
    cells = sorted({(cell(p[0]), cell(p[1])) for p in ll})
    start = datetime.fromisoformat(detail["start_date"].replace("Z", "+00:00")).astimezone(timezone.utc)
    end = start + timedelta(seconds=detail.get("elapsed_time") or 0)
    return {"cells": [list(c) for c in cells],
            # from the day before: rain in the hours before the start wets the roads
            "dates": [(start.date() - timedelta(days=1)).isoformat(), end.date().isoformat()]}


def fetch(client: httpx.Client, req: dict) -> list:
    params = {
        "latitude": ",".join(str(c[0]) for c in req["cells"]),
        "longitude": ",".join(str(c[1]) for c in req["cells"]),
        "start_date": req["dates"][0], "end_date": req["dates"][-1],
        "hourly": ",".join(HOURLY), "wind_speed_unit": "ms", "timezone": "GMT",
    }
    r = client.get(API, params=params, timeout=60)
    if r.status_code == 429:
        log("rate limited (HTTP 429): run it again later; finished rides are kept")
        sys.exit(2)
    r.raise_for_status()
    out = r.json()
    return out if isinstance(out, list) else [out]


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--dry-run", action="store_true")
    args = ap.parse_args()
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)

    todo = []
    for f in sorted((STRAVA_DIR / "details").glob("*.json")):
        d = json.loads(f.read_text())
        if not isinstance(d, dict) or d.get("sport_type") not in RIDE_TYPES or d.get("trainer"):
            continue
        stream_file = STRAVA_DIR / "streams" / f.name
        if not stream_file.exists():
            continue
        req = ride_request(d, json.loads(stream_file.read_text()))
        if req and not complete(OUTPUT_DIR / f.name, req):
            todo.append((f.name, req))
    n_cells = sum(len(r["cells"]) for _, r in todo)
    log(f"{len(todo)} rides to fetch ({n_cells} cells)")
    if args.dry_run or not todo:
        return

    with httpx.Client(headers={"User-Agent": "physdevdashboard-weather"}) as client:
        for i, (name, req) in enumerate(todo, 1):
            write_json(OUTPUT_DIR / name, {**req, "response": fetch(client, req)})
            if i % 25 == 0 or i == len(todo):
                log(f"{i}/{len(todo)} rides")
            time.sleep(PAUSE_S)


if __name__ == "__main__":
    main()

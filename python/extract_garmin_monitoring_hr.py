"""
Extract the watch's all-day heart rate from a Garmin Connect export.

The export's uploaded files (DI-Connect-Uploaded-Files/*.zip) hold every FIT
file the devices sent, among them the daily monitoring files: heart rate
about once a minute, all day, from the wrist. Read here so the build can set
the wrist sensor against the chest strap on rides both measured (the watch
on the wrist while the bike computer records the strap): R/wrist_calibration.R.

Writes data/landing/garmin_monitoring/<first>_<last>_monitoring_hr.csv.gz
(time_utc as Unix seconds, hr in bpm, product: the device's FIT product
name), one row per reading. The export's zips are read in place, never
unpacked or changed. An existing output file is left alone (--force
rewrites it).

Usage:
  uv run python/extract_garmin_monitoring_hr.py
  uv run python/extract_garmin_monitoring_hr.py --export data/landing/garmin_export/DI_CONNECT
"""

import argparse
import csv
import gzip
import io
import os
import sys
import zipfile
from datetime import datetime, timezone
from pathlib import Path

import fitdecode

ROOT = Path(__file__).resolve().parent.parent
DEFAULT_EXPORT = ROOT / "data" / "landing" / "garmin_export" / "DI_CONNECT"
OUTPUT_DIR = ROOT / "data" / "landing" / "garmin_monitoring"
FIT_EPOCH = 631065600  # 1989-12-31 00:00 UTC, the FIT time origin, in Unix seconds


def monitoring_hr(fit_bytes):
    """(unix seconds, bpm, product) for each heart-rate reading of a monitoring file.

    Monitoring messages carry a 16-bit timestamp (timestamp_16): the low 16
    bits of the time, completed from the last full timestamp seen in the
    file. Other files (activities, settings) give nothing.
    """
    out = []
    product = None
    last = None
    with fitdecode.FitReader(io.BytesIO(fit_bytes)) as reader:
        for frame in reader:
            if not isinstance(frame, fitdecode.FitDataMessage):
                continue
            if frame.name == "file_id":
                if str(frame.get_value("type", fallback="")) != "monitoring_b":
                    return []
                product = str(frame.get_value("product", fallback=None) or "unknown")
                continue
            if frame.has_field("timestamp"):
                ts = frame.get_value("timestamp", raw_value=True)
                if ts is not None:
                    last = ts
            if frame.name != "monitoring" or not frame.has_field("heart_rate"):
                continue
            hr = frame.get_value("heart_rate")
            if not hr or hr <= 0:
                continue
            if frame.has_field("timestamp_16") and last is not None:
                t16 = frame.get_value("timestamp_16", raw_value=True)
                t = last + ((t16 - (last & 0xFFFF)) & 0xFFFF)
            elif frame.has_field("timestamp"):
                t = last
            else:
                continue
            out.append((t + FIT_EPOCH, int(hr), product))
    return out


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--export", type=Path, default=DEFAULT_EXPORT, help="the export's DI_CONNECT folder")
    p.add_argument("--force", action="store_true", help="rewrite an existing output file")
    args = p.parse_args()

    zips = sorted((args.export / "DI-Connect-Uploaded-Files").glob("*.zip"))
    if not zips:
        sys.exit(f"no uploaded-files zips under {args.export}/DI-Connect-Uploaded-Files")

    rows, files, bad = [], 0, 0
    for z in zips:
        with zipfile.ZipFile(z) as archive:
            for name in archive.namelist():
                if not name.lower().endswith(".fit"):
                    continue
                try:
                    got = monitoring_hr(archive.read(name))
                except Exception:  # a damaged file: counted, not fatal
                    bad += 1
                    continue
                if got:
                    files += 1
                    rows.extend(got)
    if not rows:
        sys.exit("no monitoring heart rate found")

    # One reading per second and device (files overlap at day edges)
    rows = sorted(set(rows))
    day = lambda t: datetime.fromtimestamp(t, timezone.utc).date().isoformat()
    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    out = OUTPUT_DIR / f"{day(rows[0][0])}_{day(rows[-1][0])}_monitoring_hr.csv.gz"
    if out.exists() and not args.force:
        sys.exit(f"{out.relative_to(ROOT)} exists (--force to rewrite)")
    tmp = out.with_suffix(".tmp")
    with gzip.open(tmp, "wt", newline="") as f:
        w = csv.writer(f)
        w.writerow(["time_utc", "hr", "product"])
        w.writerows(rows)
    os.replace(tmp, out)
    print(f"✓ {len(rows)} readings from {files} monitoring files → {out.relative_to(ROOT)}"
          + (f" ({bad} unreadable files skipped)" if bad else ""))


if __name__ == "__main__":
    main()

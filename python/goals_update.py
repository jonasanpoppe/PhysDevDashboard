"""Change a number in config/goals.yml on purpose, and log the change.

The plan's numbers live in config/goals.yml (one source). This is the one
step that changes them for you: it edits the one line in place (comments
and alignment stay as you wrote them), checks by parsing the file before
and after that only that value changed, and appends the change to the
goal-change log (config/goal_log.csv: date, goal, old, new, reason). A
reason is required. Nothing is written when a check fails.

Subcommands:
  ratio VARIANT VALUE --reason TEXT [--keep-placeholder]
      A lift variant's ratio (strength_forecast.variants), e.g. a ratio
      measured from your own sessions (Strength > Variant ratios). Setting
      it clears `placeholder: true` (the ratio is now chosen), unless
      --keep-placeholder.

Usage: uv run python/goals_update.py ratio "Pause Barbell Bench Press" 0.88 --reason "measured, 25 pairs"
       (or: just ratio-set "Pause Barbell Bench Press" 0.88 "measured, 25 pairs")
"""

from __future__ import annotations

import argparse
import copy
import csv
import datetime as dt
import os
import re
import sys
from pathlib import Path

import yaml

LOG_HEADER = ["date", "goal", "old", "new", "reason"]


class UpdateError(Exception):
    pass


def _variant_line(lines: list[str], variant: str) -> int:
    """Index of the variant's line inside strength_forecast.variants."""
    in_fc = in_variants = False
    variants_indent = None
    hits = []
    key = re.compile(r'^(\s*)(?:"([^"]+)"|\'([^\']+)\'|([^:#{]+?))\s*:')
    for i, line in enumerate(lines):
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        indent = len(line) - len(line.lstrip())
        if indent == 0:
            in_fc = line.startswith("strength_forecast:")
            in_variants = False
            continue
        if in_fc and line.strip().startswith("variants:"):
            in_variants, variants_indent = True, indent
            continue
        if in_variants:
            if indent <= variants_indent:
                in_variants = False
                continue
            m = key.match(line)
            name = m and (m.group(2) or m.group(3) or (m.group(4) or "").strip())
            if name == variant:
                hits.append(i)
    if len(hits) != 1:
        raise UpdateError(f"variant {variant!r}: found {len(hits)} times under strength_forecast.variants")
    return hits[0]


def set_ratio(text: str, variant: str, value: float, keep_placeholder: bool = False) -> tuple[str, list[tuple[str, object, object]]]:
    """The new text and the changes made: (goal, old, new)."""
    if not (0 < value < 2):
        raise UpdateError(f"ratio {value}: expected between 0 and 2")
    before = yaml.safe_load(text)
    try:
        old = before["strength_forecast"]["variants"][variant]
    except (KeyError, TypeError):
        raise UpdateError(f"variant {variant!r} not in strength_forecast.variants") from None
    lines = text.splitlines(keepends=True)
    i = _variant_line(lines, variant)
    line = lines[i]
    body, sep, comment = line.partition("#")
    new_body, n = re.subn(r"(ratio:\s*)[-+0-9.eE]+", lambda m: f"{m.group(1)}{value:g}", body)
    if n != 1:
        raise UpdateError(f"variant {variant!r}: its line has no single `ratio:` to change (flow style expected)")
    clear = bool(old.get("placeholder")) and not keep_placeholder
    if clear:
        new_body, n = re.subn(r",\s*placeholder:\s*true", "", new_body)
        if n != 1:
            raise UpdateError(f"variant {variant!r}: `placeholder: true` not found to clear")
    lines[i] = new_body + sep + comment if sep else new_body
    new_text = "".join(lines)

    # Only the intended values changed
    expected = copy.deepcopy(before)
    v = expected["strength_forecast"]["variants"][variant]
    v["ratio"] = value
    if clear:
        del v["placeholder"]
    after = yaml.safe_load(new_text)
    if after != expected:
        raise UpdateError("the edit changed more than the ratio: nothing written")
    goal = f"strength_forecast.variants.{variant}"
    changes = [(f"{goal}.ratio", old.get("ratio"), value)]
    if clear:
        changes.append((f"{goal}.placeholder", True, False))
    return new_text, changes


def append_log(log: Path, changes, reason: str, today: dt.date) -> None:
    new = not log.exists() or log.stat().st_size == 0
    with log.open("a", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        if new:
            w.writerow(LOG_HEADER)
        for goal, old, value in changes:
            w.writerow([today.isoformat(), goal, old, value, reason])


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--goals", default="config/goals.yml")
    p.add_argument("--log", default="config/goal_log.csv")
    p.add_argument("--dry-run", action="store_true", help="show the change, write nothing")
    sub = p.add_subparsers(dest="cmd", required=True)
    r = sub.add_parser("ratio", help="set a lift variant's ratio")
    r.add_argument("variant")
    r.add_argument("value", type=float)
    r.add_argument("--reason", required=True)
    r.add_argument("--keep-placeholder", action="store_true")
    a = p.parse_args(argv)

    if not a.reason.strip():
        print("a reason is required", file=sys.stderr)
        return 2
    goals = Path(a.goals)
    try:
        text = goals.read_text(encoding="utf-8")
        new_text, changes = set_ratio(text, a.variant, a.value, a.keep_placeholder)
    except (UpdateError, OSError) as e:
        print(f"goals_update: {e}", file=sys.stderr)
        return 1
    for goal, old, value in changes:
        print(f"{goal}: {old} -> {value}")
    if a.dry_run:
        print("(dry run: nothing written)")
        return 0
    tmp = goals.with_suffix(goals.suffix + ".tmp")
    tmp.write_text(new_text, encoding="utf-8")
    os.replace(tmp, goals)
    append_log(Path(a.log), changes, a.reason.strip(), dt.date.today())
    print(f"written to {goals}, logged in {a.log}; `just build` to apply")
    return 0


if __name__ == "__main__":
    sys.exit(main())

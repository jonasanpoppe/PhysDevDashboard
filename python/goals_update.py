"""Change a number in config/goals.yml on purpose, and log the change.

The plan's numbers live in config/goals.yml (one source). This is the one
step that changes them for you: it edits the one line in place (comments
and alignment stay as you wrote them), checks by parsing the file before
and after that only that value changed, and appends the change to the
goal-change log (config/goal_log.csv: date, goal, old, new, reason). A
reason is required. Nothing is written when a check fails.

Subcommands:
  ratio VARIANT VALUE --reason TEXT [--keep-placeholder] [--lift KEY]
      A lift variant's ratio (strength_forecast.variants), e.g. a ratio
      measured from your own sessions (Analytics > Variant ratios). Setting
      it clears `placeholder: true` (the ratio is now chosen), unless
      --keep-placeholder. With --lift (bench, squat, deadlift: the parent's
      key in strength_forecast.exercises), a variant not there yet is added
      as a new line at the end of the variants.

  lift MAPPING OLD NEW --reason TEXT
      Move a lift's goal to another lift: the entry OLD in strength.MAPPING
      (checkpoints_kg or single_ratio, keyed by exercise) becomes NEW, its
      value unchanged, e.g. when a quest moves from one lift to another.

  set PATH VALUE --reason TEXT
      Any number in goals.yml (Milestone 2.1: Goal setting): PATH is the
      keys joined by dots (strength.targets_kg.Bench,
      weight_goal.target_kg, strength.checkpoints_kg.Barbell Back Squat),
      VALUE is YAML (130, [185, 190], 2027-12-31, [{date: 2027-03-31,
      value: 120}]). The key's own line is changed: a value on it, or an
      entry of a flow mapping on it (a new entry there is added). A key
      that isn't there in block style is refused: add it by hand, then
      `accept`.

  accept --reason TEXT
      Log a hand edit: every value that differs between the snapshot and
      goals.yml becomes a log row (old and new) with the reason. Without a
      snapshot yet, the first one is taken (the log's baseline).

The snapshot (config/goals.logged.yml, next to goals.yml) is goals.yml as
of the last logged change. Every change here refuses to run while goals.yml
differs from it (an edit not logged: `accept` it first) and writes it
after; the build stops on a difference too (R/plan_config.R). Comments
and layout don't count, only the values.

Usage: uv run python/goals_update.py ratio "Pause Barbell Bench Press" 0.88 --reason "measured, 25 pairs"
       (or: just ratio-set "Pause Barbell Bench Press" 0.88 "measured, 25 pairs";
        a new variant: just ratio-add "Hack Squat" squat 1.05 "measured, 8 pairs")
       uv run python/goals_update.py lift checkpoints_kg "Front Squat" "Barbell Back Squat" --reason "..."
       (or: just goal-lift checkpoints_kg "Front Squat" "Barbell Back Squat" "...")
       uv run python/goals_update.py set strength.targets_kg.Bench 132.5 --reason "the goals review"
       (or: just goal-set strength.targets_kg.Bench 132.5 "the goals review")
       uv run python/goals_update.py accept --reason "..."   (or: just goal-accept "...")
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


def _variants_block(lines: list[str]) -> tuple[int, int]:
    """(index of the `variants:` line, index of its last entry line)."""
    in_fc = False
    start = last = None
    indent_v = None
    for i, line in enumerate(lines):
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        indent = len(line) - len(line.lstrip())
        if indent == 0:
            in_fc = line.startswith("strength_forecast:")
            if start is not None:
                break
            continue
        if start is not None:
            if indent <= indent_v:
                break
            last = i
        elif in_fc and line.strip().startswith("variants:"):
            start, indent_v = i, indent
    if start is None or last is None:
        raise UpdateError("strength_forecast.variants: no block with entries found (flow style expected)")
    return start, last


def add_variant(text: str, variant: str, lift: str, value: float) -> tuple[str, list[tuple[str, object, object]]]:
    """A new variant line at the end of strength_forecast.variants."""
    if not (0 < value < 2):
        raise UpdateError(f"ratio {value}: expected between 0 and 2")
    if '"' in variant or not variant.strip():
        raise UpdateError(f"variant {variant!r}: expected a plain exercise name")
    before = yaml.safe_load(text)
    fc = (before or {}).get("strength_forecast") or {}
    if variant in (fc.get("variants") or {}):
        raise UpdateError(f"variant {variant!r} is already in strength_forecast.variants: set its ratio without --lift")
    if lift not in (fc.get("exercises") or {}):
        raise UpdateError(f"lift {lift!r} not in strength_forecast.exercises")
    lines = text.splitlines(keepends=True)
    _, last = _variants_block(lines)
    ref = lines[last]
    indent = ref[: len(ref) - len(ref.lstrip())]
    key = f'"{variant}":'
    # Aligned with the entry above when it is (its `{` column)
    col = ref.find("{")
    pad = " " * max(1, col - len(indent) - len(key)) if col > 0 else " "
    nl = "\n" if ref.endswith("\n") else ""
    if not nl:
        lines[last] = ref + "\n"
    lines.insert(last + 1, f"{indent}{key}{pad}{{lift: {lift}, ratio: {value:g}}}\n")
    new_text = "".join(lines)
    expected = copy.deepcopy(before)
    expected["strength_forecast"]["variants"][variant] = {"lift": lift, "ratio": value}
    if yaml.safe_load(new_text) != expected:
        raise UpdateError("the edit changed more than the new variant: nothing written")
    goal = f"strength_forecast.variants.{variant}"
    return new_text, [(f"{goal}.lift", None, lift), (f"{goal}.ratio", None, value)]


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


LIFT_MAPPINGS = ("checkpoints_kg", "single_ratio")


def move_lift(text: str, mapping: str, old: str, new: str) -> tuple[str, list[tuple[str, object, object]]]:
    """Rename the key `old` to `new` in strength.<mapping> (a one-line flow
    mapping), its value unchanged. The new text and the change made."""
    if mapping not in LIFT_MAPPINGS:
        raise UpdateError(f"mapping {mapping!r}: expected one of {', '.join(LIFT_MAPPINGS)}")
    before = yaml.safe_load(text)
    m = (before.get("strength") or {}).get(mapping)
    if not isinstance(m, dict) or old not in m:
        raise UpdateError(f"{old!r} not in strength.{mapping}")
    if new in m:
        raise UpdateError(f"{new!r} already in strength.{mapping}")
    lines = text.splitlines(keepends=True)
    in_strength, hits = False, []
    for i, line in enumerate(lines):
        if line.strip() and not line.startswith((" ", "#")):
            in_strength = line.startswith("strength:")
            continue
        if in_strength and re.match(rf"\s+{mapping}\s*:", line):
            hits.append(i)
    if len(hits) != 1:
        raise UpdateError(f"strength.{mapping}: found {len(hits)} lines (one flow-style line expected)")
    i = hits[0]
    body, sep, comment = lines[i].partition("#")
    pattern = rf"(?<=[{{,\s])(\"{re.escape(old)}\"|'{re.escape(old)}'|{re.escape(old)})(?=\s*:)"
    new_body, n = re.subn(pattern, f'"{new}"', body)
    if n != 1:
        raise UpdateError(f"strength.{mapping}: {old!r} not found once on its line")
    lines[i] = new_body + sep + comment if sep else new_body
    new_text = "".join(lines)
    expected = copy.deepcopy(before)
    expected["strength"][mapping] = {(new if k == old else k): v for k, v in m.items()}
    if yaml.safe_load(new_text) != expected:
        raise UpdateError("the edit changed more than the key: nothing written")
    return new_text, [(f"strength.{mapping}", old, new)]


# ── Any value: set, and the snapshot ─────────────────────────────────────────

_PLAIN = re.compile(r"^[A-Za-z_][A-Za-z0-9_ .()/-]*$")


def flow(v) -> str:
    """A value in the file's flow style: keys with spaces in double quotes,
    numbers as written (130, 0.5), dates as 2027-03-31."""
    if isinstance(v, dict):
        return "{" + ", ".join(f"{_key(k)}: {flow(x)}" for k, x in v.items()) + "}"
    if isinstance(v, list):
        return "[" + ", ".join(flow(x) for x in v) + "]"
    if isinstance(v, bool):
        return "true" if v else "false"
    if v is None:
        return "null"
    if isinstance(v, (int, float)):
        return f"{v:g}" if isinstance(v, float) else str(v)
    if isinstance(v, (dt.date, dt.datetime)):
        return v.isoformat()
    t = str(v)
    plain = _PLAIN.match(t) and " " not in t and yaml.safe_load(t) == t
    return t if plain else '"' + t.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _key(k) -> str:
    t = str(k)
    return t if (_PLAIN.match(t) and " " not in t and yaml.safe_load(t) == t) else f'"{t}"'


def _get(d, path):
    for k in path:
        if not isinstance(d, dict) or k not in d:
            return None
        d = d[k]
    return d


def _set(d, path, value):
    for k in path[:-1]:
        if not isinstance(d.get(k), dict):
            raise UpdateError(f"{'.'.join(path)}: {k!r} is not a mapping")
        d = d[k]
    d[path[-1]] = value


def _split_comment(line: str) -> tuple[str, str]:
    """The line's text and its comment (from a ` #` outside quotes on)."""
    q = None
    for i, c in enumerate(line):
        if q:
            if c == q:
                q = None
        elif c in "\"'":
            q = c
        elif c == "#" and (i == 0 or line[i - 1] in " \t"):
            return line[:i], line[i:]
    return line, ""


def _block_lines(lines: list[str]):
    """(index, path of block keys) for each `key:` line in block style."""
    key = re.compile(r'^(\s*)(?:"([^"]+)"|\'([^\']+)\'|([^:#{}\[\]"\'-][^:#{}\[\]]*?))\s*:(\s|$)')
    stack: list[tuple[int, str]] = []
    for i, line in enumerate(lines):
        if not line.strip() or line.lstrip().startswith(("#", "- ")):
            continue
        m = key.match(line)
        if not m:
            continue
        indent = len(m.group(1))
        name = m.group(2) or m.group(3) or m.group(4).strip()
        while stack and stack[-1][0] >= indent:
            stack.pop()
        stack.append((indent, name))
        yield i, [n for _, n in stack]


def set_value(text: str, path: list[str], value) -> tuple[str, list[tuple[str, object, object]]]:
    """Set the value at `path` on its own line (see `set` above)."""
    before = yaml.safe_load(text) or {}
    parent = _get(before, path[:-1]) if len(path) > 1 else before
    if not isinstance(parent, dict):
        raise UpdateError(f"{'.'.join(path[:-1])}: not a mapping in goals.yml")
    old = parent.get(path[-1])
    if isinstance(old, dict):
        raise UpdateError(f"{'.'.join(path)} is a mapping: set its entries one by one "
                          f"({', '.join(map(str, old))})")
    if old == value and path[-1] in parent:
        raise UpdateError(f"{'.'.join(path)} is already {flow(value)}")
    lines = text.splitlines(keepends=True)
    best = None
    for i, p in _block_lines(lines):
        k = len(p)
        if p == path[:k] and (best is None or k > best[1]):
            best = (i, k)
    if best is None:
        raise UpdateError(f"{path[0]!r}: no such key at the top of goals.yml")
    i, k = best
    body, comment = _split_comment(lines[i].rstrip("\n"))
    head, _, val = body.partition(":")
    gap = val[: len(val) - len(val.lstrip())] or " "
    trail = val[len(val.rstrip()):]
    if k == len(path):
        if not val.strip():
            raise UpdateError(f"{'.'.join(path)}: a block below its key; set its entries one by one")
        new_val = flow(value)
    else:
        if not val.strip():
            raise UpdateError(f"{'.'.join(path)}: {path[k]!r} isn't on a line of its own under "
                              f"{'.'.join(path[:k])}; add it by hand, then `accept`")
        inner = yaml.safe_load(val)
        if not isinstance(inner, dict):
            raise UpdateError(f"{'.'.join(path[:k])}: its value isn't a mapping")
        _set(inner, path[k:], value)
        new_val = flow(inner)
    nl = "\n" if lines[i].endswith("\n") else ""
    # Keep a comment where it was when the value fits before it
    pad = trail if comment and len(head) + 1 + len(gap) + len(new_val) < len(body) else (" " if comment else "")
    lines[i] = f"{head}:{gap}{new_val}{pad}{comment}{nl}"
    new_text = "".join(lines)
    expected = copy.deepcopy(before)
    _set(expected, path, value)
    if yaml.safe_load(new_text) != expected:
        raise UpdateError("the edit changed more than that value: nothing written")
    return new_text, [(".".join(path), _logged(old), _logged(value))]


def _logged(v):
    return "" if v is None else (flow(v) if isinstance(v, (dict, list)) else v)


def diff_values(old, new, path=()) -> list[tuple[str, object, object]]:
    """Every value that differs, by path (lists as a whole)."""
    if isinstance(old, dict) and isinstance(new, dict):
        out = []
        for k in list(old) + [k for k in new if k not in old]:
            out += diff_values(old.get(k), new.get(k), path + (str(k),))
        return out
    return [] if old == new else [(".".join(path), _logged(old), _logged(new))]


def snapshot_path(goals: Path) -> Path:
    return goals.with_name(goals.stem + ".logged" + goals.suffix)


def unlogged(goals_text: str, snap: Path) -> list[tuple[str, object, object]] | None:
    """The values goals.yml changed since the snapshot; None without one."""
    if not snap.exists():
        return None
    return diff_values(yaml.safe_load(snap.read_text(encoding="utf-8")) or {}, yaml.safe_load(goals_text) or {})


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
    r.add_argument("--lift", help="add a new variant of this lift (bench, squat, deadlift)")
    lf = sub.add_parser("lift", help="move a lift's goal to another lift")
    lf.add_argument("mapping", choices=LIFT_MAPPINGS)
    lf.add_argument("old")
    lf.add_argument("new")
    lf.add_argument("--reason", required=True)
    st = sub.add_parser("set", help="set any value (keys joined by dots)")
    st.add_argument("path")
    st.add_argument("value", help="YAML: 130, [185, 190], 2027-12-31, [{date: ..., value: ...}]")
    st.add_argument("--reason", required=True)
    ac = sub.add_parser("accept", help="log a hand edit (or take the first snapshot)")
    ac.add_argument("--reason", required=True)
    a = p.parse_args(argv)

    if not a.reason.strip():
        print("a reason is required", file=sys.stderr)
        return 2
    goals = Path(a.goals)
    snap = snapshot_path(goals)
    try:
        text = goals.read_text(encoding="utf-8")
        pending = unlogged(text, snap)
        if a.cmd == "accept":
            if pending is None:
                new_text, changes = text, [("goals.yml", "", "the first snapshot")]
            elif not pending:
                print("goals.yml matches its snapshot: nothing to log")
                return 0
            else:
                new_text, changes = text, pending
        elif pending is None:
            raise UpdateError(f"no snapshot of goals.yml yet ({snap.name}): take it first with "
                              "`just goal-accept \"the first snapshot\"`")
        elif pending:
            raise UpdateError("goals.yml has changes not logged (" + ", ".join(c[0] for c in pending) +
                              "): log them first with `just goal-accept \"why\"`")
        elif a.cmd == "set":
            path = [k for k in a.path.split(".") if k]
            if not path:
                raise UpdateError("an empty path")
            new_text, changes = set_value(text, path, yaml.safe_load(a.value))
        elif a.cmd == "ratio" and a.lift:
            new_text, changes = add_variant(text, a.variant, a.lift, a.value)
        elif a.cmd == "ratio":
            new_text, changes = set_ratio(text, a.variant, a.value, a.keep_placeholder)
        else:
            new_text, changes = move_lift(text, a.mapping, a.old, a.new)
    except (UpdateError, OSError) as e:
        print(f"goals_update: {e}", file=sys.stderr)
        return 1
    for goal, old, value in changes:
        print(f"{goal}: {old} -> {value}")
    if a.dry_run:
        print("(dry run: nothing written)")
        return 0
    for path, content in ((goals, new_text), (snap, new_text)):
        if path == goals and content == text:
            continue
        tmp = path.with_suffix(path.suffix + ".tmp")
        tmp.write_text(content, encoding="utf-8")
        os.replace(tmp, path)
    append_log(Path(a.log), changes, a.reason.strip(), dt.date.today())
    if new_text == text:
        print(f"logged in {a.log}; snapshot {snap.name} taken")
    else:
        print(f"written to {goals}, logged in {a.log}; `just build` to apply")
    return 0


if __name__ == "__main__":
    sys.exit(main())

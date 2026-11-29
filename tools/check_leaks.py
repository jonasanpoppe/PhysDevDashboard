#!/usr/bin/env python3
"""Leak guard: stop a push that would publish private data.

The pre-push hook (tools/hooks/pre-push; `just hooks` installs it, once per
clone) runs this on every commit being pushed. By hand:

    uv run --no-project tools/check_leaks.py                    # commits not on origin yet
    uv run --no-project tools/check_leaks.py origin/main..HEAD  # any range git understands
    uv run --no-project tools/check_leaks.py --worktree         # uncommitted changes, before a commit
    uv run --no-project tools/check_leaks.py --text pr.md       # text bound elsewhere (a PR description)
    uv run --no-project tools/check_leaks.py --demo demo        # the text inside demo/demo.db
    uv run --no-project tools/check_leaks.py --summary          # what it looks for (counts only)

`just leaks` runs it with the same arguments.

In commit messages, author and committer fields, file names, added lines and
the bytes of added binary files, it looks for:

1. secrets: every value in .env, the restic password file and the token
   files, by value (a renamed variable is still found); never printed;
2. identifiers: the home folder, user and computer name, email addresses that
   aren't GitHub's noreply ones, the Strava profile (name, user name, town,
   id), the tailnet's names and addresses, and the `identifier` rows of
   config/leak_guard.csv;
3. private words: words of 4+ letters in the real config files (config/, not
   the examples) that the public branches (origin/main, origin/demo) don't
   contain, plus the `word` rows of config/leak_guard.csv. private/ is prose:
   its ordinary English would raise false alarms, so a word that lives only
   there goes into config/leak_guard.csv as a `word` row;
4. coordinates near the real climbs, real Strava ids (data/landing/strava/)
   and Claude session links;
5. paths that .gitignore keeps out (config/, private/, data/, .env, ...),
   even when added with --force;
6. on demo, when demo/demo.db changes: every text value inside it, its
   coordinates, and no date in a source's table before the demo's first day
   (DEMO$start in demo/make_demo_landing.R). R reads the database
   (tools/dump_db_text.R).

`allow` rows in config/leak_guard.csv take a false alarm out (a word or an
identifier). The guard needs the private files, so it runs on this machine
only, never in CI. To push anyway, after checking by hand: git push --no-verify.
"""

from __future__ import annotations

import argparse
import csv
import getpass
import json
import re
import socket
import subprocess
import sys
import tempfile
from dataclasses import dataclass, field
from math import floor
from pathlib import Path

ZERO = "0" * 40
WORD = re.compile(r"[^\W\d_]{4,}")
DIGITS = re.compile(r"(?<!\d)\d{7,}(?!\d)")
DECIMAL = re.compile(r"-?\d{1,3}\.\d{3,}")
SESSION_LINK = re.compile(r"claude\.ai/code/session_\w+")
NOREPLY = re.compile(r"(@users\.noreply\.github\.com|^noreply@.*)$", re.I)
GENERIC_HOSTS = {"localhost", "ubuntu", "debian", "runner", "codespaces"}
MAX_TEXT = 2_000_000                # bytes; bigger files aren't read for words
CELL = 0.05                         # degrees; coordinates are compared on this grid
NEAR = (3, 4)                       # cells of latitude, longitude: ~15 km
PUBLIC_BRANCHES = ("main", "demo")  # their words are public already
CONFIG_SUFFIXES = {".yml", ".yaml", ".csv", ".json", ".txt", ".tsv"}
GUARD_CSV = "config/leak_guard.csv"
DEMO_DB = "demo/demo.db"
# Raw data lands in tables named after their source (CLAUDE.md), so the demo's
# dates are checked there; other tables hold model outputs and example settings
SOURCE_TABLES = ("fitbit_", "garmin_", "strava_", "macrofactor_", "strong_", "drive_templates_")


class GuardError(Exception):
    """Something the guard can't check; the push stops."""


# ── git ──────────────────────────────────────────────────────────────────────


def git(repo: Path, *args: str, check: bool = True, stdin: bytes | None = None) -> bytes:
    r = subprocess.run(
        ["git", "-C", str(repo), "-c", "core.quotepath=off", *args],
        input=stdin, capture_output=True,
    )
    if check and r.returncode != 0:
        msg = r.stderr.decode("utf-8", "replace").strip()
        raise GuardError(f"git {' '.join(args)}: {msg}")
    return r.stdout


def git_ok(repo: Path, *args: str) -> bool:
    return subprocess.run(["git", "-C", str(repo), *args], capture_output=True).returncode == 0


def read_blobs(repo: Path, shas: list[str]) -> list[bytes]:
    """The contents of many blobs, through one `git cat-file --batch`."""
    if not shas:
        return []
    out = git(repo, "cat-file", "--batch", stdin=("\n".join(shas) + "\n").encode())
    blobs, i = [], 0
    while i < len(out):
        nl = out.index(b"\n", i)
        header = out[i:nl].split()
        if len(header) < 3:  # "<sha> missing"
            i = nl + 1
            continue
        start = nl + 1
        size = int(header[2])
        blobs.append(out[start:start + size])
        i = start + size + 1
    return blobs


def is_binary(data: bytes) -> bool:
    return b"\0" in data[:8000]


def words_in(text: str) -> set[str]:
    return {w.lower() for w in WORD.findall(text)}


# ── what to look for ─────────────────────────────────────────────────────────


@dataclass
class Needles:
    """Strings matched as whole tokens, each with a label to print."""

    ignore_case: bool
    labels: dict[str, str] = field(default_factory=dict)
    rx: re.Pattern | None = None
    brx: re.Pattern | None = None

    def key(self, value: str) -> str:
        value = re.sub(r"\s+", " ", value.strip())
        return value.lower() if self.ignore_case else value

    def add(self, value: object, label: str, min_len: int = 4) -> None:
        if value is None:
            return
        value = str(value).strip()
        if len(value) >= min_len:
            self.labels.setdefault(self.key(value), label)

    def drop(self, value: str) -> None:
        self.labels.pop(self.key(value), None)

    def compile(self) -> None:
        if not self.labels:
            return
        alts = sorted(self.labels, key=len, reverse=True)
        body = "|".join(re.escape(a).replace(r"\ ", r"\s+") for a in alts)
        pattern = rf"(?<![A-Za-z0-9])(?:{body})(?![A-Za-z0-9])"
        flags = re.IGNORECASE if self.ignore_case else 0
        self.rx = re.compile(pattern, flags)
        self.brx = re.compile(pattern.encode("utf-8"), flags)

    def find(self, text: str) -> list[tuple[str, str]]:
        if self.rx is None:
            return []
        return [(m.group(0), self.labels[self.key(m.group(0))]) for m in self.rx.finditer(text)]

    def find_bytes(self, data: bytes) -> list[tuple[str, str]]:
        if self.brx is None:
            return []
        hits = []
        for m in self.brx.finditer(data):
            text = m.group(0).decode("utf-8", "replace")
            hits.append((text, self.labels.get(self.key(text), "a private value")))
        return hits


@dataclass
class Sources:
    secrets: Needles
    identifiers: Needles
    words: dict[str, str]           # private word -> the file it comes from
    strava_ids: set[str]
    climb_cells: set[tuple[int, int]]
    public_words: int
    notes: list[str]


def json_tokens(data: object, key: str = ""):
    """The string values of a token file whose key names a token or secret.

    Not the rest: Strava's `scope` (read,activity:read_all) is in the fetcher's
    code on purpose.
    """
    if isinstance(data, str) and re.search(r"token|secret|password", key, re.I):
        yield data
    elif isinstance(data, dict):
        for k, v in data.items():
            yield from json_tokens(v, str(k))
    elif isinstance(data, list):
        for v in data:
            yield from json_tokens(v, key)


def read_guard_csv(repo: Path, notes: list[str]) -> list[tuple[str, str, str]]:
    path = repo / GUARD_CSV
    if not path.is_file():
        notes.append(f"{GUARD_CSV} not found (optional: copy config/leak_guard.example.csv)")
        return []
    rows = []
    with path.open(newline="", encoding="utf-8") as f:
        for r in csv.DictReader(f):
            kind = (r.get("kind") or "").strip().lower()
            value = (r.get("value") or "").strip()
            if kind in {"identifier", "word", "allow"} and value:
                rows.append((kind, value, (r.get("note") or "").strip()))
            elif kind:
                notes.append(f"{GUARD_CSV}: unknown kind {kind!r} ignored")
    return rows


def load_secrets(repo: Path, notes: list[str]) -> Needles:
    s = Needles(ignore_case=False)
    env: dict[str, str] = {}
    path = repo / ".env"
    if path.is_file():
        for line in path.read_text(encoding="utf-8", errors="replace").splitlines():
            m = re.match(r"\s*(?:export\s+)?([A-Za-z_]\w*)\s*=\s*(.*?)\s*$", line)
            if m and not line.lstrip().startswith("#"):
                env[m.group(1)] = m.group(2).strip("'\"")
                s.add(env[m.group(1)], f"the value of {m.group(1)} in .env", min_len=6)
    else:
        notes.append(".env not found: its values aren't checked")
    if env.get("RESTIC_PASSWORD_FILE"):
        pw = Path(env["RESTIC_PASSWORD_FILE"]).expanduser()
        if pw.is_file():
            s.add(pw.read_text(encoding="utf-8", errors="replace").strip(), "the restic password", min_len=6)
        else:
            notes.append("the restic password file isn't readable: not checked")
    home = Path.home()
    for f, label in ((home / ".strava" / "tokens.json", "a Strava token"),
                     (home / ".garminconnect" / "garmin_tokens.json", "a Garmin token")):
        if f.is_file():
            try:
                for v in json_tokens(json.loads(f.read_text(encoding="utf-8"))):
                    s.add(v, label, min_len=12)
            except ValueError:
                notes.append(f"{f} isn't valid JSON: not checked")
    gh = home / ".config" / "gh" / "hosts.yml"
    if gh.is_file():
        for line in gh.read_text(encoding="utf-8", errors="replace").splitlines():
            m = re.match(r"\s*oauth_token:\s*(\S+)", line)
            if m:
                s.add(m.group(1), "the GitHub CLI's token", min_len=12)
    return s


def github_owner(repo: Path) -> str | None:
    url = git(repo, "remote", "get-url", "origin", check=False).decode().strip()
    m = re.search(r"github\.com[:/]([^/]+)/", url)
    return m.group(1) if m else None


def load_identifiers(repo: Path, rows, notes: list[str]) -> Needles:
    ids = Needles(ignore_case=True)
    home = str(Path.home())
    if home not in ("/", "/root"):
        ids.add(home, "your home folder")
    ids.add(getpass.getuser(), "your user name")
    host = socket.gethostname().split(".")[0]
    if host.lower() not in GENERIC_HOSTS:
        ids.add(host, "this computer's name")
    for email in git(repo, "config", "--get-all", "user.email", check=False).decode().split():
        if not NOREPLY.search(email):
            ids.add(email, "an email address in your git config")
    athlete = repo / "data" / "landing" / "strava" / "athlete" / "athlete.json"
    if athlete.is_file():
        a = json.loads(athlete.read_text(encoding="utf-8"))
        ids.add(f"{a.get('firstname') or ''} {a.get('lastname') or ''}", "your name (Strava profile)")
        ids.add(a.get("lastname"), "your last name (Strava profile)")
        ids.add(a.get("username"), "your Strava user name")
        ids.add(a.get("city"), "your town (Strava profile)")
        ids.add(a.get("id"), "your Strava athlete id", min_len=5)
    else:
        notes.append("no Strava profile in data/landing/strava/athlete/: name and town come from config/leak_guard.csv only")
    add_tailnet(ids, notes)
    for kind, value, note in rows:
        if kind == "identifier":
            ids.add(value, note or GUARD_CSV, min_len=3)
    owner = github_owner(repo)       # the GitHub login is public: the repository's address
    if owner:
        ids.drop(owner)
    return ids


def add_tailnet(ids: Needles, notes: list[str]) -> None:
    try:
        r = subprocess.run(["tailscale", "status", "--json"], capture_output=True, timeout=5)
    except FileNotFoundError:
        return
    except subprocess.TimeoutExpired:
        notes.append("tailscale didn't answer: the tailnet's names aren't checked")
        return
    if r.returncode != 0:
        notes.append("tailscale status failed: the tailnet's names aren't checked")
        return
    status = json.loads(r.stdout)
    ids.add((status.get("MagicDNSSuffix") or "").strip("."), "your tailnet's name")
    for node in [status.get("Self") or {}, *(status.get("Peer") or {}).values()]:
        ids.add((node.get("DNSName") or "").rstrip("."), "a device on your tailnet")
        for ip in node.get("TailscaleIPs") or []:
            ids.add(ip, "a tailnet address")


def public_vocabulary(repo: Path, remote: str) -> tuple[set[str], list[str]]:
    """Every word on the public branches (files and commit messages)."""
    refs = [f"refs/remotes/{remote}/{b}" for b in PUBLIC_BRANCHES]
    refs = [r for r in refs if git_ok(repo, "rev-parse", "--verify", "--quiet", r)]
    if not refs:
        raise GuardError(f"no {remote}/main to compare with: run `git fetch {remote}` first")
    shas: set[str] = set()
    for ref in refs:
        for entry in git(repo, "ls-tree", "-r", "-l", "-z", ref).split(b"\0"):
            if not entry:
                continue
            meta = entry.split(b"\t", 1)[0].split()
            if meta[1] == b"blob" and meta[3] != b"-" and int(meta[3]) <= MAX_TEXT:
                shas.add(meta[2].decode())
    words: set[str] = set()
    for data in read_blobs(repo, sorted(shas)):
        if not is_binary(data):
            words |= words_in(data.decode("utf-8", "replace"))
    words |= words_in(git(repo, "log", "--format=%B", *refs).decode("utf-8", "replace"))
    return words, refs


def load_private_words(repo: Path, public: set[str], rows, notes: list[str]) -> dict[str, str]:
    words: dict[str, str] = {}
    config = repo / "config"
    if config.is_dir():
        for p in sorted(config.rglob("*")):
            if (not p.is_file() or ".example." in p.name or p.name == Path(GUARD_CSV).name
                    or p.suffix.lower() not in CONFIG_SUFFIXES or p.stat().st_size > MAX_TEXT):
                continue
            rel = p.relative_to(repo).as_posix()
            for w in words_in(p.read_text(encoding="utf-8", errors="replace")) - public:
                words.setdefault(w, rel)
    else:
        notes.append("config/ not found: no private words to look for")
    for kind, value, _ in rows:
        if kind == "word":
            for w in words_in(value):
                words.setdefault(w, GUARD_CSV)
    for kind, value, _ in rows:
        if kind == "allow":
            for w in words_in(value):
                words.pop(w, None)
    return words


def load_strava_ids(repo: Path, notes: list[str]) -> set[str]:
    root = repo / "data" / "landing" / "strava"
    if not root.is_dir():
        notes.append("no data/landing/strava/: Strava ids aren't checked")
        return set()
    ids: set[str] = set()
    for sub in ("details", "streams", "segments", "gear"):
        if (root / sub).is_dir():
            for p in (root / sub).iterdir():
                ids.update(re.findall(r"\d{7,}", p.stem))
    return ids


def cell(lat: float, lon: float) -> tuple[int, int]:
    return floor(lat / CELL), floor(lon / CELL)


def load_climb_cells(repo: Path) -> set[tuple[int, int]]:
    """Grid cells within ~15 km of a point in the real config's lat/lon columns."""
    cells: set[tuple[int, int]] = set()
    for p in sorted((repo / "config").glob("*.csv")):
        if ".example." in p.name:
            continue
        with p.open(newline="", encoding="utf-8", errors="replace") as f:
            rd = csv.DictReader(f)
            cols = rd.fieldnames or []
            lats = sorted(c for c in cols if re.search(r"(^|_)lat(itude)?($|_)", c, re.I))
            lons = sorted(c for c in cols if re.search(r"(^|_)(lon|lng)(gitude)?($|_)", c, re.I))
            for row in rd:
                for la, lo in zip(lats, lons):
                    try:
                        a, b = cell(float(row[la]), float(row[lo]))
                    except (TypeError, ValueError):
                        continue
                    for i in range(-NEAR[0], NEAR[0] + 1):
                        for j in range(-NEAR[1], NEAR[1] + 1):
                            cells.add((a + i, b + j))
    return cells


def load_sources(repo: Path, remote: str) -> Sources:
    notes: list[str] = []
    rows = read_guard_csv(repo, notes)
    secrets = load_secrets(repo, notes)
    identifiers = load_identifiers(repo, rows, notes)
    for kind, value, _ in rows:
        if kind == "allow":
            identifiers.drop(value)
    public, _ = public_vocabulary(repo, remote)
    words = load_private_words(repo, public, rows, notes)
    secrets.compile()
    identifiers.compile()
    return Sources(secrets, identifiers, words, load_strava_ids(repo, notes),
                   load_climb_cells(repo), len(public), notes)


# ── scanning ─────────────────────────────────────────────────────────────────


@dataclass
class Finding:
    commit: str
    where: str
    kind: str
    what: str      # never a secret's value


def near_climb(text: str, cells: set[tuple[int, int]]) -> bool:
    nums = [float(x) for x in DECIMAL.findall(text)]
    return any(cell(a, b) in cells or cell(b, a) in cells for a, b in zip(nums, nums[1:]))


def scan_text(text: str, where: str, commit: str, src: Sources, out: list[Finding]) -> None:
    for _, label in src.secrets.find(text):
        out.append(Finding(commit, where, "secret", label))
    for hit, label in src.identifiers.find(text):
        out.append(Finding(commit, where, "identifier", f'"{hit}" ({label})'))
    for w in WORD.findall(text):
        origin = src.words.get(w.lower())
        if origin:
            out.append(Finding(commit, where, "private word", f'"{w.lower()}" (in {origin})'))
    for d in DIGITS.findall(text):
        if d in src.strava_ids:
            out.append(Finding(commit, where, "Strava id", f"{d} (one of your activities, segments or bikes)"))
    if src.climb_cells and near_climb(text, src.climb_cells):
        out.append(Finding(commit, where, "place", "coordinates near one of your climbs"))
    if SESSION_LINK.search(text):
        out.append(Finding(commit, where, "session link", "a Claude session link"))


def scan_bytes(data: bytes, where: str, commit: str, src: Sources, out: list[Finding]) -> None:
    for _, label in src.secrets.find_bytes(data):
        out.append(Finding(commit, where, "secret", label))
    for hit, label in src.identifiers.find_bytes(data):
        out.append(Finding(commit, where, "identifier", f'"{hit}" ({label})'))


def parse_patch(patch: bytes):
    """Added lines (path, line number, text) and binary paths of a patch.

    Handles plain and combined (`--cc`) diffs: a combined hunk header has one
    @ more per parent, and a line counts as added only when it is new against
    every parent (all of its prefix columns are +).
    """
    added, binaries = [], []
    path, in_header, width, line_no = None, False, 1, 0
    for raw in patch.split(b"\n"):
        line = raw.decode("utf-8", "replace")
        if line.startswith(("diff --git ", "diff --cc ", "diff --combined ")):
            path, in_header = None, True
            continue
        if in_header:
            if line.startswith("+++ "):
                p = line[4:]
                path = None if p == "/dev/null" else (p[2:] if p.startswith("b/") else p)
            elif line.startswith("Binary files ") and line.endswith(" differ"):
                m = re.search(r" and (?:b/)?(.+) differ$", line)
                if m and m.group(1) != "/dev/null":
                    binaries.append(m.group(1))
            elif line.startswith("@@"):
                in_header = False
            if in_header:
                continue
        if line.startswith("@@"):
            width = len(line) - len(line.lstrip("@")) - 1
            m = re.search(r"\+(\d+)(?:,\d+)? @", line)
            line_no = int(m.group(1)) if m else 0
            continue
        if path is None or len(line) < width:
            continue
        prefix = line[:width]
        if prefix == "+" * width:
            added.append((path, line_no, line[width:]))
            line_no += 1
        elif "-" not in prefix:
            line_no += 1
    return added, binaries


def ignored_paths(repo: Path, paths: list[str]) -> list[str]:
    if not paths:
        return []
    r = subprocess.run(["git", "-C", str(repo), "check-ignore", "--no-index", "--stdin", "-z"],
                       input="\0".join(paths).encode() + b"\0", capture_output=True)
    return [p for p in r.stdout.decode("utf-8", "replace").split("\0") if p]


def scan_commit(repo: Path, sha: str, src: Sources, out: list[Finding]) -> list[str]:
    """Scan one commit; returns the paths it adds or changes."""
    short = sha[:9]
    meta = git(repo, "show", "-s", "--format=%an <%ae>%x00%cn <%ce>%x00%B", sha)
    author, committer, message = meta.decode("utf-8", "replace").split("\0", 2)
    scan_text(author, "author", short, src, out)
    scan_text(committer, "committer", short, src, out)
    scan_text(message, "message", short, src, out)

    merge = len(git(repo, "rev-list", "--parents", "-n1", sha).split()) > 2
    paths = [p for p in git(repo, "diff-tree", "-r", "--root", "--no-commit-id", "--name-only",
                            "--diff-filter=d", "-z", *(["-c"] if merge else []), sha)
             .decode("utf-8", "replace").split("\0") if p]
    for p in paths:
        scan_text(p, f"{p} (file name)", short, src, out)
    for p in ignored_paths(repo, paths):
        out.append(Finding(short, p, "ignored path",
                           "a file .gitignore keeps out (personal config, private notes, raw data or secrets)"))

    patch = git(repo, "diff-tree", "-p", "--cc", "--root", "-M", "--unified=0",
                "--no-color", "--no-ext-diff", "--no-commit-id", sha)
    added, binaries = parse_patch(patch)
    for path, n, text in added:
        scan_text(text, f"{path}:{n}", short, src, out)
    for path in binaries:
        if path == DEMO_DB:
            continue  # read through R, by scan_demo_db()
        data = git(repo, "cat-file", "blob", f"{sha}:{path}", check=False)
        scan_bytes(data, f"{path} (binary)", short, src, out)
    return paths


def scan_worktree(repo: Path, src: Sources, out: list[Finding]) -> None:
    """Uncommitted changes: what `git diff HEAD` adds, and untracked files."""
    tag = "worktree"
    def listing(*args: str) -> list[str]:
        return [p for p in git(repo, *args, "-z").decode("utf-8", "replace").split("\0") if p]
    changed = listing("diff", "HEAD", "--name-only", "--diff-filter=d")
    untracked = listing("ls-files", "--others", "--exclude-standard")
    for p in changed + untracked:
        scan_text(p, f"{p} (file name)", tag, src, out)
    for p in ignored_paths(repo, changed):
        out.append(Finding(tag, p, "ignored path",
                           "a file .gitignore keeps out (personal config, private notes, raw data or secrets)"))
    added, binaries = parse_patch(git(repo, "diff", "HEAD", "-M", "--unified=0", "--no-color", "--no-ext-diff"))
    for path, n, text in added:
        scan_text(text, f"{path}:{n}", tag, src, out)
    for path in binaries:
        if (repo / path).is_file():
            scan_bytes((repo / path).read_bytes(), f"{path} (binary)", tag, src, out)
    for p in untracked:
        f = repo / p
        if not f.is_file():
            continue
        data = f.read_bytes()
        if is_binary(data):
            scan_bytes(data, f"{p} (binary)", tag, src, out)
        else:
            for n, text in enumerate(data.decode("utf-8", "replace").splitlines(), 1):
                scan_text(text, f"{p}:{n}", tag, src, out)


def scan_demo_db(repo: Path, rev: str, src: Sources, out: list[Finding]) -> None:
    """The text, coordinates and dates inside demo/demo.db at `rev`."""
    short = git(repo, "rev-parse", "--short=9", rev).decode().strip()
    blob = git(repo, "cat-file", "blob", f"{rev}:{DEMO_DB}", check=False)
    if not blob:
        out.append(Finding(short, DEMO_DB, "demo", f"no {DEMO_DB} at {rev}"))
        return
    with tempfile.TemporaryDirectory() as tmp:
        db, dump = Path(tmp) / "demo.db", Path(tmp) / "dump.txt"
        db.write_bytes(blob)
        try:
            r = subprocess.run(["Rscript", "tools/dump_db_text.R", str(db), str(dump)],
                               cwd=repo, capture_output=True)
        except FileNotFoundError:
            raise GuardError(f"Rscript not found: {DEMO_DB} can't be checked") from None
        if r.returncode != 0:
            tail = r.stderr.decode("utf-8", "replace").strip().splitlines()[-3:]
            raise GuardError(f"tools/dump_db_text.R failed on {DEMO_DB}: " + " / ".join(tail))
        lines = dump.read_text(encoding="utf-8", errors="replace").splitlines()
    where = f"{DEMO_DB} (inside)"
    start = next((ln.split("\t")[1] for ln in lines if ln.startswith("#demo_start\t")), None)
    if start is None:
        out.append(Finding(short, where, "demo", "DEMO$start not found in demo/make_demo_landing.R"))
    for ln in lines:
        if ln.startswith("#mindate\t"):
            _, table, column, first = ln.split("\t")
            if start and table.startswith(SOURCE_TABLES) and first[:10] < start:
                out.append(Finding(short, where, "date",
                                   f"{table}.{column} starts {first[:10]}, before the demo's first day ({start})"))
        elif ln.startswith("#coord\t"):
            _, a, b = ln.split("\t")
            if src.climb_cells and near_climb(f"{float(a):.3f} {float(b):.3f}", src.climb_cells):
                out.append(Finding(short, where, "place", "coordinates near one of your climbs"))
    scan_text("\n".join(ln for ln in lines if not ln.startswith("#")), where, short, src, out)


# ── what is being pushed ─────────────────────────────────────────────────────


def commits_to_push(repo: Path, remote: str, stdin_lines: list[str]) -> list[tuple[str, str, str]]:
    """(commit, remote ref, pushed tip) for every commit the remote doesn't have yet."""
    todo = []
    for line in stdin_lines:
        parts = line.split()
        if len(parts) != 4 or parts[1] == ZERO:  # a deletion pushes nothing
            continue
        _, local_sha, remote_ref, remote_sha = parts
        args = ["rev-list", "--reverse", local_sha, "--not", f"--remotes={remote}"]
        if remote_sha != ZERO and git_ok(repo, "cat-file", "-e", remote_sha):
            args.append(remote_sha)
        for sha in git(repo, *args).decode().split():
            todo.append((sha, remote_ref, local_sha))
    return todo


def report(findings: list[Finding], scope: str, notes: list[str]) -> int:
    for n in notes:
        print(f"leak guard: note: {n}", file=sys.stderr)
    if not findings:
        print(f"leak guard: {scope} checked, nothing private found.", file=sys.stderr)
        return 0
    groups: dict[tuple[str, str, str], list] = {}
    for f in findings:
        g = groups.setdefault((f.commit, f.kind, f.what), [f.where, 0])
        g[1] += 1
    print(f"leak guard: {len(groups)} finding(s) in {scope}:", file=sys.stderr)
    for (commit, kind, what), (where, count) in groups.items():
        more = f" (+{count - 1} more)" if count > 1 else ""
        print(f"  {commit}  {where}{more}  {kind}: {what}", file=sys.stderr)
    print("Stopped. A false alarm: add an `allow` row to config/leak_guard.csv. "
          "To push anyway, after checking by hand: git push --no-verify", file=sys.stderr)
    return 1


def summary(src: Sources) -> int:
    def by_label(n: Needles) -> str:
        counts: dict[str, int] = {}
        for label in n.labels.values():
            counts[label] = counts.get(label, 0) + 1
        return "; ".join(f"{k}{f' ×{v}' if v > 1 else ''}" for k, v in sorted(counts.items()))
    print(f"secrets ({len(src.secrets.labels)}): {by_label(src.secrets)}")
    print(f"identifiers ({len(src.identifiers.labels)}): {by_label(src.identifiers)}")
    print(f"private words: {len(src.words)} (config words not among the {src.public_words} public ones)")
    print(f"Strava ids: {len(src.strava_ids)}; climb area: {len(src.climb_cells)} grid cells")
    for n in src.notes:
        print(f"note: {n}")
    return 0


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser(description="Stop a push that would publish private data.")
    ap.add_argument("revs", nargs="*", help="commits to check, as for git rev-list "
                    "(default: those not on the remote yet)")
    ap.add_argument("--pre-push", nargs=2, metavar=("REMOTE", "URL"),
                    help="run as git's pre-push hook (refs to push on stdin)")
    ap.add_argument("--remote", default="origin", help="the public remote (default: origin)")
    ap.add_argument("--demo", metavar="REV", help=f"also check the text inside {DEMO_DB} at REV")
    ap.add_argument("--worktree", action="store_true",
                    help="check the uncommitted changes instead (git diff HEAD, untracked files)")
    ap.add_argument("--text", metavar="FILE", nargs="+",
                    help="check these files' text instead, e.g. a pull request's description before posting it")
    ap.add_argument("--summary", action="store_true", help="say what is looked for (counts only)")
    args = ap.parse_args(argv)

    repo = Path(git(Path.cwd(), "rev-parse", "--show-toplevel").decode().strip())
    remote = args.pre_push[0] if args.pre_push else args.remote
    src = load_sources(repo, remote)
    if args.summary:
        return summary(src)

    findings: list[Finding] = []
    if args.worktree:
        scan_worktree(repo, src, findings)
        return report(findings, "the uncommitted changes", src.notes)
    if args.text:
        for name in args.text:
            for n, line in enumerate(Path(name).read_text(encoding="utf-8", errors="replace").splitlines(), 1):
                scan_text(line, f"{name}:{n}", "text", src, findings)
        return report(findings, f"{len(args.text)} file(s)", src.notes)

    demo_tips: set[str] = set()
    if args.pre_push:
        todo = commits_to_push(repo, remote, sys.stdin.read().splitlines())
    else:
        revs = args.revs or ["HEAD", "--not", f"--remotes={remote}"]
        todo = [(sha, "", "") for sha in git(repo, "rev-list", "--reverse", *revs).decode().split()]

    for sha, remote_ref, tip in todo:
        paths = scan_commit(repo, sha, src, findings)
        if remote_ref == "refs/heads/demo" and DEMO_DB in paths:
            demo_tips.add(tip)
    if args.demo:
        demo_tips.add(args.demo)
    for tip in sorted(demo_tips):
        scan_demo_db(repo, tip, src, findings)
    scope = f"{len(todo)} commit(s)" + (f" and {DEMO_DB}" if demo_tips else "")
    return report(findings, scope, src.notes)


if __name__ == "__main__":
    try:
        sys.exit(main(sys.argv[1:]))
    except GuardError as e:
        print(f"leak guard: {e}. Stopped; nothing was checked fully. "
              "To push anyway, after checking by hand: git push --no-verify", file=sys.stderr)
        sys.exit(2)

"""Unit tests for python/fetch_garmin_api.py (synthetic data only, no network)."""

import contextlib
import fcntl
import io
import json
import os
import sys
import tempfile
import unittest
from datetime import date, timedelta
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "python"))
import fetch_garmin_api as fga


class TestDateRangeAndOverlap(unittest.TestCase):
    def test_initial_fetch_defaults_to_30_days(self):
        with tempfile.TemporaryDirectory() as d:
            start, end = fga.resolve_date_range(today=date(2030, 4, 15), output_dir=Path(d))
            self.assertEqual((start, end), (date(2030, 3, 16), date(2030, 4, 14)))

    def test_weekly_fetch_overlaps_21_days_and_bridges_missed_weeks(self):
        with tempfile.TemporaryDirectory() as d:
            p = Path(d)
            (p / "2030-03-01_2030-04-07_garmin_api.json").write_text("[]")
            # Normal 7-day cadence: starts 20 days before prior end (21-day overlap)
            start, end = fga.resolve_date_range(today=date(2030, 4, 15), output_dir=p)
            self.assertEqual((start, end), (date(2030, 3, 18), date(2030, 4, 14)))

            # Missed 3 weeks: automatically bridges the whole gap + 21-day overlap
            start, end = fga.resolve_date_range(today=date(2030, 4, 29), output_dir=p)
            self.assertEqual((start, end), (date(2030, 3, 18), date(2030, 4, 28)))

    def test_weekly_runs_fetch_each_day_four_times(self):
        with tempfile.TemporaryDirectory() as d:
            p = Path(d)
            (p / "2030-01-01_2030-01-31_garmin_api.json").write_text("[]")
            fetches = []
            for week in range(1, 7):
                start, end = fga.resolve_date_range(
                    today=date(2030, 2, 1) + timedelta(weeks=week), output_dir=p)
                (p / f"{start}_{end}_garmin_api.json").write_text("[]")
                fetches.append((start, end))
            for i in range(7):  # every day of the first new week
                day = date(2030, 2, 1) + timedelta(days=i)
                self.assertEqual(sum(s <= day <= e for s, e in fetches), 4, day)

    def test_auto_gap_is_capped_at_max_auto_days(self):
        with tempfile.TemporaryDirectory() as d:
            p = Path(d)
            (p / "2029-01-01_2029-01-31_garmin_api.json").write_text("[]")
            start, end = fga.resolve_date_range(today=date(2030, 4, 15), output_dir=p, max_auto_days=90)
            self.assertEqual((end - start).days + 1, 90)
            self.assertEqual(end, date(2030, 4, 14))

    def test_days_beyond_the_cap_are_named_with_the_command_that_fetches_them(self):
        def printed(today, **kwargs):
            with contextlib.redirect_stdout(io.StringIO()) as out:
                start, _ = fga.resolve_date_range(today=today, output_dir=p, **kwargs)
            return start, out.getvalue()

        with tempfile.TemporaryDirectory() as d:
            p = Path(d)
            (p / "2030-01-01_2030-01-31_garmin_api.json").write_text("[]")
            start, out = printed(date(2030, 7, 1))
            self.assertEqual(start, date(2030, 4, 2))
            self.assertIn("--start 2030-02-01 --end 2030-04-01", out)
            # One day too many, then none: the cap only shortens the overlap
            self.assertIn("--start 2030-02-01 --end 2030-02-01", printed(date(2030, 5, 3))[1])
            self.assertEqual(printed(date(2030, 5, 2)), (date(2030, 2, 1), ""))
            # A normal week, and a range asked for
            self.assertEqual(printed(date(2030, 2, 8))[1], "")
            self.assertEqual(printed(date(2030, 7, 1), days=10)[1], "")

    def test_explicit_days_and_validation(self):
        with tempfile.TemporaryDirectory() as d:
            start, end = fga.resolve_date_range(days=10, today=date(2030, 4, 15), output_dir=Path(d))
            self.assertEqual((start, end), (date(2030, 4, 5), date(2030, 4, 14)))
            with self.assertRaises(ValueError):
                fga.resolve_date_range(start="2030-04-20", end="2030-04-10", output_dir=Path(d))
            with self.assertRaises(ValueError):
                fga.resolve_date_range(days=0, output_dir=Path(d))


class TestAtomicWriteAndTimestamps(unittest.TestCase):
    def test_write_json_is_atomic_and_leaves_no_tmp(self):
        with tempfile.TemporaryDirectory() as d:
            out = Path(d) / "2030-01-01_2030-01-02_garmin_api.json"
            fga.write_json(out, [{"date": "2030-01-01", "steps": 5000}])
            self.assertEqual(json.loads(out.read_text()), [{"date": "2030-01-01", "steps": 5000}])
            self.assertEqual(list(Path(d).glob("*.tmp")), [])

    def test_ms_to_utc_and_local(self):
        self.assertIsNone(fga.ms_to_utc(None))
        self.assertIsNone(fga.ms_to_local(None))
        self.assertEqual(fga.ms_to_utc(0), "1970-01-01T00:00:00+00:00")
        self.assertEqual(fga.ms_to_local(0), "1970-01-01T00:00:00")


class TestNonInteractiveAuthAndLocking(unittest.TestCase):
    def test_non_interactive_expired_tokens_without_creds_exits_cleanly(self):
        with tempfile.TemporaryDirectory() as d:
            token_dir = Path(d) / "tokens"
            fake_garmin = mock.MagicMock()
            fake_garmin.login.side_effect = RuntimeError("expired")
            with (
                mock.patch.object(fga, "TOKEN_DIR", token_dir),
                mock.patch.object(fga, "Garmin", return_value=fake_garmin),
                mock.patch.dict(os.environ, {}, clear=True),
            ):
                with self.assertRaises(SystemExit) as ctx:
                    fga.authenticate(non_interactive=True)
                self.assertIn("no interactive terminal", str(ctx.exception))

    def test_non_interactive_mfa_callback_exits_cleanly(self):
        with tempfile.TemporaryDirectory() as d:
            token_dir = Path(d) / "tokens"
            calls = {"n": 0}

            def ctor(*args, **kwargs):
                calls["n"] += 1
                if calls["n"] == 1:
                    g = mock.MagicMock()
                    g.login.side_effect = RuntimeError("expired")
                    return g
                g = mock.MagicMock()
                g.login.side_effect = lambda: kwargs["prompt_mfa"]()
                return g

            with (
                mock.patch.object(fga, "TOKEN_DIR", token_dir),
                mock.patch.object(fga, "Garmin", side_effect=ctor),
                mock.patch.dict(os.environ, {"GARMIN_EMAIL": "a@example.com", "GARMIN_PASSWORD": "pw"}),
            ):
                with self.assertRaises(SystemExit) as ctx:
                    fga.authenticate(non_interactive=True)
                self.assertIn("requires MFA", str(ctx.exception))

    def test_saved_token_login_relocks_token_dir_after_refresh(self):
        with tempfile.TemporaryDirectory() as d:
            token_dir = Path(d) / "tokens"
            token_dir.mkdir(mode=0o700)
            tok = token_dir / "garmin_tokens.json"

            def login_that_loosens_mode(_store):
                tok.write_text("{}")
                tok.chmod(0o644)

            fake_garmin = mock.MagicMock()
            fake_garmin.login.side_effect = login_that_loosens_mode
            with (
                mock.patch.object(fga, "TOKEN_DIR", token_dir),
                mock.patch.object(fga, "Garmin", return_value=fake_garmin),
            ):
                fga.authenticate(non_interactive=True)
            self.assertEqual(tok.stat().st_mode & 0o777, 0o600)

    def test_concurrent_fetch_exits_when_lock_is_held(self):
        with tempfile.TemporaryDirectory() as d:
            out_dir = Path(d)
            lock_path = out_dir / ".fetch.lock"
            with open(lock_path, "w") as held:
                fcntl.flock(held, fcntl.LOCK_EX | fcntl.LOCK_NB)
                with (
                    mock.patch.object(fga, "OUTPUT_DIR", out_dir),
                    mock.patch.object(fga, "LOCK_FILE", lock_path),
                    mock.patch.object(sys, "argv", ["fetch_garmin_api.py", "--days", "1"]),
                ):
                    with self.assertRaises(SystemExit) as ctx:
                        fga.main()
                    self.assertIn("already running", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()

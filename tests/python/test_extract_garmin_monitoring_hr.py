"""Unit tests for python/extract_garmin_monitoring_hr.py (synthetic data only)."""

import sys
import unittest
from pathlib import Path
from unittest import mock

import fitdecode

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "python"))
import extract_garmin_monitoring_hr as egm


class _FakeFrame(fitdecode.FitDataMessage):
    """Minimal FitDataMessage stand-in for testing monitoring_hr() without binary FIT fixtures."""

    def __init__(self, name: str, values: dict):
        self._name = name
        self._values = values

    @property
    def name(self):
        return self._name

    def has_field(self, field_name):
        return field_name in self._values

    def get_value(self, field_name, fallback=None, raw_value=False):
        return self._values.get(field_name, fallback)


class _FakeReader:
    def __init__(self, frames):
        self._frames = frames

    def __enter__(self):
        return iter(self._frames)

    def __exit__(self, *exc):
        return False


class TestMonitoringHrExtraction(unittest.TestCase):
    def test_non_monitoring_fit_file_returns_empty(self):
        frames = [
            _FakeFrame("file_id", {"type": "activity", "product": "watch_x"}),
            _FakeFrame("monitoring", {"timestamp": 1000, "heart_rate": 60}),
        ]
        with mock.patch.object(egm.fitdecode, "FitReader", return_value=_FakeReader(frames)):
            self.assertEqual(egm.monitoring_hr(b"fake"), [])

    def test_reconstructs_timestamp_16_including_rollover_and_skips_zero_hr(self):
        # Base timestamp near a 16-bit boundary: low 16 bits = 0xFFF0
        base = 0x0010_FFF0
        frames = [
            _FakeFrame("file_id", {"type": "monitoring_b", "product": "watch_x"}),
            _FakeFrame("monitoring_info", {"timestamp": base}),
            # +16 seconds -> wraps 16-bit counter to 0x0000
            _FakeFrame("monitoring", {"timestamp_16": 0x0000, "heart_rate": 58}),
            # Zero HR should be skipped
            _FakeFrame("monitoring", {"timestamp_16": 0x003C, "heart_rate": 0}),
            # Full timestamp message
            _FakeFrame("monitoring", {"timestamp": base + 120, "heart_rate": 62}),
        ]
        with mock.patch.object(egm.fitdecode, "FitReader", return_value=_FakeReader(frames)):
            rows = egm.monitoring_hr(b"fake")

        self.assertEqual(rows, [
            (base + 16 + egm.FIT_EPOCH, 58, "watch_x"),
            (base + 120 + egm.FIT_EPOCH, 62, "watch_x"),
        ])


if __name__ == "__main__":
    unittest.main()

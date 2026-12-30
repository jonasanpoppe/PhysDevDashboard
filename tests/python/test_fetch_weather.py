"""Unit tests for python/fetch_weather.py (synthetic data only, no network)."""

import json
import sys
import tempfile
import unittest
from pathlib import Path

import httpx

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "python"))
import fetch_weather as fw


class TestWeatherHelpers(unittest.TestCase):
    def test_cell_rounds_to_tenth_degree(self):
        self.assertEqual(fw.cell(50.84), 50.8)
        self.assertEqual(fw.cell(50.86), 50.9)
        self.assertEqual(fw.cell(-3.74), -3.7)

    def test_ride_request_deduplicates_cells_and_starts_day_before(self):
        detail = {"start_date": "2030-05-10T08:30:00Z", "elapsed_time": 7200}
        stream = {"latlng": {"data": [[50.11, 3.11], [50.12, 3.12], [50.21, 3.11]]}}
        req = fw.ride_request(detail, stream)
        self.assertEqual(req["cells"], [[50.1, 3.1], [50.2, 3.1]])
        self.assertEqual(req["dates"], ["2030-05-09", "2030-05-10"])

    def test_ride_request_returns_none_without_gps(self):
        detail = {"start_date": "2030-05-10T08:30:00Z", "elapsed_time": 3600}
        self.assertIsNone(fw.ride_request(detail, {}))
        self.assertIsNone(fw.ride_request(detail, {"latlng": {"data": []}}))

    def test_complete_checks_cells_dates_and_all_hourly_variables(self):
        with tempfile.TemporaryDirectory() as d:
            p = Path(d) / "101.json"
            req = {"cells": [[50.1, 3.1]], "dates": ["2030-05-09", "2030-05-10"]}
            self.assertFalse(fw.complete(p, req))

            full_hourly = {v: [1.0] for v in fw.HOURLY}
            fw.write_json(p, {**req, "response": [{"hourly": full_hourly}]})
            self.assertTrue(fw.complete(p, req))

            # Missing one variable -> incomplete
            partial = {k: v for k, v in full_hourly.items() if k != "precipitation"}
            fw.write_json(p, {**req, "response": [{"hourly": partial}]})
            self.assertFalse(fw.complete(p, req))

            # Different cell set -> incomplete
            self.assertFalse(fw.complete(p, {"cells": [[50.2, 3.1]], "dates": req["dates"]}))

    def test_fetch_normalizes_single_and_multi_cell_and_handles_429(self):
        req_one = {"cells": [[50.1, 3.1]], "dates": ["2030-05-09", "2030-05-10"]}
        req_two = {"cells": [[50.1, 3.1], [50.2, 3.1]], "dates": ["2030-05-09", "2030-05-10"]}

        def handler(request: httpx.Request) -> httpx.Response:
            lats = request.url.params["latitude"].split(",")
            if lats == ["99.0"]:
                return httpx.Response(429)
            if len(lats) == 1:
                return httpx.Response(200, json={"hourly": {"temperature_2m": [15.0]}})
            return httpx.Response(200, json=[{"hourly": {"temperature_2m": [15.0]}},
                                             {"hourly": {"temperature_2m": [14.0]}}])

        with httpx.Client(transport=httpx.MockTransport(handler)) as client:
            one = fw.fetch(client, req_one)
            self.assertIsInstance(one, list)
            self.assertEqual(len(one), 1)
            two = fw.fetch(client, req_two)
            self.assertEqual(len(two), 2)
            with self.assertRaises(SystemExit) as ctx:
                fw.fetch(client, {"cells": [[99.0, 0.0]], "dates": ["2030-05-09", "2030-05-10"]})
            self.assertEqual(ctx.exception.code, 2)

    def test_write_json_is_atomic(self):
        with tempfile.TemporaryDirectory() as d:
            p = Path(d) / "weather.json"
            fw.write_json(p, {"ok": True})
            self.assertEqual(json.loads(p.read_text()), {"ok": True})
            self.assertEqual(list(Path(d).glob("*.tmp")), [])


if __name__ == "__main__":
    unittest.main()

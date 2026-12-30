"""Unit tests for python/fetch_strava_api.py (synthetic data only, no network)."""

import json
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

import httpx

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "python"))
import fetch_strava_api as fsa


class TestTokensAndRateLimits(unittest.TestCase):
    def test_access_token_reuses_valid_cache_and_rotates_expired(self):
        with tempfile.TemporaryDirectory() as d:
            tok_file = Path(d) / ".strava" / "tokens.json"
            with mock.patch.object(fsa, "TOKEN_FILE", tok_file):
                future = int(time.time()) + 3600
                fsa.save_tokens({"access_token": "cached", "refresh_token": "r1",
                                 "expires_at": future, "scope": "read"})
                self.assertEqual(tok_file.stat().st_mode & 0o777, 0o600)
                self.assertEqual(tok_file.parent.stat().st_mode & 0o777, 0o700)

                tok, exp = fsa.access_token()
                self.assertEqual((tok, exp), ("cached", future))

                # Expired token triggers refresh and rotates refresh_token
                fsa.save_tokens({"access_token": "old", "refresh_token": "r1",
                                 "expires_at": int(time.time()) - 10, "scope": "read"})
                new_exp = int(time.time()) + 7200
                fake_resp = mock.MagicMock()
                fake_resp.json.return_value = {
                    "access_token": "fresh", "refresh_token": "r2", "expires_at": new_exp
                }
                with (
                    mock.patch.object(fsa, "client_credentials", return_value=("id", "sec")),
                    mock.patch.object(fsa.httpx, "post", return_value=fake_resp),
                ):
                    tok, exp = fsa.access_token()
                self.assertEqual((tok, exp), ("fresh", new_exp))
                saved = json.loads(tok_file.read_text())
                self.assertEqual(saved["refresh_token"], "r2")
                self.assertEqual(saved["scope"], "read")

    def test_limit_state_checks_overall_and_read_headers(self):
        api = object.__new__(fsa.Strava)
        r_ok = httpx.Response(200, headers={"X-RateLimit-Limit": "200,2000", "X-RateLimit-Usage": "50,100"})
        self.assertIsNone(api._limit_state(r_ok))

        r_15 = httpx.Response(200, headers={"X-ReadRateLimit-Limit": "100,1000", "X-ReadRateLimit-Usage": "100,100"})
        self.assertEqual(api._limit_state(r_15), "15min")

        r_day = httpx.Response(200, headers={"X-RateLimit-Limit": "200,2000", "X-RateLimit-Usage": "10,2000"})
        self.assertEqual(api._limit_state(r_day), "day")


class TestStravaClientAndBackfill(unittest.TestCase):
    def _make_api(self, handler):
        api = object.__new__(fsa.Strava)
        api.client = httpx.Client(transport=httpx.MockTransport(handler))
        api.token = "tok1"
        api.expires_at = int(time.time()) + 3600
        api.calls = 0
        return api

    def test_get_retries_5xx_refreshes_401_and_returns_404(self):
        calls = {"n": 0}

        def handler(request: httpx.Request) -> httpx.Response:
            calls["n"] += 1
            if request.url.path.endswith("/flaky"):
                return httpx.Response(503) if calls["n"] == 1 else httpx.Response(200, json={"ok": True})
            if request.url.path.endswith("/auth"):
                if request.headers["Authorization"] == "Bearer tok1":
                    return httpx.Response(401)
                return httpx.Response(200, json={"authed": True})
            return httpx.Response(404)

        api = self._make_api(handler)
        try:
            with (
                mock.patch.object(fsa.time, "sleep"),
                mock.patch.object(fsa, "access_token", return_value=("tok2", int(time.time()) + 3600)),
            ):
                st, data = api.get("/flaky")
                self.assertEqual((st, data), (200, {"ok": True}))
                st, data = api.get("/auth")
                self.assertEqual((st, data), (200, {"authed": True}))
                st, data = api.get("/missing")
                self.assertEqual((st, data), (404, None))
        finally:
            api.close()

    def test_known_activities_prefers_later_fetch_and_backfill_writes_markers(self):
        with tempfile.TemporaryDirectory() as d:
            out_dir = Path(d)
            (out_dir / "2030-01-01T100000Z_strava_activities.json").write_text(
                json.dumps([{"id": 1, "name": "Old"}, {"id": 2, "name": "Two"}])
            )
            (out_dir / "2030-01-02T100000Z_strava_activities.json").write_text(
                json.dumps([{"id": 1, "name": "New"}])
            )
            with mock.patch.object(fsa, "OUTPUT_DIR", out_dir):
                acts = fsa.known_activities()
            self.assertEqual(acts[1]["name"], "New")
            self.assertEqual(acts[2]["name"], "Two")

            # Backfill skips existing files, writes 200 payload and 404 marker
            details = out_dir / "details"
            details.mkdir()
            (details / "1.json").write_text(json.dumps({"id": 1, "cached": True}))

            def handler(request: httpx.Request) -> httpx.Response:
                if request.url.path.endswith("/2"):
                    return httpx.Response(200, json={"id": 2, "calories": 500})
                return httpx.Response(404)

            api = self._make_api(handler)
            try:
                fsa.backfill(api, "details", details, [1, 2, 3], lambda i: f"/activities/{i}")
            finally:
                api.close()
            self.assertEqual(json.loads((details / "1.json").read_text()), {"id": 1, "cached": True})
            self.assertEqual(json.loads((details / "2.json").read_text())["calories"], 500)
            self.assertEqual(json.loads((details / "3.json").read_text()), {"id": 3, "_status": 404})


if __name__ == "__main__":
    unittest.main()

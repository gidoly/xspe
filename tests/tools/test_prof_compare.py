#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/prof/compare_runs.py."""

from __future__ import annotations

import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

PROF_DIR = Path(__file__).resolve().parents[2] / "tools" / "prof"
if str(PROF_DIR) not in sys.path:
    sys.path.insert(0, str(PROF_DIR))

import compare_runs  # noqa: E402


def _run_compare(argv: list[str]) -> tuple[int, str, str]:
    out = io.StringIO()
    err = io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        rc = compare_runs.main(argv)
    return rc, out.getvalue(), err.getvalue()


class CompareRunsTests(unittest.TestCase):
    BASE_LOG = "\n".join(
        [
            "console=nx gpu=vk",
            "stats: frame=1 frame_ms=10.0 finish_ms=1.0 wait_ms=0.5 upload_ms=1.0 dispatch_ms=2.0 dispatches=100 dispatch_skipped=10 uploads=5 waits=2",
            "stats: frame=2 frame_ms=10.0 finish_ms=1.0 wait_ms=0.5 upload_ms=1.0 dispatch_ms=2.0 dispatches=100 dispatch_skipped=10 uploads=5 waits=2",
        ]
    )
    BETTER_LOG = "\n".join(
        [
            "console=nx gpu=vk",
            "stats: frame=1 frame_ms=8.0 finish_ms=0.8 wait_ms=0.4 upload_ms=0.8 dispatch_ms=1.5 dispatches=100 dispatch_skipped=5 uploads=4 waits=1",
            "stats: frame=2 frame_ms=8.0 finish_ms=0.8 wait_ms=0.4 upload_ms=0.8 dispatch_ms=1.5 dispatches=100 dispatch_skipped=5 uploads=4 waits=1",
        ]
    )
    FRAME_REGR_LOG = "\n".join(
        [
            "console=nx gpu=vk",
            "stats: frame=1 frame_ms=12.0 dispatches=100 dispatch_skipped=10 uploads=5 waits=2",
            "stats: frame=2 frame_ms=12.0 dispatches=100 dispatch_skipped=10 uploads=5 waits=2",
        ]
    )
    SLOW_REGR_LOG = "\n".join(
        [
            "console=nx gpu=vk",
            "stats: frame=1 frame_ms=18.0 dispatches=100 dispatch_skipped=10 uploads=5 waits=2",
            "stats: frame=2 frame_ms=2.0 dispatches=100 dispatch_skipped=10 uploads=5 waits=2",
        ]
    )

    def _write_logs(self, tmp: str, base_text: str, cand_text: str) -> tuple[str, str]:
        base = Path(tmp) / "base.log"
        cand = Path(tmp) / "cand.log"
        base.write_text(base_text, encoding="utf-8")
        cand.write_text(cand_text, encoding="utf-8")
        return str(base), str(cand)

    def test_improvement_pass_markdown_and_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b, c = self._write_logs(tmp, self.BASE_LOG, self.BETTER_LOG)

            rc, out_txt, err = _run_compare([b, c, "--label", "nx/vk-ab"])
            self.assertEqual(rc, 0)
            self.assertEqual(err, "")
            self.assertIn("VERDICT: PASS", out_txt)

            rc, out_md, _ = _run_compare([b, c, "--format", "markdown", "--label", "nx/vk-ab"])
            self.assertEqual(rc, 0)
            self.assertIn("| Metric | Baseline | Candidate | Delta | % Delta |", out_md)
            self.assertIn("**Verdict:** **PASS**", out_md)
            self.assertIn("`avg_frame_ms`", out_md)

            rc, out_json, _ = _run_compare([b, c, "--format", "json", "--label", "nx/vk-ab"])
            self.assertEqual(rc, 0)
            data = json.loads(out_json)
            self.assertEqual(data["verdict"], "pass")
            self.assertEqual(data["regressions"], [])
            self.assertEqual(data["baseline"]["avg_frame_ms"], 10.0)
            self.assertEqual(data["candidate"]["avg_frame_ms"], 8.0)
            self.assertEqual(data["deltas"]["avg_frame_ms"]["delta_pct"], -20.0)
            self.assertEqual(data["candidate"]["dispatches"], 200)
            self.assertEqual(data["candidate"]["dispatch_skipped"], 10)
            self.assertEqual(data["candidate"]["uploads"], 8)
            self.assertEqual(data["candidate"]["waits"], 2)

    def test_frame_time_regression(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b, c = self._write_logs(tmp, self.BASE_LOG, self.FRAME_REGR_LOG)
            rc, out_json, _ = _run_compare([b, c, "--format", "json"])
            self.assertEqual(rc, 1)
            data = json.loads(out_json)
            self.assertEqual(data["verdict"], "regression")
            self.assertTrue(any("frame time" in r.lower() for r in data["regressions"]))

    def test_slow_frame_regression(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b, c = self._write_logs(tmp, self.BASE_LOG, self.SLOW_REGR_LOG)
            rc, out_json, _ = _run_compare([b, c, "--format", "json"])
            self.assertEqual(rc, 1)
            data = json.loads(out_json)
            self.assertEqual(data["verdict"], "regression")
            self.assertTrue(any("slow frames" in r.lower() for r in data["regressions"]))

    def test_custom_frame_threshold_override(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b, c = self._write_logs(tmp, self.BASE_LOG, self.FRAME_REGR_LOG)
            rc, out_json, _ = _run_compare(
                [b, c, "--max-frame-regression-pct", "25", "--format", "json"]
            )
            self.assertEqual(rc, 0)
            data = json.loads(out_json)
            self.assertEqual(data["verdict"], "pass")

    def test_empty_or_unparseable_log_exit_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b, c = self._write_logs(tmp, self.BASE_LOG, "just some unrelated text\n")
            rc, _out, err = _run_compare([b, c])
            self.assertEqual(rc, 2)
            self.assertIn("unparseable", err.lower())


if __name__ == "__main__":
    unittest.main()

#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# Copyright 2026 the xspe contributors
"""Unit tests for tools/prof/{disasm,gpu_budget,gpu_trace_diff}.py."""

from __future__ import annotations

import json
import math
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

PROF_DIR = Path(__file__).resolve().parents[2] / "tools" / "prof"


def run_tool(script: str, *args: str, stdin_text: str | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(PROF_DIR / script), *args],
        input=stdin_text,
        capture_output=True,
        text=True,
        check=False,
    )


def write_ppm(path: Path, width: int, height: int, pixels: list[tuple[int, int, int]]) -> None:
    assert len(pixels) == width * height
    body = bytearray()
    for r, g, b in pixels:
        body.extend((r, g, b))
    header = f"P6\n# test ppm\n{width} {height}\n255\n".encode("ascii")
    path.write_bytes(header + bytes(body))


def read_ppm(path: Path) -> tuple[int, int, bytes]:
    data = path.read_bytes()
    header_end = data.index(b"\n255\n") + 5
    lines = data[:header_end].decode("ascii").splitlines()
    w, h = map(int, lines[1].split())
    return w, h, data[header_end:]


class TestDisasm(unittest.TestCase):
    def test_dry_run_multi_arch(self) -> None:
        cases = [
            ("aarch64", "aarch64", "000080d2 c0035fd6"),
            ("ppc", "powerpc", "38600001 4e800020"),
            ("mips", "mips", "24020001 03e00008"),
            ("x86_64", "x86_64", "b8 01 00 00 00 c3"),
        ]
        for arch, expected_marker, hex_bytes in cases:
            with self.subTest(arch=arch):
                res = run_tool("disasm.py", "--arch", arch, "--addr", "0x1000", "--hex", hex_bytes, "--dry-run")
                self.assertEqual(res.returncode, 0, res.stderr)
                self.assertIn("objdump", res.stdout)
                self.assertIn("0x1000", res.stdout)
                self.assertIn(expected_marker, res.stdout)

    def test_fallback_endian_word_dump(self) -> None:
        # 0x12345678 in BE vs LE
        res_be = run_tool(
            "disasm.py", "--arch", "ppc", "--endian", "be", "--addr", "0x2000",
            "--hex", "12 34 56 78", "--fallback",
        )
        self.assertEqual(res_be.returncode, 0, res_be.stderr)
        self.assertIn("BE", res_be.stdout)
        self.assertIn("00002000:", res_be.stdout)
        self.assertIn("[12345678]", res_be.stdout)

        res_le = run_tool(
            "disasm.py", "--arch", "aarch64", "--endian", "le", "--addr", "0x3000",
            "--hex", "78 56 34 12", "--fallback",
        )
        self.assertEqual(res_le.returncode, 0, res_le.stderr)
        self.assertIn("LE", res_le.stdout)
        self.assertIn("00003000:", res_le.stdout)
        self.assertIn("[12345678]", res_le.stdout)

    def test_fallback_file_slice(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            bin_path = Path(tmp) / "sample.bin"
            bin_path.write_bytes(bytes.fromhex("00 11 22 33 44 55 66 77"))
            res = run_tool(
                "disasm.py", "--arch", "mipsel", "--file", str(bin_path),
                "--offset", "4", "--len", "4", "--fallback",
            )
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertIn("[77665544]", res.stdout)


class TestGpuBudget(unittest.TestCase):
    SAMPLE_LOG = """\
prof: vk frame=20.0 ms finishes=6.5 ms uploads=20.0 MiB skipped_dispatches=2 slow=4/40 desc_hits=90 desc_misses=10
prof: dx12 frame=12.0 ms finishes=1.5 ms uploads=4.0 MiB skipped_dispatches=0 slow=1/100 desc_hits=80 desc_misses=20
prof: mtl frame=10.5 ms finishes=1.0 ms uploads=2.5 MiB skipped_dispatches=0 slow=0/60
prof: sw frame=28.0 ms finishes=0.0 ms uploads=0.5 MiB skipped_dispatches=0 slow=10/50
"""

    def test_60fps_vs_30fps_and_json(self) -> None:
        res60 = run_tool("gpu_budget.py", "--target-fps", "60", "--json", stdin_text=self.SAMPLE_LOG)
        self.assertEqual(res60.returncode, 0, res60.stderr)
        data60 = json.loads(res60.stdout)
        by_backend = {item["backend"]: item for item in data60["backends"]}
        self.assertEqual(set(by_backend.keys()), {"vk", "dx12", "mtl", "sw"})

        vk = by_backend["vk"]
        self.assertFalse(vk["ok"])
        vk_flags = " ".join(vk["flags"])
        self.assertIn("over_budget", vk_flags)
        self.assertIn("finishes_high", vk_flags)
        self.assertIn("uploads_high", vk_flags)
        self.assertIn("skipped_dispatches", vk_flags)
        self.assertIn("slow_frames_high", vk_flags)
        self.assertAlmostEqual(vk["desc_hit_pct"], 90.0, places=2)

        self.assertTrue(by_backend["dx12"]["ok"])
        self.assertTrue(by_backend["mtl"]["ok"])
        self.assertFalse(by_backend["sw"]["ok"])

        res30 = run_tool("gpu_budget.py", "--target-fps", "30", "--json", stdin_text=self.SAMPLE_LOG)
        self.assertEqual(res30.returncode, 0, res30.stderr)
        data30 = json.loads(res30.stdout)
        by_backend30 = {item["backend"]: item for item in data30["backends"]}
        # At 30 fps (33.33 ms budget), neither vk (20 ms) nor sw (28 ms) is over_budget.
        self.assertNotIn("over_budget", " ".join(by_backend30["vk"]["flags"]))
        self.assertNotIn("over_budget", " ".join(by_backend30["sw"]["flags"]))

    def test_table_output_and_strict(self) -> None:
        res = run_tool("gpu_budget.py", "--target-fps", "60", "--strict", stdin_text=self.SAMPLE_LOG)
        self.assertEqual(res.returncode, 1)
        self.assertIn("GPU Budget Analysis", res.stdout)
        self.assertIn("vk", res.stdout)
        self.assertIn("dx12", res.stdout)


class TestGpuTraceDiff(unittest.TestCase):
    def test_identical_ppms(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            a = Path(tmp) / "a.ppm"
            b = Path(tmp) / "b.ppm"
            px = [(10, 20, 30), (40, 50, 60), (70, 80, 90), (100, 110, 120)]
            write_ppm(a, 2, 2, px)
            write_ppm(b, 2, 2, px)
            res = run_tool("gpu_trace_diff.py", str(a), str(b), "--json", "--min-psnr", "60")
            self.assertEqual(res.returncode, 0, res.stderr)
            data = json.loads(res.stdout)
            self.assertEqual(data["diff_pixels"], 0)
            self.assertEqual(data["mae"], 0.0)
            self.assertEqual(data["max_abs_diff"], 0)
            self.assertIsNone(data["bbox"])
            self.assertTrue(math.isinf(float(data["psnr_db"])))
            self.assertTrue(data["passed"])

    def test_differing_ppms_diff_out_and_thresholds(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            ref = Path(tmp) / "ref.ppm"
            cand = Path(tmp) / "cand.ppm"
            diff_out = Path(tmp) / "diff.ppm"
            # 4x4 image; differ at (1, 2) and (3, 1)
            ref_px = [(0, 0, 0)] * 16
            cand_px = list(ref_px)
            cand_px[2 * 4 + 1] = (255, 0, 0)
            cand_px[1 * 4 + 3] = (0, 255, 0)
            write_ppm(ref, 4, 4, ref_px)
            write_ppm(cand, 4, 4, cand_px)

            # Fail threshold
            res_fail = run_tool(
                "gpu_trace_diff.py", str(ref), str(cand),
                "--diff-out", str(diff_out),
                "--max-mae", "1.0",
                "--json",
            )
            self.assertEqual(res_fail.returncode, 1)
            data = json.loads(res_fail.stdout)
            self.assertEqual(data["diff_pixels"], 2)
            self.assertEqual(data["bbox"], [1, 1, 3, 2])
            self.assertEqual(data["max_abs_diff"], 255)
            expected_mae = (255 + 255) / (16 * 3)
            self.assertAlmostEqual(data["mae"], expected_mae, places=4)
            expected_mse = (255**2 + 255**2) / (16 * 3)
            expected_psnr = 20.0 * math.log10(255.0 / math.sqrt(expected_mse))
            self.assertAlmostEqual(float(data["psnr_db"]), expected_psnr, places=3)
            self.assertFalse(data["passed"])

            # Verify magenta pixels written in diff_out
            dw, dh, dpx = read_ppm(diff_out)
            self.assertEqual((dw, dh), (4, 4))
            idx1 = (2 * 4 + 1) * 3
            idx2 = (1 * 4 + 3) * 3
            idx_same = 0
            self.assertEqual(tuple(dpx[idx1 : idx1 + 3]), (255, 0, 255))
            self.assertEqual(tuple(dpx[idx2 : idx2 + 3]), (255, 0, 255))
            self.assertNotEqual(tuple(dpx[idx_same : idx_same + 3]), (255, 0, 255))

            # Pass threshold
            res_pass = run_tool(
                "gpu_trace_diff.py", str(ref), str(cand),
                "--max-mae", "20.0",
                "--min-psnr", "10.0",
            )
            self.assertEqual(res_pass.returncode, 0, res_pass.stderr)


if __name__ == "__main__":
    unittest.main()

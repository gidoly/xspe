#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/prof/gap_report.py."""

from __future__ import annotations

import io
import json
import struct
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

PROF_DIR = Path(__file__).resolve().parents[2] / "tools" / "prof"
if str(PROF_DIR) not in sys.path:
    sys.path.insert(0, str(PROF_DIR))

import gap_report  # noqa: E402


def _build_elf64_le_symtab(entries: list[tuple[bytes, int, int, int]]) -> bytes:
    """Build a minimal 64-bit little-endian ELF with a .symtab section."""
    ident = b"\x7fELF" + bytes([2, 1, 1, 0]) + b"\x00" * 8
    shstrtab = b"\x00.shstrtab\x00.strtab\x00.symtab\x00"
    off_shstr_shstr = 1
    off_shstr_strtab = shstrtab.index(b".strtab\x00")
    off_shstr_sym = shstrtab.index(b".symtab\x00")

    strtab = bytearray(b"\x00")
    name_offsets: list[int] = []
    for raw_name, _addr, _size, _shndx in entries:
        name_offsets.append(len(strtab))
        strtab.extend(raw_name + b"\x00")
    strtab_bytes = bytes(strtab)

    sym_fmt = "<IBBHQQ"
    sym_blob = bytearray(struct.pack(sym_fmt, 0, 0, 0, 0, 0, 0))
    for off, (_raw_name, addr, size, shndx) in zip(name_offsets, entries):
        sym_blob.extend(struct.pack(sym_fmt, off, (1 << 4) | 2, 0, shndx, addr, size))
    sym_bytes = bytes(sym_blob)

    ehdr_size, shent_size, syment_size = 64, 64, 24
    shstr_off = ehdr_size
    strtab_off = shstr_off + len(shstrtab)
    symtab_off = strtab_off + len(strtab_bytes)
    shoff = symtab_off + len(sym_bytes)

    ehdr = ident + struct.pack(
        "<HHIQQQIHHHHHH",
        2, 183, 1, 0, 0, shoff, 0,
        ehdr_size, 0, 0, shent_size, 4, 1,
    )
    sh_fmt = "<IIQQQQIIQQ"
    shdrs = (
        struct.pack(sh_fmt, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
        + struct.pack(sh_fmt, off_shstr_shstr, 3, 0, 0, shstr_off, len(shstrtab), 0, 0, 1, 0)
        + struct.pack(sh_fmt, off_shstr_strtab, 3, 0, 0, strtab_off, len(strtab_bytes), 0, 0, 1, 0)
        + struct.pack(sh_fmt, off_shstr_sym, 2, 0, 0, symtab_off, len(sym_bytes), 2, 1, 8, syment_size)
    )
    return ehdr + shstrtab + strtab_bytes + sym_bytes + shdrs


def _run_cli(argv: list[str]) -> tuple[int, str]:
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = gap_report.main(argv)
    return rc, buf.getvalue()


SAMPLE_PROFILE = "\n".join(
    [
        "xspe profile: 1000 samples, 2 thread slots used, 42 idle skipped, 3 not placed",
        "threads by samples: main 70.0%, render 30.0%",
        " 45.00%      450  main                     0x401028 <- 0x401000 (400)",
        " 25.00%      250  main                     0x402000",
        " 30.00%      300  render                   0x403010 <- 0x402000 (180)",
    ]
)


class GapReportParserTests(unittest.TestCase):
    def test_parse_gpuprof_exact_header_format(self) -> None:
        text = "\n".join(
            [
                "noise line before",
                "gpuprof[vk]: submits=120 busy=12.345ms (74.2%) idle[before=3.100ms queued=1.200ms fill=2.500ms] max_gap=0.800ms",
                "gpuprof[dx12]: submits=60 busy=8.000ms (85.0%) idle[before=0.500ms queued=0.900ms fill=0.200ms] max_gap=0.400ms",
            ]
        )
        blocks = gap_report.parse_gpuprof(text)
        self.assertEqual(len(blocks), 2)
        self.assertEqual(
            blocks[0],
            {
                "backend": "vk",
                "submits": 120,
                "busy_ms": 12.345,
                "busy_pct": 74.2,
                "before_ms": 3.1,
                "queued_ms": 1.2,
                "fill_ms": 2.5,
                "max_gap_ms": 0.8,
            },
        )
        self.assertEqual(blocks[1]["backend"], "dx12")
        self.assertEqual(blocks[1]["busy_pct"], 85.0)

    def test_parse_profile_txt_exact_header_format(self) -> None:
        prof = gap_report.parse_profile_txt(SAMPLE_PROFILE)
        self.assertEqual(prof["total_samples"], 1000)
        self.assertEqual(prof["slots_used"], 2)
        self.assertEqual(prof["idle_skipped"], 42)
        self.assertEqual(prof["unplaced"], 3)
        self.assertEqual(
            prof["threads"],
            [{"name": "main", "pct": 70.0}, {"name": "render", "pct": 30.0}],
        )
        self.assertEqual(len(prof["entries"]), 3)
        first = prof["entries"][0]
        self.assertEqual(first["pct"], 45.0)
        self.assertEqual(first["samples"], 450)
        self.assertEqual(first["thread"], "main")
        self.assertEqual(first["pc"], "0x401028")
        self.assertEqual(first["caller"], "0x401000")
        self.assertEqual(first["caller_count"], 400)
        second = prof["entries"][1]
        self.assertIsNone(second["caller"])
        self.assertIsNone(second["caller_count"])


class GapReportDiagnoseTests(unittest.TestCase):
    def test_classify_gpu_bound(self) -> None:
        blocks = gap_report.parse_gpuprof(
            "gpuprof[vk]: submits=100 busy=14.000ms (84.5%) idle[before=1.500ms queued=1.000ms fill=0.400ms] max_gap=0.300ms"
        )
        rep = gap_report.diagnose(blocks)
        self.assertEqual(rep["bottleneck"], "gpu-bound")
        self.assertIn("GPU", rep["recommendation"])

    def test_classify_cpu_starved_with_fill_hint(self) -> None:
        blocks = gap_report.parse_gpuprof(
            "gpuprof[mtl]: submits=80 busy=6.000ms (40.0%) idle[before=8.000ms queued=1.000ms fill=5.500ms] max_gap=2.100ms"
        )
        rep = gap_report.diagnose(blocks)
        self.assertEqual(rep["bottleneck"], "cpu-starved")
        self.assertIn("before_ms", rep["recommendation"])
        self.assertIn("mid-frame flush", rep["recommendation"])

    def test_classify_queue_bound(self) -> None:
        blocks = gap_report.parse_gpuprof(
            "gpuprof[sw]: submits=90 busy=7.000ms (50.0%) idle[before=1.000ms queued=6.000ms fill=0.200ms] max_gap=1.500ms"
        )
        rep = gap_report.diagnose(blocks)
        self.assertEqual(rep["bottleneck"], "queue-bound")
        self.assertIn("queued_ms", rep["recommendation"])

    def test_classify_mixed(self) -> None:
        blocks = gap_report.parse_gpuprof(
            "gpuprof[dx12]: submits=90 busy=10.000ms (60.0%) idle[before=3.000ms queued=3.000ms fill=0.200ms] max_gap=1.000ms"
        )
        rep = gap_report.diagnose(blocks)
        self.assertEqual(rep["bottleneck"], "mixed")

    def test_cli_symbolization_and_output_modes(self) -> None:
        elf_bytes = _build_elf64_le_symtab(
            [
                (b"guest_entry", 0x1000, 0x40, 1),
                (b"draw_scene", 0x2000, 0x100, 1),
                (b"submit_cmd", 0x3000, 0x80, 1),
            ]
        )
        gpu_log_text = (
            "gpuprof[vk]: submits=100 busy=5.000ms (35.0%) "
            "idle[before=8.500ms queued=0.800ms fill=6.000ms] max_gap=1.900ms\n"
        )

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            gpu_path = tmp_path / "gpuprof.txt"
            cpu_path = tmp_path / "profile.txt"
            elf_path = tmp_path / "guest.elf"
            gpu_path.write_text(gpu_log_text, encoding="utf-8")
            cpu_path.write_text(SAMPLE_PROFILE, encoding="utf-8")
            elf_path.write_bytes(elf_bytes)

            rc_json, out_json = _run_cli(
                [
                    "--gpu-log", str(gpu_path),
                    "--cpu-log", str(cpu_path),
                    "--elf", str(elf_path),
                    "--base", "0x400000",
                    "--top", "2",
                    "--json",
                ]
            )
            self.assertEqual(rc_json, 0)
            data = json.loads(out_json)
            self.assertEqual(data["bottleneck"], "cpu-starved")
            self.assertIn("mid-frame flush", data["recommendation"])
            self.assertEqual(len(data["cpu"]["top_pcs"]), 2)
            self.assertEqual(data["cpu"]["top_pcs"][0]["symbol"], "guest_entry+0x28")
            self.assertEqual(data["cpu"]["top_pcs"][0]["caller_symbol"], "guest_entry+0x0")
            self.assertEqual(data["cpu"]["top_pcs"][1]["symbol"], "submit_cmd+0x10")

            rc_txt, out_txt = _run_cli(
                [
                    "--gpu-log", str(gpu_path),
                    "--cpu-log", str(cpu_path),
                    "--elf", str(elf_path),
                    "--base", "0x400000",
                    "--top", "2",
                ]
            )
            self.assertEqual(rc_txt, 0)
            self.assertIn("Bottleneck: cpu-starved", out_txt)
            self.assertIn("guest_entry+0x28", out_txt)
            self.assertIn("submit_cmd+0x10", out_txt)
            self.assertIn("mid-frame flush", out_txt)


if __name__ == "__main__":
    unittest.main()

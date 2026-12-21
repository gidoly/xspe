#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for tools/prof/ (analyze_stats, profile_run, debug_inspect)."""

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

import analyze_stats  # noqa: E402
import debug_inspect  # noqa: E402
import profile_run  # noqa: E402


def _build_synthetic_elf(
    *,
    bits: int,
    endian: str,
    e_machine: int,
    entry: int,
    export_name: bytes,
    import_name: bytes,
) -> bytes:
    """Build a minimal valid 32/64-bit LE/BE ELF with 1 PT_LOAD, .symtab, .strtab, .shstrtab."""
    ei_class = 2 if bits == 64 else 1
    ei_data = 1 if endian == "<" else 2
    ident = b"\x7fELF" + bytes([ei_class, ei_data, 1, 0]) + b"\x00" * 8

    shstrtab = b"\x00.shstrtab\x00.strtab\x00.symtab\x00"
    off_shstr_shstrtab = 1
    off_shstr_strtab = shstrtab.index(b".strtab\x00")
    off_shstr_symtab = shstrtab.index(b".symtab\x00")

    strtab = b"\x00" + export_name + b"\x00" + import_name + b"\x00"
    off_exp = 1
    off_imp = 1 + len(export_name) + 1

    # 3 symbols: NULL, export (STB_GLOBAL, shndx=1), import (STB_GLOBAL, shndx=0/UNDEF)
    if bits == 64:
        sym_fmt = f"{endian}IBBHQQ"
        syms = (
            struct.pack(sym_fmt, 0, 0, 0, 0, 0, 0)
            + struct.pack(sym_fmt, off_exp, (1 << 4) | 2, 0, 1, entry, 0x40)
            + struct.pack(sym_fmt, off_imp, (1 << 4) | 2, 0, 0, 0, 0)
        )
        ehdr_size, phent_size, shent_size, syment_size = 64, 56, 64, 24
    else:
        sym_fmt = f"{endian}IIIBBH"
        syms = (
            struct.pack(sym_fmt, 0, 0, 0, 0, 0, 0)
            + struct.pack(sym_fmt, off_exp, entry, 0x20, (1 << 4) | 2, 0, 1)
            + struct.pack(sym_fmt, off_imp, 0, 0, (1 << 4) | 2, 0, 0)
        )
        ehdr_size, phent_size, shent_size, syment_size = 52, 32, 40, 16

    phoff = ehdr_size
    shstr_off = phoff + phent_size
    strtab_off = shstr_off + len(shstrtab)
    symtab_off = strtab_off + len(strtab)
    shoff = symtab_off + len(syms)

    if bits == 64:
        ehdr = ident + struct.pack(
            f"{endian}HHIQQQIHHHHHH",
            2, e_machine, 1, entry, phoff, shoff, 0,
            ehdr_size, phent_size, 1, shent_size, 4, 1,
        )
        phdr = struct.pack(f"{endian}IIQQQQQQ", 1, 5, 0, entry, entry, 0x1000, 0x1000, 0x1000)
        sh_fmt = f"{endian}IIQQQQIIQQ"
        shdrs = (
            struct.pack(sh_fmt, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
            + struct.pack(sh_fmt, off_shstr_shstrtab, 3, 0, 0, shstr_off, len(shstrtab), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_strtab, 3, 0, 0, strtab_off, len(strtab), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_symtab, 2, 0, 0, symtab_off, len(syms), 2, 1, 8, syment_size)
        )
    else:
        ehdr = ident + struct.pack(
            f"{endian}HHIIIIIHHHHHH",
            2, e_machine, 1, entry, phoff, shoff, 0,
            ehdr_size, phent_size, 1, shent_size, 4, 1,
        )
        phdr = struct.pack(f"{endian}IIIIIIII", 1, 0, entry, entry, 0x1000, 0x1000, 5, 0x1000)
        sh_fmt = f"{endian}IIIIIIIIII"
        shdrs = (
            struct.pack(sh_fmt, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
            + struct.pack(sh_fmt, off_shstr_shstrtab, 3, 0, 0, shstr_off, len(shstrtab), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_strtab, 3, 0, 0, strtab_off, len(strtab), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_symtab, 2, 0, 0, symtab_off, len(syms), 2, 1, 4, syment_size)
        )

    return ehdr + phdr + shstrtab + strtab + syms + shdrs


def _run_cli(fn, argv: list[str]) -> str:
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = fn(argv)
    assert rc == 0, f"expected exit code 0, got {rc}"
    return buf.getvalue()


class AnalyzeStatsTests(unittest.TestCase):
    SAMPLE_BASE = "\n".join(
        [
            "console=nx gpu=vk",
            "stats: frame=1 frame_ms=15.0 finish_ms=2.0 wait_ms=1.0 upload_ms=3.0 dispatch_ms=4.0 site=pass_shadow",
            "stats: frame=2 frame_ms=18.0 finish_ms=2.5 wait_ms=1.5 upload_ms=3.5 dispatch_ms=4.5 site=pass_shadow",
            "prof: draw_indexed 5.0ms",
            "prof: frame 20.0ms",
        ]
    )
    SAMPLE_CAND = "\n".join(
        [
            "console=nx gpu=vk",
            "stats: frame=1 frame_ms=12.0 finish_ms=1.5 wait_ms=0.5 upload_ms=2.0 dispatch_ms=3.0 site=pass_shadow",
            "stats: frame=2 frame_ms=14.0 finish_ms=1.5 wait_ms=0.5 upload_ms=2.0 dispatch_ms=3.0 site=pass_shadow",
            "prof: draw_indexed 3.0ms",
            "prof: frame 16.0ms",
        ]
    )

    def test_single_log_summary_and_json(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "base.log"
            p.write_text(self.SAMPLE_BASE, encoding="utf-8")
            out = _run_cli(analyze_stats.main, [str(p), "--slow-ms", "16.67", "--json"])
            data = json.loads(out)
            self.assertEqual(data["console"], "nx")
            self.assertEqual(data["gpu"], "vk")
            self.assertEqual(data["frames"]["count"], 3)
            self.assertAlmostEqual(data["frames"]["min_ms"], 15.0)
            self.assertAlmostEqual(data["frames"]["max_ms"], 20.0)
            self.assertEqual(data["frames"]["slow_count"], 2)
            self.assertAlmostEqual(data["phase_totals_ms"]["finish_ms"], 4.5)
            self.assertAlmostEqual(data["phase_totals_ms"]["wait_ms"], 2.5)
            self.assertAlmostEqual(data["phase_totals_ms"]["upload_ms"], 6.5)
            self.assertAlmostEqual(data["phase_totals_ms"]["dispatch_ms"], 8.5)
            self.assertTrue(len(data["top_sites"]) >= 1)

    def test_compare_mode_ab_diff(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b = Path(tmp) / "b.log"
            c = Path(tmp) / "c.log"
            b.write_text(self.SAMPLE_BASE, encoding="utf-8")
            c.write_text(self.SAMPLE_CAND, encoding="utf-8")
            out = _run_cli(analyze_stats.main, ["--compare", str(b), str(c), "--json"])
            diff = json.loads(out)
            self.assertEqual(diff["mode"], "compare")
            self.assertLess(diff["frame_deltas"]["avg_ms"]["delta_ms"], 0.0)
            self.assertLess(diff["frame_deltas"]["avg_ms"]["delta_pct"], 0.0)
            self.assertAlmostEqual(diff["phase_deltas_ms"]["upload_ms"]["delta_ms"], -2.5)


class ProfileRunTests(unittest.TestCase):
    def test_dry_run_abba_interleaved(self) -> None:
        out = _run_cli(
            profile_run.main,
            [
                "--kit", "kit.nx.lle",
                "--compare-bin", "kit.nx.lle.cand",
                "--gpu", "dx12",
                "--image", "demo.nro",
                "--runs", "2",
                "--interleave",
                "--dry-run",
                "--json",
            ],
        )
        plan = json.loads(out)
        self.assertTrue(plan["dry_run"])
        self.assertEqual(plan["console"], "nx")
        self.assertEqual(plan["gpu"], "dx12")
        self.assertEqual(plan["sequence"], ["A", "B", "B", "A"])
        self.assertEqual(len(plan["schedule"]), 4)
        self.assertIn("--gpu", plan["schedule"][0]["command"])
        self.assertIn("dx12", plan["schedule"][0]["command"])
        self.assertIn("--stats", plan["schedule"][0]["command"])

    def test_dry_run_non_interleaved_other_console_gpu(self) -> None:
        out = _run_cli(
            profile_run.main,
            [
                "--kit", "kit.ps3.lle",
                "--compare-bin", "kit.ps3.lle.cand",
                "--gpu", "mtl",
                "--runs", "2",
                "--dry-run",
                "--json",
            ],
        )
        plan = json.loads(out)
        self.assertEqual(plan["console"], "ps3")
        self.assertEqual(plan["gpu"], "mtl")
        self.assertEqual(plan["sequence"], ["A", "A", "B", "B"])


class DebugInspectTests(unittest.TestCase):
    def test_elf_summary_64le_aarch64(self) -> None:
        raw = _build_synthetic_elf(
            bits=64,
            endian="<",
            e_machine=0xB7,
            entry=0x80001000,
            export_name=b"nnMain",
            import_name=b"nvnBootstrapLoader",
        )
        with tempfile.TemporaryDirectory() as tmp:
            f = Path(tmp) / "nx.elf"
            f.write_bytes(raw)
            out = _run_cli(debug_inspect.main, ["elf-summary", str(f), "--json"])
            info = json.loads(out)
            self.assertEqual(info["class"], "ELF64")
            self.assertEqual(info["endianness"], "little")
            self.assertEqual(info["machine"], "AArch64")
            self.assertEqual(info["entry"], 0x80001000)
            self.assertEqual(info["exports"][0]["name"], "nnMain")
            self.assertEqual(info["imports"][0]["name"], "nvnBootstrapLoader")

    def test_elf_summary_32be_powerpc(self) -> None:
        raw = _build_synthetic_elf(
            bits=32,
            endian=">",
            e_machine=0x14,
            entry=0x80004000,
            export_name=b"GXInit",
            import_name=b"OSReport",
        )
        with tempfile.TemporaryDirectory() as tmp:
            f = Path(tmp) / "wii.elf"
            f.write_bytes(raw)
            out = _run_cli(debug_inspect.main, ["elf-summary", str(f), "--json"])
            info = json.loads(out)
            self.assertEqual(info["class"], "ELF32")
            self.assertEqual(info["endianness"], "big")
            self.assertEqual(info["machine"], "PowerPC (32-bit)")
            self.assertEqual(info["entry"], 0x80004000)
            self.assertEqual(info["exports"][0]["name"], "GXInit")
            self.assertEqual(info["imports"][0]["name"], "OSReport")

    def test_watch_filter_groups_hotspots(self) -> None:
        trace = "\n".join(
            [
                "watch: pc=0x80001000 addr=0x20004000 svc=0x21 dev=nvhost",
                "watch: pc=0x80001000 pa=0x20004000 svc=0x21 device=nvhost",
                "watch: pc=0x80002000 va=0x30000000 svc=0x0b dev=i2c5",
            ]
        )
        with tempfile.TemporaryDirectory() as tmp:
            f = Path(tmp) / "watch.log"
            f.write_text(trace, encoding="utf-8")
            out = _run_cli(debug_inspect.main, ["watch-filter", str(f), "--group-by", "all", "--json"])
            rep = json.loads(out)
            self.assertEqual(rep["matched_lines"], 3)
            self.assertEqual(rep["groups"]["pc"][0], {"key": "0x80001000", "hits": 2})
            self.assertEqual(rep["groups"]["addr"][0], {"key": "0x20004000", "hits": 2})
            self.assertEqual(rep["groups"]["svc"][0], {"key": "0x21", "hits": 2})
            self.assertEqual(rep["groups"]["device"][0], {"key": "nvhost", "hits": 2})

    def test_nvn_audit_temp_repo(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            nvn_dir = root / "src" / "sys" / "nx" / "nvn"
            hor_dir = root / "src" / "os" / "horizon" / "gen"
            ipc_dir = root / "src" / "os" / "horizon" / "ipc"
            nvn_dir.mkdir(parents=True)
            hor_dir.mkdir(parents=True)
            ipc_dir.mkdir(parents=True)

            (nvn_dir / "hooks.lisp").write_text(
                "(defhook nvn-device-initialize)\n(defhook nvn-queue-submit)\n;; UNVERIFIED\n",
                encoding="utf-8",
            )
            (hor_dir / "svc.lisp").write_text(
                '(defsvc-decl #x01 set-heap-size "SetHeapSize" :flags (:stub))\n'
                "(defsvc #x01 set-heap-size)\n",
                encoding="utf-8",
            )
            (ipc_dir / "ifaces.lisp").write_text(
                "(defipc-interface foo)\n(defipc-cmd bar)\n;; UNVERIFIED\n",
                encoding="utf-8",
            )

            out = _run_cli(debug_inspect.main, ["nvn-audit", str(root), "--json"])
            rep = json.loads(out)
            self.assertEqual(rep["totals"]["nvn_hooks"], 2)
            self.assertEqual(rep["totals"]["svc_decls"], 1)
            self.assertEqual(rep["totals"]["svc_impls"], 1)
            self.assertEqual(rep["totals"]["ipc_interfaces"], 1)
            self.assertEqual(rep["totals"]["ipc_cmds"], 1)
            self.assertGreaterEqual(rep["totals"]["stubs"], 1)
            self.assertEqual(rep["totals"]["unverified"], 2)


if __name__ == "__main__":
    unittest.main()

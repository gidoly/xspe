#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Unit tests for analyze_stats --chrome-trace and tools/prof/symbols.py."""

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
import symbols  # noqa: E402


def _build_elf_with_syms(
    *,
    bits: int,
    endian: str,
    e_machine: int,
    section_type: int,
    section_name: bytes,
    entries: list[tuple[bytes, int, int, int]],
) -> bytes:
    """Build a minimal 32/64-bit LE/BE ELF with one symbol table section."""
    ei_class = 2 if bits == 64 else 1
    ei_data = 1 if endian == "<" else 2
    ident = b"\x7fELF" + bytes([ei_class, ei_data, 1, 0]) + b"\x00" * 8

    shstrtab = b"\x00.shstrtab\x00.strtab\x00" + section_name + b"\x00"
    off_shstr_shstr = 1
    off_shstr_strtab = shstrtab.index(b".strtab\x00")
    off_shstr_sym = shstrtab.index(section_name + b"\x00")

    strtab = bytearray(b"\x00")
    name_offsets: list[int] = []
    for raw_name, _addr, _size, _shndx in entries:
        name_offsets.append(len(strtab))
        strtab.extend(raw_name + b"\x00")
    strtab_bytes = bytes(strtab)

    if bits == 64:
        sym_fmt = f"{endian}IBBHQQ"
        sym_blob = bytearray(struct.pack(sym_fmt, 0, 0, 0, 0, 0, 0))
        for off, (_raw_name, addr, size, shndx) in zip(name_offsets, entries):
            sym_blob.extend(struct.pack(sym_fmt, off, (1 << 4) | 2, 0, shndx, addr, size))
        ehdr_size, shent_size, syment_size = 64, 64, 24
    else:
        sym_fmt = f"{endian}IIIBBH"
        sym_blob = bytearray(struct.pack(sym_fmt, 0, 0, 0, 0, 0, 0))
        for off, (_raw_name, addr, size, shndx) in zip(name_offsets, entries):
            sym_blob.extend(struct.pack(sym_fmt, off, addr, size, (1 << 4) | 2, 0, shndx))
        ehdr_size, shent_size, syment_size = 52, 40, 16

    sym_bytes = bytes(sym_blob)
    shstr_off = ehdr_size
    strtab_off = shstr_off + len(shstrtab)
    symtab_off = strtab_off + len(strtab_bytes)
    shoff = symtab_off + len(sym_bytes)

    if bits == 64:
        ehdr = ident + struct.pack(
            f"{endian}HHIQQQIHHHHHH",
            2, e_machine, 1, 0, 0, shoff, 0,
            ehdr_size, 0, 0, shent_size, 4, 1,
        )
        sh_fmt = f"{endian}IIQQQQIIQQ"
        shdrs = (
            struct.pack(sh_fmt, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
            + struct.pack(sh_fmt, off_shstr_shstr, 3, 0, 0, shstr_off, len(shstrtab), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_strtab, 3, 0, 0, strtab_off, len(strtab_bytes), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_sym, section_type, 0, 0, symtab_off, len(sym_bytes), 2, 1, 8, syment_size)
        )
    else:
        ehdr = ident + struct.pack(
            f"{endian}HHIIIIIHHHHHH",
            2, e_machine, 1, 0, 0, shoff, 0,
            ehdr_size, 0, 0, shent_size, 4, 1,
        )
        sh_fmt = f"{endian}IIIIIIIIII"
        shdrs = (
            struct.pack(sh_fmt, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
            + struct.pack(sh_fmt, off_shstr_shstr, 3, 0, 0, shstr_off, len(shstrtab), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_strtab, 3, 0, 0, strtab_off, len(strtab_bytes), 0, 0, 1, 0)
            + struct.pack(sh_fmt, off_shstr_sym, section_type, 0, 0, symtab_off, len(sym_bytes), 2, 1, 4, syment_size)
        )

    return ehdr + shstrtab + strtab_bytes + sym_bytes + shdrs


def _run_cli(fn, argv: list[str]) -> str:
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = fn(argv)
    assert rc == 0, f"expected rc=0, got {rc}"
    return buf.getvalue()


class ChromeTraceExportTests(unittest.TestCase):
    SAMPLE_STATS_LOG = "\n".join(
        [
            "console=nx gpu=vk",
            "stats: frame_avg_ms=14.2 frame_max_ms=18.5 phase[0]=3.1 phase[1]=5.4 fps=70.4 dispatches=120 uploads=18 slow_frames=1 finish_total=2.1 wait_total=0.9",
            "stats: frame_avg_ms=16.0 frame_max_ms=21.2 phase[0]=4.0 phase[1]=6.2 fps=62.5 dispatches=135 uploads=22 slow_frames=2 finish_total=4.3 wait_total=1.7",
        ]
    )

    def test_chrome_trace_cli_structure_and_monotonic_ts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            log_path = Path(tmp) / "run.log"
            trace_path = Path(tmp) / "trace.json"
            log_path.write_text(self.SAMPLE_STATS_LOG, encoding="utf-8")

            stdout = _run_cli(
                analyze_stats.main,
                [str(log_path), "--chrome-trace", str(trace_path), "--json"],
            )
            # Existing --json output stays valid
            report = json.loads(stdout)
            self.assertEqual(report["console"], "nx")
            self.assertEqual(report["gpu"], "vk")

            trace = json.loads(trace_path.read_text(encoding="utf-8"))
            self.assertEqual(trace["displayTimeUnit"], "ms")
            self.assertIn("metadata", trace)
            self.assertEqual(trace["metadata"]["console"], "nx")
            self.assertEqual(trace["metadata"]["gpu"], "vk")

            events = trace["traceEvents"]
            self.assertTrue(len(events) > 0)

            phases = {e["ph"] for e in events}
            self.assertIn("M", phases)
            self.assertIn("X", phases)
            self.assertIn("C", phases)

            # Verify metadata names
            meta = {(e["name"], e["args"]["name"]) for e in events if e["ph"] == "M"}
            self.assertIn(("process_name", "xspe"), meta)
            self.assertIn(("thread_name", "Frames"), meta)
            self.assertIn(("thread_name", "Phases"), meta)
            self.assertIn(("thread_name", "Counters"), meta)

            # Verify frame & phase[i] duration events
            x_names = {e["name"] for e in events if e["ph"] == "X"}
            self.assertIn("frame_avg", x_names)
            self.assertIn("frame_max", x_names)
            self.assertIn("phase[0]", x_names)
            self.assertIn("phase[1]", x_names)

            # Verify required counter events
            c_names = {e["name"] for e in events if e["ph"] == "C"}
            for required in ("fps", "dispatches", "uploads", "slow_frames", "finish_total", "wait_total"):
                self.assertIn(required, c_names)

            # Verify monotonic timestamps for frame_avg and counters
            frame_avg_ts = [e["ts"] for e in events if e["ph"] == "X" and e["name"] == "frame_avg"]
            self.assertEqual(len(frame_avg_ts), 2)
            self.assertLess(frame_avg_ts[0], frame_avg_ts[1])

            for cname in ("fps", "dispatches"):
                cts = [e["ts"] for e in events if e["ph"] == "C" and e["name"] == cname]
                self.assertEqual(cts, sorted(cts))
                self.assertLess(cts[0], cts[1])


class SymbolsResolverTests(unittest.TestCase):
    def test_elf32_be_lookup_and_relocation(self) -> None:
        elf = _build_elf_with_syms(
            bits=32,
            endian=">",
            e_machine=0x14,  # PPC32 BE
            section_type=symbols.SHT_SYMTAB,
            section_name=b".symtab",
            entries=[
                (b"boot_init", 0x00001000, 0x80, 1),
                (b"gx_render_frame", 0x00002000, 0x200, 1),
                (b"external_undef", 0x0, 0x0, 0),
            ],
        )
        with tempfile.TemporaryDirectory() as tmp:
            elf_path = Path(tmp) / "wii.elf"
            elf_path.write_bytes(elf)

            syms = symbols.load_elf_symbols(elf_path)
            self.assertEqual([s.name for s in syms], ["boot_init", "gx_render_frame"])

            exact = symbols.resolve_address(syms, 0x00001000)
            self.assertIsNotNone(exact)
            self.assertEqual(exact["formatted"], "boot_init+0x0")

            inside = symbols.resolve_address(syms, 0x00002024)
            self.assertIsNotNone(inside)
            self.assertEqual(inside["name"], "gx_render_frame")
            self.assertEqual(inside["offset"], 0x24)
            self.assertEqual(inside["formatted"], "gx_render_frame+0x24")

            relocated = symbols.resolve_address(syms, 0x80002010, load_base=0x80000000)
            self.assertIsNotNone(relocated)
            self.assertEqual(relocated["formatted"], "gx_render_frame+0x10")

            self.assertIsNone(symbols.resolve_address(syms, 0x00000100))

    def test_elf64_le_stripped_dynsym_fallback_and_cli(self) -> None:
        elf = _build_elf_with_syms(
            bits=64,
            endian="<",
            e_machine=0xB7,  # AArch64 LE
            section_type=symbols.SHT_DYNSYM,
            section_name=b".dynsym",
            entries=[
                (b"nnMain", 0x00010000, 0x100, 1),
                (b"nvnQueueSubmitCommands", 0x00010400, 0xC0, 1),
            ],
        )
        with tempfile.TemporaryDirectory() as tmp:
            elf_path = Path(tmp) / "nx.elf"
            log_path = Path(tmp) / "profile.txt"
            elf_path.write_bytes(elf)
            log_path.write_text(
                "pc=0x00010020 hits=12\npc=00010410 hits=4\nno_match=0x00000008\n",
                encoding="utf-8",
            )

            # lookup --json
            out = _run_cli(
                symbols.main,
                ["lookup", str(elf_path), "0x00010000", "0x00010418", "--json"],
            )
            data = json.loads(out)
            self.assertEqual(data[0]["formatted"], "nnMain+0x0")
            self.assertEqual(data[1]["formatted"], "nvnQueueSubmitCommands+0x18")

            # annotate
            ann = _run_cli(symbols.main, ["annotate", str(elf_path), str(log_path)])
            self.assertIn("0x00010020 <nnMain+0x20>", ann)
            self.assertIn("00010410 <nvnQueueSubmitCommands+0x10>", ann)
            self.assertIn("0x00000008", ann)
            self.assertNotIn("0x00000008 <", ann)

            # list --filter --limit --json
            listed = _run_cli(
                symbols.main,
                ["list", str(elf_path), "--filter", "nvn", "--limit", "1", "--json"],
            )
            items = json.loads(listed)
            self.assertEqual(len(items), 1)
            self.assertEqual(items[0]["name"], "nvnQueueSubmitCommands")
            self.assertEqual(items[0]["source"], ".dynsym")


if __name__ == "__main__":
    unittest.main()

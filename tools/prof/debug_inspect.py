#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""debug_inspect.py - Unified cross-console debug & binary inspection CLI for xspe.

Subcommands:
  elf-summary <file>      Pure-stdlib 32/64-bit LE/BE ELF inspector (PS3, Wii/GC,
                          PSP, NX/ARM64, x86/x86_64) using ``struct`` only.
  watch-filter <log>      Filter and group ``--watch`` / ``--watch-pa`` / ``--log``
                          traces by PC, address, SVC, or device with hotspot counts.
  nvn-audit <xspe-root>   Scan ``src/sys/nx/`` and ``src/os/horizon/`` for NVN hooks,
                          SVCs, IPC interfaces, stubs, and ``UNVERIFIED`` markers.
"""

from __future__ import annotations

import argparse
import json
import re
import struct
import sys
from collections import Counter
from pathlib import Path
from typing import Any

ELF_MAGIC = b"\x7fELF"

ELF_TYPES = {
    0: "ET_NONE",
    1: "ET_REL",
    2: "ET_EXEC",
    3: "ET_DYN",
    4: "ET_CORE",
}

ELF_MACHINES = {
    0x03: "x86",
    0x08: "MIPS",
    0x14: "PowerPC (32-bit)",
    0x15: "PowerPC64",
    0x28: "ARM",
    0x3E: "x86-64",
    0xB7: "AArch64",
    0xF3: "RISC-V",
}

PT_TYPES = {
    0: "NULL",
    1: "LOAD",
    2: "DYNAMIC",
    3: "INTERP",
    4: "NOTE",
    6: "PHDR",
    7: "TLS",
    0x6474E551: "GNU_STACK",
    0x6474E552: "GNU_RELRO",
}

SHT_SYMTAB = 2
SHT_STRTAB = 3
SHT_DYNSYM = 11

SHN_UNDEF = 0
STB_LOCAL = 0
STB_GLOBAL = 1
STB_WEAK = 2

_BIND_NAMES = {STB_LOCAL: "LOCAL", STB_GLOBAL: "GLOBAL", STB_WEAK: "WEAK"}


def _read_cstr(blob: bytes, offset: int) -> str:
    if offset < 0 or offset >= len(blob):
        return ""
    end = blob.find(b"\x00", offset)
    if end == -1:
        end = len(blob)
    return blob[offset:end].decode("utf-8", errors="replace")


def parse_elf(data: bytes, max_symbols: int = 100) -> dict[str, Any]:
    """Parse a 32-bit or 64-bit, LE or BE ELF binary from raw bytes."""
    if len(data) < 16 or data[:4] != ELF_MAGIC:
        raise ValueError("Not an ELF file (bad magic)")

    ei_class = data[4]
    ei_data = data[5]
    if ei_class == 1:
        bits = 32
    elif ei_class == 2:
        bits = 64
    else:
        raise ValueError(f"Unsupported ELF class: {ei_class}")

    if ei_data == 1:
        endian = "<"
        endian_name = "little"
    elif ei_data == 2:
        endian = ">"
        endian_name = "big"
    else:
        raise ValueError(f"Unsupported ELF endianness: {ei_data}")

    if bits == 32:
        if len(data) < 52:
            raise ValueError("Truncated 32-bit ELF header")
        e_type, e_machine, e_version, e_entry, e_phoff, e_shoff, e_flags, e_ehsize, e_phentsize, e_phnum, e_shentsize, e_shnum, e_shstrndx = struct.unpack_from(
            f"{endian}HHIIIIIHHHHHH", data, 16
        )
    else:
        if len(data) < 64:
            raise ValueError("Truncated 64-bit ELF header")
        e_type, e_machine, e_version, e_entry, e_phoff, e_shoff, e_flags, e_ehsize, e_phentsize, e_phnum, e_shentsize, e_shnum, e_shstrndx = struct.unpack_from(
            f"{endian}HHIQQQIHHHHHH", data, 16
        )

    # Program headers
    phdrs: list[dict[str, Any]] = []
    for i in range(e_phnum):
        off = e_phoff + i * e_phentsize
        if bits == 32:
            if off + 32 > len(data):
                break
            p_type, p_offset, p_vaddr, p_paddr, p_filesz, p_memsz, p_flags, p_align = struct.unpack_from(
                f"{endian}IIIIIIII", data, off
            )
        else:
            if off + 56 > len(data):
                break
            p_type, p_flags, p_offset, p_vaddr, p_paddr, p_filesz, p_memsz, p_align = struct.unpack_from(
                f"{endian}IIQQQQQQ", data, off
            )
        phdrs.append(
            {
                "type": PT_TYPES.get(p_type, f"0x{p_type:x}"),
                "flags": p_flags,
                "offset": p_offset,
                "vaddr": p_vaddr,
                "filesz": p_filesz,
                "memsz": p_memsz,
            }
        )

    # Section headers
    raw_shdrs: list[dict[str, Any]] = []
    for i in range(e_shnum):
        off = e_shoff + i * e_shentsize
        if bits == 32:
            if off + 40 > len(data):
                break
            sh_name, sh_type, sh_flags, sh_addr, sh_offset, sh_size, sh_link, sh_info, sh_addralign, sh_entsize = struct.unpack_from(
                f"{endian}IIIIIIIIII", data, off
            )
        else:
            if off + 64 > len(data):
                break
            sh_name, sh_type, sh_flags, sh_addr, sh_offset, sh_size, sh_link, sh_info, sh_addralign, sh_entsize = struct.unpack_from(
                f"{endian}IIQQQQIIQQ", data, off
            )
        raw_shdrs.append(
            {
                "name_off": sh_name,
                "type": sh_type,
                "flags": sh_flags,
                "addr": sh_addr,
                "offset": sh_offset,
                "size": sh_size,
                "link": sh_link,
                "info": sh_info,
                "entsize": sh_entsize,
            }
        )

    shstrtab = b""
    if 0 <= e_shstrndx < len(raw_shdrs):
        s = raw_shdrs[e_shstrndx]
        shstrtab = data[s["offset"] : s["offset"] + s["size"]]

    sections: list[dict[str, Any]] = []
    for s in raw_shdrs:
        name = _read_cstr(shstrtab, s["name_off"])
        sections.append(
            {
                "name": name,
                "type": s["type"],
                "addr": s["addr"],
                "offset": s["offset"],
                "size": s["size"],
            }
        )

    # Symbols from .symtab / .dynsym
    exports: list[dict[str, Any]] = []
    imports: list[dict[str, Any]] = []
    for s in raw_shdrs:
        if s["type"] not in (SHT_SYMTAB, SHT_DYNSYM):
            continue
        entsize = s["entsize"] or (16 if bits == 32 else 24)
        if entsize <= 0 or s["size"] == 0:
            continue
        strtab = b""
        if 0 <= s["link"] < len(raw_shdrs):
            st = raw_shdrs[s["link"]]
            strtab = data[st["offset"] : st["offset"] + st["size"]]
        count = s["size"] // entsize
        for idx in range(count):
            off = s["offset"] + idx * entsize
            if off + entsize > len(data):
                break
            if bits == 32:
                st_name, st_value, st_size, st_info, st_other, st_shndx = struct.unpack_from(
                    f"{endian}IIIBBH", data, off
                )
            else:
                st_name, st_info, st_other, st_shndx, st_value, st_size = struct.unpack_from(
                    f"{endian}IBBHQQ", data, off
                )
            name = _read_cstr(strtab, st_name)
            if not name:
                continue
            bind = st_info >> 4
            sym = {
                "name": name,
                "value": st_value,
                "size": st_size,
                "bind": _BIND_NAMES.get(bind, str(bind)),
            }
            if st_shndx == SHN_UNDEF:
                imports.append(sym)
            elif bind in (STB_GLOBAL, STB_WEAK):
                exports.append(sym)

    return {
        "class": f"ELF{bits}",
        "bits": bits,
        "endianness": endian_name,
        "type": ELF_TYPES.get(e_type, f"0x{e_type:x}"),
        "machine": ELF_MACHINES.get(e_machine, f"0x{e_machine:x}"),
        "machine_id": e_machine,
        "version": e_version,
        "entry": e_entry,
        "program_headers": phdrs,
        "sections": sections,
        "exports": exports[:max_symbols],
        "imports": imports[:max_symbols],
        "export_count": len(exports),
        "import_count": len(imports),
    }


def format_elf_summary(info: dict[str, Any]) -> str:
    lines = [
        f"ELF Summary: {info['class']} {info['endianness']}-endian {info['type']} / {info['machine']}",
        f"Entry point: 0x{info['entry']:x}",
        f"Program headers: {len(info['program_headers'])} | Sections: {len(info['sections'])} | "
        f"Exports: {info['export_count']} | Imports: {info['import_count']}",
    ]
    if info["program_headers"]:
        lines.append("Program Headers:")
        for ph in info["program_headers"]:
            lines.append(
                f"  {ph['type']:<10} off=0x{ph['offset']:08x} vaddr=0x{ph['vaddr']:08x} "
                f"filesz=0x{ph['filesz']:x} memsz=0x{ph['memsz']:x}"
            )
    if info["sections"]:
        lines.append("Sections:")
        for sec in info["sections"]:
            lines.append(f"  {sec['name'] or '<unnamed>':<20} addr=0x{sec['addr']:08x} size=0x{sec['size']:x}")
    if info["exports"]:
        lines.append("Exported symbols:")
        for sym in info["exports"]:
            lines.append(f"  0x{sym['value']:08x} [{sym['bind']}] {sym['name']}")
    if info["imports"]:
        lines.append("Imported symbols:")
        for sym in info["imports"]:
            lines.append(f"  UNDEF      [{sym['bind']}] {sym['name']}")
    return "\n".join(lines)


_PC_RE = re.compile(r"\bpc\s*[=:]\s*(0x[0-9a-fA-F]+|#x[0-9a-fA-F]+)", re.IGNORECASE)
_ADDR_RE = re.compile(r"\b(?:va|pa|addr|address)\s*[=:]\s*(0x[0-9a-fA-F]+|#x[0-9a-fA-F]+)", re.IGNORECASE)
_SVC_RE = re.compile(r"\bsvc\s*(?:#|=|:)?\s*(0x[0-9a-fA-F]+|#x[0-9a-fA-F]+|\d+|[A-Za-z_][A-Za-z0-9_]*)", re.IGNORECASE)
_DEV_RE = re.compile(r"\b(?:dev|device|mmio)\s*[=:]\s*([A-Za-z0-9_.:-]+)", re.IGNORECASE)


def _norm_hex(token: str) -> str:
    if token.lower().startswith("#x"):
        return "0x" + token[2:].lower()
    if token.lower().startswith("0x"):
        return token.lower()
    return token


def filter_watch_log(
    text: str,
    *,
    group_by: str = "all",
    substr: str | None = None,
    top_n: int = 15,
) -> dict[str, Any]:
    """Filter and group --watch / --watch-pa / --log trace lines by target."""
    counts: dict[str, Counter[str]] = {
        "pc": Counter(),
        "addr": Counter(),
        "svc": Counter(),
        "device": Counter(),
    }
    matched_lines = 0
    low_sub = substr.lower() if substr else None

    for line in text.splitlines():
        s = line.strip()
        if not s:
            continue
        if low_sub and low_sub not in s.lower():
            continue

        hit = False
        if group_by in ("all", "pc"):
            m = _PC_RE.search(s)
            if m:
                counts["pc"][_norm_hex(m.group(1))] += 1
                hit = True
        if group_by in ("all", "addr"):
            m = _ADDR_RE.search(s)
            if m:
                counts["addr"][_norm_hex(m.group(1))] += 1
                hit = True
        if group_by in ("all", "svc"):
            m = _SVC_RE.search(s)
            if m:
                counts["svc"][_norm_hex(m.group(1))] += 1
                hit = True
        if group_by in ("all", "device"):
            m = _DEV_RE.search(s)
            if m:
                counts["device"][m.group(1)] += 1
                hit = True
        if hit:
            matched_lines += 1

    groups: dict[str, list[dict[str, Any]]] = {}
    for key, counter in counts.items():
        if group_by != "all" and key != group_by:
            continue
        groups[key] = [{"key": k, "hits": v} for k, v in counter.most_common(top_n)]

    return {
        "group_by": group_by,
        "filter": substr,
        "matched_lines": matched_lines,
        "groups": groups,
    }


def format_watch_report(report: dict[str, Any]) -> str:
    lines = [
        f"Watch trace summary (group_by={report['group_by']}, matched_lines={report['matched_lines']})"
    ]
    for group, items in report["groups"].items():
        if not items:
            continue
        lines.append(f"Top {group} hotspots:")
        for item in items:
            lines.append(f"  {item['key']:<24} hits={item['hits']}")
    return "\n".join(lines)


_DEFHOOK_RE = re.compile(r"\(\s*defhook\s+([^\s\)]+)", re.IGNORECASE)
_DEFSVC_DECL_RE = re.compile(r"\(\s*defsvc-decl\s+", re.IGNORECASE)
_DEFSVC_RE = re.compile(r"\(\s*defsvc\s+", re.IGNORECASE)
_DEFIPC_IFACE_RE = re.compile(r"\(\s*defipc-interface\s+", re.IGNORECASE)
_DEFIPC_CMD_RE = re.compile(r"\(\s*defipc-cmd\s+", re.IGNORECASE)
_STUB_RE = re.compile(r":stub\b|\bdefstub\b", re.IGNORECASE)
_UNVERIFIED_RE = re.compile(r"\bUNVERIFIED\b")


def _scan_tree(root: Path, *, is_nvn: bool = False) -> dict[str, int]:
    stats = {
        "files": 0,
        "defhook": 0,
        "defsvc_decl": 0,
        "defsvc": 0,
        "defipc_interface": 0,
        "defipc_cmd": 0,
        "stubs": 0,
        "unverified": 0,
    }
    if not root.is_dir():
        return stats
    for path in sorted(root.rglob("*.lisp")):
        stats["files"] += 1
        text = path.read_text(encoding="utf-8", errors="replace")
        stats["defhook"] += len(_DEFHOOK_RE.findall(text))
        stats["defsvc_decl"] += len(_DEFSVC_DECL_RE.findall(text))
        stats["defsvc"] += len(_DEFSVC_RE.findall(text))
        stats["defipc_interface"] += len(_DEFIPC_IFACE_RE.findall(text))
        stats["defipc_cmd"] += len(_DEFIPC_CMD_RE.findall(text))
        stats["stubs"] += len(_STUB_RE.findall(text))
        stats["unverified"] += len(_UNVERIFIED_RE.findall(text))
        if not is_nvn and "stubs" in path.parts:
            stats["stubs"] += 1
    return stats


def audit_nvn_horizon(xspe_root: Path) -> dict[str, Any]:
    """Audit src/sys/nx/ and src/os/horizon/ for entrypoints, stubs, and UNVERIFIED markers."""
    nx_dir = xspe_root / "src" / "sys" / "nx"
    nvn_dir = nx_dir / "nvn"
    horizon_dir = xspe_root / "src" / "os" / "horizon"

    nvn = _scan_tree(nvn_dir, is_nvn=True)
    nx = _scan_tree(nx_dir, is_nvn=True)
    horizon = _scan_tree(horizon_dir, is_nvn=False)

    return {
        "areas": [
            {"area": "src/sys/nx/nvn", **nvn},
            {"area": "src/sys/nx", **nx},
            {"area": "src/os/horizon", **horizon},
        ],
        "totals": {
            "nvn_hooks": nvn["defhook"],
            "svc_decls": horizon["defsvc_decl"],
            "svc_impls": horizon["defsvc"],
            "ipc_interfaces": horizon["defipc_interface"],
            "ipc_cmds": horizon["defipc_cmd"],
            "stubs": nx["stubs"] + horizon["stubs"],
            "unverified": nx["unverified"] + horizon["unverified"],
        },
    }


def format_nvn_audit(report: dict[str, Any]) -> str:
    lines = [
        f"{'Area':<20} {'Files':>6} {'Hooks':>6} {'SVC-D':>6} {'SVC':>6} {'IPC-I':>6} {'IPC-C':>6} {'Stubs':>6} {'UNVER':>6}",
        "-" * 78,
    ]
    for row in report["areas"]:
        lines.append(
            f"{row['area']:<20} {row['files']:>6} {row['defhook']:>6} {row['defsvc_decl']:>6} "
            f"{row['defsvc']:>6} {row['defipc_interface']:>6} {row['defipc_cmd']:>6} "
            f"{row['stubs']:>6} {row['unverified']:>6}"
        )
    return "\n".join(lines)


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description="Cross-console debug & binary inspection tools for xspe.")
    sub = p.add_subparsers(dest="command", required=True)

    p_elf = sub.add_parser("elf-summary", help="Inspect a 32/64-bit LE/BE ELF binary using struct only")
    p_elf.add_argument("file", help="Path to ELF file")
    p_elf.add_argument("--max-symbols", type=int, default=100, help="Max symbols per section to show")
    p_elf.add_argument("--json", action="store_true", help="Emit JSON output")

    p_watch = sub.add_parser("watch-filter", help="Filter and group --watch/--watch-pa/--log traces")
    p_watch.add_argument("log", help="Path to trace log file")
    p_watch.add_argument("--group-by", choices=("all", "pc", "addr", "svc", "device"), default="all")
    p_watch.add_argument("--filter", dest="substr", help="Keep only lines containing substring")
    p_watch.add_argument("--top", type=int, default=15, help="Top hotspots per group")
    p_watch.add_argument("--json", action="store_true", help="Emit JSON output")

    p_audit = sub.add_parser("nvn-audit", help="Audit src/sys/nx/ and src/os/horizon/ coverage")
    p_audit.add_argument("xspe_root", help="Path to xspe repository root")
    p_audit.add_argument("--json", action="store_true", help="Emit JSON output")

    return p


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)

    if args.command == "elf-summary":
        data = Path(args.file).read_bytes()
        info = parse_elf(data, max_symbols=args.max_symbols)
        print(json.dumps(info, indent=2) if args.json else format_elf_summary(info))
        return 0

    if args.command == "watch-filter":
        text = Path(args.log).read_text(encoding="utf-8", errors="replace")
        report = filter_watch_log(text, group_by=args.group_by, substr=args.substr, top_n=args.top)
        print(json.dumps(report, indent=2) if args.json else format_watch_report(report))
        return 0

    if args.command == "nvn-audit":
        report = audit_nvn_horizon(Path(args.xspe_root))
        print(json.dumps(report, indent=2) if args.json else format_nvn_audit(report))
        return 0

    return 1


if __name__ == "__main__":
    raise SystemExit(main())

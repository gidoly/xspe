#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""symbols.py - Cross-arch pure-Python ELF symbol resolver for xspe.

Parses 32-bit and 64-bit ELF binaries, both little-endian and big-endian
(ARM64/NX, ARM32, PPC32/64 GC/Wii/PS3, MIPS N64/PS1/PSP, x86/x86-64, RISC-V,
SH4, etc.) using only the Python standard library.

Extracts symbols from ``.symtab`` (SHT_SYMTAB=2) and falls back to ``.dynsym``
(SHT_DYNSYM=11) when stripped, using each table's linked ``sh_link`` string
table.

Subcommands:
  lookup <elf> <addr> [<addr> ...] [--base <hex>] [--json]
  annotate <elf> <logfile> [--base <hex>]
  list <elf> [--filter <substr>] [--limit N] [--json]
"""

from __future__ import annotations

import argparse
import bisect
import json
import re
import struct
from dataclasses import dataclass
from pathlib import Path
from typing import Any

ELF_MAGIC = b"\x7fELF"
SHT_SYMTAB = 2
SHT_DYNSYM = 11
SHN_UNDEF = 0

# Match 0x-prefixed hex tokens or bare 8..16 hex digit addresses.
_HEX_ADDR_RE = re.compile(
    r"(?<![0-9a-fA-FxX])(0[xX][0-9a-fA-F]+|[0-9a-fA-F]{8,16})(?![0-9a-fA-F])"
)


@dataclass(frozen=True)
class Symbol:
    """Resolved ELF symbol entry."""

    name: str
    addr: int
    size: int
    info: int = 0
    shndx: int = 0
    source: str = ""

    def to_dict(self) -> dict[str, Any]:
        return {
            "name": self.name,
            "addr": f"0x{self.addr:x}",
            "addr_int": self.addr,
            "size": self.size,
            "source": self.source,
        }


def _read_cstr(blob: bytes, offset: int) -> str:
    if offset < 0 or offset >= len(blob):
        return ""
    end = blob.find(b"\x00", offset)
    if end == -1:
        end = len(blob)
    return blob[offset:end].decode("utf-8", errors="replace")


def _extract_section_symbols(
    data: bytes,
    shdrs: list[tuple[int, int, int, int, int, int, int]],
    target_type: int,
    bits: int,
    endian: str,
    source_name: str,
) -> list[Symbol]:
    symbols: list[Symbol] = []
    for sh_type, sh_offset, sh_size, sh_link, sh_entsize in (
        (s[1], s[3], s[4], s[5], s[6]) for s in shdrs
    ):
        if sh_type != target_type:
            continue
        if sh_link >= len(shdrs):
            continue
        str_off = shdrs[sh_link][3]
        str_size = shdrs[sh_link][4]
        if str_off + str_size > len(data) or sh_offset + sh_size > len(data):
            continue
        strtab = data[str_off : str_off + str_size]
        entsize = sh_entsize or (24 if bits == 64 else 16)
        if entsize <= 0:
            continue
        count = sh_size // entsize
        for i in range(count):
            pos = sh_offset + i * entsize
            if bits == 64:
                if pos + 24 > len(data):
                    break
                st_name, st_info, _st_other, st_shndx, st_value, st_size = struct.unpack_from(
                    f"{endian}IBBHQQ", data, pos
                )
            else:
                if pos + 16 > len(data):
                    break
                st_name, st_value, st_size, st_info, _st_other, st_shndx = struct.unpack_from(
                    f"{endian}IIIBBH", data, pos
                )
            if st_shndx == SHN_UNDEF or st_name == 0:
                continue
            name = _read_cstr(strtab, st_name)
            if not name:
                continue
            symbols.append(
                Symbol(
                    name=name,
                    addr=st_value,
                    size=st_size,
                    info=st_info,
                    shndx=st_shndx,
                    source=source_name,
                )
            )
    return symbols


def parse_elf_symbols(data: bytes) -> list[Symbol]:
    """Parse symbols from raw 32/64-bit LE/BE ELF bytes, sorted by address."""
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
    elif ei_data == 2:
        endian = ">"
    else:
        raise ValueError(f"Unsupported ELF endianness: {ei_data}")

    if bits == 32:
        if len(data) < 52:
            raise ValueError("Truncated 32-bit ELF header")
        (
            _e_type,
            _e_machine,
            _e_version,
            _e_entry,
            _e_phoff,
            e_shoff,
            _e_flags,
            _e_ehsize,
            _e_phentsize,
            _e_phnum,
            e_shentsize,
            e_shnum,
            _e_shstrndx,
        ) = struct.unpack_from(f"{endian}HHIIIIIHHHHHH", data, 16)
    else:
        if len(data) < 64:
            raise ValueError("Truncated 64-bit ELF header")
        (
            _e_type,
            _e_machine,
            _e_version,
            _e_entry,
            _e_phoff,
            e_shoff,
            _e_flags,
            _e_ehsize,
            _e_phentsize,
            _e_phnum,
            e_shentsize,
            e_shnum,
            _e_shstrndx,
        ) = struct.unpack_from(f"{endian}HHIQQQIHHHHHH", data, 16)

    if e_shoff == 0 or e_shnum == 0 or e_shentsize == 0:
        return []

    shdrs: list[tuple[int, int, int, int, int, int, int]] = []
    for i in range(e_shnum):
        off = e_shoff + i * e_shentsize
        if bits == 32:
            if off + 40 > len(data):
                break
            sh_name, sh_type, _flags, sh_addr, sh_offset, sh_size, sh_link, _info, _align, sh_entsize = (
                struct.unpack_from(f"{endian}IIIIIIIIII", data, off)
            )
        else:
            if off + 64 > len(data):
                break
            sh_name, sh_type, _flags, sh_addr, sh_offset, sh_size, sh_link, _info, _align, sh_entsize = (
                struct.unpack_from(f"{endian}IIQQQQIIQQ", data, off)
            )
        shdrs.append((sh_name, sh_type, sh_addr, sh_offset, sh_size, sh_link, sh_entsize))

    symbols = _extract_section_symbols(data, shdrs, SHT_SYMTAB, bits, endian, ".symtab")
    if not symbols:
        symbols = _extract_section_symbols(data, shdrs, SHT_DYNSYM, bits, endian, ".dynsym")

    symbols.sort(key=lambda s: (s.addr, s.name))
    return symbols


def load_elf_symbols(path: str | Path) -> list[Symbol]:
    """Load and return sorted ELF symbols from a file path."""
    return parse_elf_symbols(Path(path).read_bytes())


def resolve_address(
    symbols: list[Symbol], addr: int, load_base: int = 0
) -> dict[str, Any] | None:
    """Resolve an address against sorted symbols using optional load_base."""
    if not symbols:
        return None
    target = addr - load_base
    if target < 0:
        return None

    addrs = [s.addr for s in symbols]
    idx = bisect.bisect_right(addrs, target) - 1
    if idx < 0:
        return None

    sym = symbols[idx]
    offset = target - sym.addr
    return {
        "addr": addr,
        "name": sym.name,
        "sym_addr": sym.addr,
        "offset": offset,
        "size": sym.size,
        "formatted": f"{sym.name}+0x{offset:x}",
    }


def annotate_text(text: str, symbols: list[Symbol], load_base: int = 0) -> str:
    """Annotate hex addresses in text/log output with resolved symbol names."""
    if not symbols or not text:
        return text

    def _repl(match: re.Match[str]) -> str:
        tok = match.group(1)
        end = match.end()
        # Skip tokens already followed by a symbol annotation "<...>"
        if text[end : end + 2] == " <":
            return tok
        try:
            addr = int(tok, 16)
        except ValueError:
            return tok
        resolved = resolve_address(symbols, addr, load_base=load_base)
        if resolved is None:
            return tok
        return f"{tok} <{resolved['formatted']}>"

    return _HEX_ADDR_RE.sub(_repl, text)


def _parse_addr(raw: str) -> int:
    text = raw.strip()
    if text.lower().startswith("0x"):
        return int(text, 16)
    return int(text, 16)


def _cmd_lookup(args: argparse.Namespace) -> int:
    symbols = load_elf_symbols(args.elf)
    base = _parse_addr(args.base) if args.base else 0
    results: list[dict[str, Any]] = []
    for raw_addr in args.addrs:
        addr = _parse_addr(raw_addr)
        res = resolve_address(symbols, addr, load_base=base)
        if res is None:
            results.append({"addr": f"0x{addr:x}", "resolved": None})
        else:
            results.append(
                {
                    "addr": f"0x{addr:x}",
                    "name": res["name"],
                    "sym_addr": f"0x{res['sym_addr']:x}",
                    "offset": res["offset"],
                    "size": res["size"],
                    "formatted": res["formatted"],
                }
            )
    if args.json:
        print(json.dumps(results, indent=2))
    else:
        for item in results:
            if item.get("formatted"):
                print(f"{item['addr']} -> {item['formatted']}")
            else:
                print(f"{item['addr']} -> <unresolved>")
    return 0


def _cmd_annotate(args: argparse.Namespace) -> int:
    symbols = load_elf_symbols(args.elf)
    base = _parse_addr(args.base) if args.base else 0
    log_text = Path(args.logfile).read_text(encoding="utf-8", errors="replace")
    print(annotate_text(log_text, symbols, load_base=base), end="")
    return 0


def _cmd_list(args: argparse.Namespace) -> int:
    symbols = load_elf_symbols(args.elf)
    if args.filter:
        needle = args.filter.lower()
        symbols = [s for s in symbols if needle in s.name.lower()]
    if args.limit is not None and args.limit >= 0:
        symbols = symbols[: args.limit]
    if args.json:
        print(json.dumps([s.to_dict() for s in symbols], indent=2))
    else:
        for s in symbols:
            print(f"0x{s.addr:08x}  {s.size:8d}  {s.source:<7s}  {s.name}")
    return 0


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        description="Cross-arch pure-Python ELF symbol resolver for xspe."
    )
    sub = p.add_subparsers(dest="command", required=True)

    p_lookup = sub.add_parser("lookup", help="Resolve one or more hex addresses against an ELF")
    p_lookup.add_argument("elf", help="Path to ELF file")
    p_lookup.add_argument("addrs", nargs="+", help="Hex address(es) to resolve")
    p_lookup.add_argument("--base", help="Load base relocation offset in hex (e.g. 0x80000000)")
    p_lookup.add_argument("--json", action="store_true", help="Emit JSON output")
    p_lookup.set_defaults(func=_cmd_lookup)

    p_ann = sub.add_parser("annotate", help="Annotate hex addresses in a log/profile file")
    p_ann.add_argument("elf", help="Path to ELF file")
    p_ann.add_argument("logfile", help="Path to log or profile file")
    p_ann.add_argument("--base", help="Load base relocation offset in hex (e.g. 0x80000000)")
    p_ann.set_defaults(func=_cmd_annotate)

    p_list = sub.add_parser("list", help="List symbols in an ELF file")
    p_list.add_argument("elf", help="Path to ELF file")
    p_list.add_argument("--filter", help="Case-insensitive substring filter on symbol name")
    p_list.add_argument("--limit", type=int, help="Maximum number of symbols to display")
    p_list.add_argument("--json", action="store_true", help="Emit JSON output")
    p_list.set_defaults(func=_cmd_list)

    return p


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    raise SystemExit(main())

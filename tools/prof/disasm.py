#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
# Copyright 2026 the xspe contributors
"""Cross-architecture disassembler CLI for xspe console targets.

Supports aarch64, arm, ppc, ppc64, mips, mipsel, x86, and x86_64.
Auto-detects llvm-objdump / objdump on PATH, supports --dry-run to inspect
the exact command without requiring binutils, and includes a pure-Python
hex/word dump --fallback so it always produces useful output.

Examples:
    python3 tools/prof/disasm.py --arch aarch64 --addr 0x1000 --hex "000080d2 c0035fd6"
    python3 tools/prof/disasm.py --arch ppc --endian be --dry-run --hex "38600001 4e800020"
    python3 tools/prof/disasm.py --arch mips --fallback --file code.bin --offset 0x40 --len 64
"""

from __future__ import annotations

import argparse
import re
import shlex
import shutil
import struct
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Sequence

ARCH_SPECS: dict[str, dict[str, object]] = {
    "aarch64": {
        "default_endian": "le",
        "word_size": 4,
        "llvm_triple": {"le": "aarch64", "be": "aarch64_be"},
        "objdump_arch": "aarch64",
    },
    "arm": {
        "default_endian": "le",
        "word_size": 4,
        "llvm_triple": {"le": "armv7", "be": "armebv7"},
        "llvm_triple_thumb": {"le": "thumbv7", "be": "thumbebv7"},
        "objdump_arch": "arm",
    },
    "ppc": {
        "default_endian": "be",
        "word_size": 4,
        "llvm_triple": {"be": "powerpc", "le": "powerpcle"},
        "objdump_arch": "powerpc:common",
    },
    "ppc64": {
        "default_endian": "be",
        "word_size": 4,
        "llvm_triple": {"be": "powerpc64", "le": "powerpc64le"},
        "objdump_arch": "powerpc:common64",
    },
    "mips": {
        "default_endian": "be",
        "word_size": 4,
        "llvm_triple": {"be": "mips", "le": "mipsel"},
        "objdump_arch": "mips",
    },
    "mipsel": {
        "default_endian": "le",
        "word_size": 4,
        "llvm_triple": {"le": "mipsel", "be": "mips"},
        "objdump_arch": "mips",
    },
    "x86": {
        "default_endian": "le",
        "word_size": 1,
        "llvm_triple": {"le": "i386", "be": "i386"},
        "objdump_arch": "i386",
    },
    "x86_64": {
        "default_endian": "le",
        "word_size": 1,
        "llvm_triple": {"le": "x86_64", "be": "x86_64"},
        "objdump_arch": "i386:x86-64",
    },
}

_HEX_PREFIX_RE = re.compile(r"0[xX]")


def parse_int(text: str) -> int:
    """Parse decimal or 0x-prefixed hex integer."""
    return int(text.strip(), 0)


def parse_hex_bytes(text: str) -> bytes:
    """Parse hex bytes or words, ignoring whitespace, commas, underscores, and 0x prefixes."""
    cleaned = _HEX_PREFIX_RE.sub("", text)
    cleaned = re.sub(r"[\s,_:]+", "", cleaned)
    if not cleaned:
        raise ValueError("hex input is empty")
    if len(cleaned) % 2 != 0:
        raise ValueError(f"hex input has odd number of nibbles ({len(cleaned)})")
    try:
        return bytes.fromhex(cleaned)
    except ValueError as exc:
        raise ValueError(f"invalid hex input: {exc}") from exc


def resolve_endian(arch: str, endian: str | None) -> str:
    """Return effective endianness ('le' or 'be') for the target architecture."""
    if endian in ("le", "be"):
        return endian
    return str(ARCH_SPECS[arch]["default_endian"])


def find_objdump(override: str | None = None) -> tuple[str | None, str]:
    """Locate llvm-objdump or objdump on PATH.

    Returns (executable_path_or_None, kind) where kind is 'llvm' or 'gnu'.
    """
    if override:
        name = Path(override).name.lower()
        kind = "llvm" if "llvm" in name else "gnu"
        return override, kind
    for candidate in ("llvm-objdump", "objdump"):
        found = shutil.which(candidate)
        if found:
            return found, ("llvm" if "llvm" in candidate else "gnu")
    return None, "llvm"


def build_disasm_command(
    arch: str,
    endian: str,
    addr: int,
    input_path: str,
    *,
    thumb: bool = False,
    tool_path: str | None = None,
    tool_kind: str = "llvm",
) -> list[str]:
    """Build the exact llvm-objdump or GNU objdump command line."""
    spec = ARCH_SPECS[arch]
    exe = tool_path or ("llvm-objdump" if tool_kind == "llvm" else "objdump")
    if tool_kind == "llvm":
        triple_key = "llvm_triple_thumb" if (arch == "arm" and thumb) else "llvm_triple"
        triple_map = spec[triple_key]  # type: ignore[index]
        triple = triple_map[endian]
        return [
            exe,
            "-D",
            "-b",
            "binary",
            f"--triple={triple}",
            f"--adjust-vma={addr:#x}",
            input_path,
        ]
    gnu_arch = str(spec["objdump_arch"])
    endian_flag = "-EB" if endian == "be" else "-EL"
    cmd = [
        exe,
        "-D",
        "-b",
        "binary",
        "-m",
        gnu_arch,
        endian_flag,
        f"--adjust-vma={addr:#x}",
    ]
    if arch == "arm" and thumb:
        cmd.append("-Mforce-thumb")
    cmd.append(input_path)
    return cmd


def _format_ascii(chunk: bytes) -> str:
    return "".join(chr(b) if 0x20 <= b < 0x7F else "." for b in chunk)


def format_fallback_dump(
    data: bytes,
    arch: str,
    endian: str,
    base_addr: int,
    *,
    thumb: bool = False,
    bytes_per_line: int = 16,
) -> str:
    """Pure-Python hex/word dump fallback requiring no external binutils."""
    spec = ARCH_SPECS[arch]
    word_size = 2 if (arch == "arm" and thumb) else int(spec["word_size"])  # type: ignore[arg-type]
    fmt_char = {1: "B", 2: "H", 4: "I"}[word_size]
    endian_prefix = ">" if endian == "be" else "<"
    endian_label = "BE" if endian == "be" else "LE"
    mode_label = f"{arch}/thumb" if (arch == "arm" and thumb) else arch

    lines = [
        f"; fallback dump ({mode_label}, {endian_label}, {len(data)} bytes, base={base_addr:#x})"
    ]
    if not data:
        return "\n".join(lines)

    for offset in range(0, len(data), bytes_per_line):
        row = data[offset : offset + bytes_per_line]
        row_addr = base_addr + offset
        hex_bytes = " ".join(f"{b:02x}" for b in row)

        words: list[str] = []
        if word_size > 1:
            for i in range(0, len(row), word_size):
                chunk = row[i : i + word_size]
                if len(chunk) == word_size:
                    val = struct.unpack(endian_prefix + fmt_char, chunk)[0]
                    words.append(f"{val:0{word_size * 2}x}")
                else:
                    words.append(chunk.hex().ljust(word_size * 2, "."))
            word_col = " ".join(words)
            lines.append(f"  {row_addr:08x}:  {hex_bytes:<47}  [{word_col}]  |{_format_ascii(row)}|")
        else:
            lines.append(f"  {row_addr:08x}:  {hex_bytes:<47}  |{_format_ascii(row)}|")
    return "\n".join(lines)


def _load_input_bytes(args: argparse.Namespace) -> tuple[bytes, str | None]:
    """Return (raw_bytes, existing_file_path_or_None)."""
    if args.hex is not None:
        return parse_hex_bytes(args.hex), None
    if args.file is not None:
        path = Path(args.file)
        if not path.is_file():
            raise FileNotFoundError(f"input file not found: {path}")
        raw = path.read_bytes()
        offset = args.offset
        if offset < 0 or offset > len(raw):
            raise ValueError(f"offset {offset} out of range for {len(raw)}-byte file")
        end = len(raw) if args.len is None else min(len(raw), offset + args.len)
        if args.len is not None and args.len < 0:
            raise ValueError("--len must be nonnegative")
        return raw[offset:end], str(path)
    raise ValueError("either --hex or --file is required")


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="disasm.py",
        description="Cross-architecture disassembler CLI for xspe console targets.",
    )
    parser.add_argument(
        "--arch",
        required=True,
        choices=sorted(ARCH_SPECS.keys()),
        help="Target architecture.",
    )
    parser.add_argument(
        "--endian",
        choices=("le", "be"),
        default=None,
        help="Byte order override (defaults to target architecture endianness).",
    )
    parser.add_argument(
        "--addr",
        type=parse_int,
        default=0,
        help="Base load address (decimal or 0x hex, default: 0).",
    )
    parser.add_argument(
        "--thumb",
        action="store_true",
        help="Decode ARM code in Thumb mode (only applies to --arch arm).",
    )

    src = parser.add_mutually_exclusive_group(required=True)
    src.add_argument(
        "--hex",
        default=None,
        help="Raw hex bytes or words to disassemble (spaces/commas/0x allowed).",
    )
    src.add_argument(
        "--file",
        default=None,
        help="Path to raw binary file.",
    )

    parser.add_argument(
        "--offset",
        type=parse_int,
        default=0,
        help="Byte offset into --file (default: 0).",
    )
    parser.add_argument(
        "--len",
        type=parse_int,
        default=None,
        help="Number of bytes to read from --file (default: to EOF).",
    )
    parser.add_argument(
        "--objdump",
        default=None,
        help="Explicit path to llvm-objdump or objdump executable.",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Print the exact disassembler command without running it.",
    )
    parser.add_argument(
        "--fallback",
        action="store_true",
        help="Use the built-in pure-Python hex/word dump fallback.",
    )
    return parser


def main(argv: Sequence[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    endian = resolve_endian(args.arch, args.endian)

    if args.dry_run:
        tool_path, tool_kind = find_objdump(args.objdump)
        input_label = args.file if args.file is not None else "<input.bin>"
        cmd = build_disasm_command(
            args.arch,
            endian,
            args.addr,
            input_label,
            thumb=args.thumb,
            tool_path=tool_path,
            tool_kind=tool_kind,
        )
        print(" ".join(shlex.quote(part) for part in cmd))
        return 0

    try:
        data, file_path = _load_input_bytes(args)
    except (FileNotFoundError, ValueError) as exc:
        print(f"disasm: error: {exc}", file=sys.stderr)
        return 2

    if args.fallback:
        print(format_fallback_dump(data, args.arch, endian, args.addr, thumb=args.thumb))
        return 0

    tool_path, tool_kind = find_objdump(args.objdump)
    if tool_path is None:
        print(
            "disasm: note: llvm-objdump/objdump not found on PATH; using fallback dump",
            file=sys.stderr,
        )
        print(format_fallback_dump(data, args.arch, endian, args.addr, thumb=args.thumb))
        return 0

    with tempfile.TemporaryDirectory() as tmp:
        raw_path = file_path
        if raw_path is None or args.offset != 0 or args.len is not None:
            tmp_file = Path(tmp) / "input.bin"
            tmp_file.write_bytes(data)
            raw_path = str(tmp_file)
        cmd = build_disasm_command(
            args.arch,
            endian,
            args.addr,
            raw_path,
            thumb=args.thumb,
            tool_path=tool_path,
            tool_kind=tool_kind,
        )
        try:
            result = subprocess.run(cmd, check=False, capture_output=True, text=True)
        except OSError as exc:
            print(f"disasm: error: failed to run {tool_path}: {exc}", file=sys.stderr)
            return 1
        if result.stdout:
            sys.stdout.write(result.stdout)
        if result.stderr:
            sys.stderr.write(result.stderr)
        return result.returncode


if __name__ == "__main__":
    raise SystemExit(main())

#!/usr/bin/env python3
"""Regression test: unix.c guest_clock_shift_ns avoids 8-byte atomics on i486."""
# SPDX-License-Identifier: GPL-3.0-or-later

import os
import re
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
UNIX_C = os.path.join(ROOT, "tools", "ctil", "resolute", "unix", "unix.c")


def extract_clock_shift_block(src: str) -> str:
    m = re.search(
        r"(#ifdef CTIL_ONE_THREAD\s+static int64_t guest_clock_shift_ns;.*?^#endif)",
        src,
        re.MULTILINE | re.DOTALL,
    )
    if not m:
        raise RuntimeError("guest_clock_shift_ns helper block not found in unix.c")
    return m.group(1)


def main() -> int:
    with open(UNIX_C, "r", encoding="utf-8") as f:
        src = f.read()

    block = extract_clock_shift_block(src)
    rest = src.replace(block, "")
    if re.search(r"__atomic_(?:load|store)_n\s*\(\s*&guest_clock_shift_ns\b", rest):
        print(
            "FAIL: direct __atomic_load_n/__atomic_store_n on guest_clock_shift_ns outside guarded helpers",
            file=sys.stderr,
        )
        return 1

    clang = shutil.which("clang")
    if not clang:
        print("OK: guarded helpers present (clang check skipped: clang not found)")
        return 0

    harness = (
        "#include <stdint.h>\n"
        + block
        + "\nint64_t test_load(void) { return guest_clock_shift_load(); }\n"
        + "void test_store(int64_t v) { guest_clock_shift_store(v); }\n"
    )

    with tempfile.NamedTemporaryFile("w", suffix=".c", delete=False, encoding="utf-8") as tf:
        tf.write(harness)
        tmp_path = tf.name

    try:
        # 1. i486 32-bit seqlock: must compile cleanly under -Werror -Watomic-alignment
        #    and must not emit libatomic __atomic_load / __atomic_store helper calls.
        res = subprocess.run(
            [
                clang,
                "--target=i486-pc-linux-gnu",
                "-march=i486",
                "-ffreestanding",
                "-std=c99",
                "-O2",
                "-Wall",
                "-Wextra",
                "-Werror",
                "-Watomic-alignment",
                "-S",
                "-o",
                "-",
                tmp_path,
            ],
            capture_output=True,
            text=True,
        )
        if res.returncode != 0:
            print(f"FAIL: clang i486 build failed (exit {res.returncode})", file=sys.stderr)
            print(res.stderr, file=sys.stderr)
            return res.returncode
        if re.search(r"__atomic_(?:load|store)(?:_8)?\b", res.stdout):
            print("FAIL: i486 codegen emitted libatomic helper call", file=sys.stderr)
            return 1

        # 2. i486 single-threaded and x86_64 64-bit atomic paths (must emit codegen so
        #    -Watomic-alignment runs, and must not emit libatomic helper calls).
        for extra in (
            ["--target=i486-pc-linux-gnu", "-march=i486", "-DCTIL_ONE_THREAD"],
            ["--target=x86_64-pc-linux-gnu"],
        ):
            res2 = subprocess.run(
                [
                    clang,
                    *extra,
                    "-ffreestanding",
                    "-std=c99",
                    "-O2",
                    "-Wall",
                    "-Wextra",
                    "-Werror",
                    "-Watomic-alignment",
                    "-S",
                    "-o",
                    "-",
                    tmp_path,
                ],
                capture_output=True,
                text=True,
            )
            if res2.returncode != 0:
                print(f"FAIL: clang {' '.join(extra)} failed (exit {res2.returncode})", file=sys.stderr)
                print(res2.stderr, file=sys.stderr)
                return res2.returncode
            if re.search(r"__atomic_(?:load|store)(?:_8)?\b", res2.stdout):
                print(f"FAIL: clang {' '.join(extra)} emitted libatomic helper call", file=sys.stderr)
                return 1
    finally:
        os.unlink(tmp_path)

    print("OK: unix.c guest_clock_shift_ns passes i486/x86_64 -Werror -Watomic-alignment checks")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

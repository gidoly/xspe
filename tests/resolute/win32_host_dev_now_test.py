#!/usr/bin/env python3
"""Regression test: win32.c defines CTIL_N(host_dev_now_ns) and compiles cleanly."""
# SPDX-License-Identifier: GPL-3.0-or-later

import os
import re
import shutil
import subprocess
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
WIN32_C = os.path.join(ROOT, "tools", "ctil", "resolute", "win32", "win32.c")


def main() -> int:
    with open(WIN32_C, "r", encoding="utf-8") as f:
        src = f.read()

    if not re.search(
        r"uint64_t\s+CTIL_N\(host_dev_now_ns\)\s*\(\s*void\s*\)\s*\{\s*return\s+mono_ns\(\);\s*\}",
        src,
    ):
        print(f"FAIL: {WIN32_C} does not define CTIL_N(host_dev_now_ns)(void) returning mono_ns()", file=sys.stderr)
        return 1

    clang = shutil.which("clang")
    if not clang or sys.platform != "win32":
        print("OK: definition present (clang syntax check skipped on non-win32 or missing clang)")
        return 0

    inc_dirs = [
        os.path.join(ROOT, "tools", "ctil", "resolute", "unix"),
        os.path.join(ROOT, "tools", "ctil", "resolute", "win32"),
        os.path.join(ROOT, "tools", "ctil", "resolute", "common"),
        os.path.join(ROOT, "tools", "ctil", "resolute", "window"),
    ]
    cmd = [
        clang,
        "-std=c99",
        "-O2",
        "-ffp-contract=off",
        "-Wall",
        "-Wextra",
        "-Werror",
        "-fsyntax-only",
        "-DCTIL_PREFIX=kit",
        *[f"-I{d}" for d in inc_dirs],
        WIN32_C,
    ]
    res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True)
    if res.returncode != 0:
        print(f"FAIL: clang syntax check failed (exit {res.returncode})", file=sys.stderr)
        if res.stdout:
            print(res.stdout, file=sys.stderr)
        if res.stderr:
            print(res.stderr, file=sys.stderr)
        return res.returncode

    print("OK: win32.c defines CTIL_N(host_dev_now_ns) and passes clang -fsyntax-only")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

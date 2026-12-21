#!/usr/bin/env python3
"""Regression test: win32.c unlinks TLS rec_counts on thread exit (no UAF in host_rec_count)."""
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

    checks = [
        (r"static\s+void\s+rec_counts_leave\s*\(", "rec_counts_leave definition"),
        (r"rec_counts_gone\[k\]\s*\+=", "folding exiting thread counts into rec_counts_gone"),
        (r"rec_counts_leave_fls", "FLS thread-exit destructor callback"),
        (r'GetProcAddress\s*\(\s*k32\s*,\s*"FlsAlloc"\s*\)', "dynamic FlsAlloc lookup"),
        (r'GetProcAddress\s*\(\s*k32\s*,\s*"FlsSetValue"\s*\)', "dynamic FlsSetValue lookup"),
        (r"rec_counts_leave\s*\(\s*&CTIL_N\(rec_counts_mine\)\s*\)", "sched_main explicit rec_counts_leave"),
    ]
    for pattern, desc in checks:
        if not re.search(pattern, src):
            print(f"FAIL: {WIN32_C} missing {desc}", file=sys.stderr)
            return 1

    clang = shutil.which("clang")
    if not clang or sys.platform != "win32":
        print("OK: rec_counts thread-exit cleanup present (clang syntax check skipped)")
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

    print("OK: win32.c unlinks TLS rec_counts on thread exit and passes clang -fsyntax-only")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

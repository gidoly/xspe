#!/usr/bin/env python3
"""Regression test: win32.c enables 1 ms timer period on modern Windows and pairs timeEndPeriod(1) on exit."""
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
        (
            r'GetProcAddress\s*\(\s*mm\s*,\s*"timeBeginPeriod"\s*\)',
            "dynamic timeBeginPeriod lookup from winmm.dll",
        ),
        (
            r'GetProcAddress\s*\(\s*mm\s*,\s*"timeEndPeriod"\s*\)',
            "dynamic timeEndPeriod lookup from winmm.dll",
        ),
        (
            r"atexit\s*\(\s*win32_hires_period_cleanup\s*\)",
            "atexit registration of win32_hires_period_cleanup",
        ),
        (
            r"static\s+void\s+win32_hires_period_cleanup\s*\(\s*void\s*\)\s*\{[^}]*p_time_end_period\s*\(\s*1\s*\)",
            "idempotent timeEndPeriod(1) in win32_hires_period_cleanup",
        ),
        (
            r"int\s+main\s*\([^)]*\)\s*\{[\s\S]*?#ifdef\s+CTIL_WIN32_9X[\s\S]*?timeBeginPeriod\s*\(\s*1\s*\)\s*;[\s\S]*?#else[\s\S]*?win32_hires_enable_1ms_period\s*\(\s*\)\s*;[\s\S]*?#endif",
            "unconditional win32_hires_enable_1ms_period() in modern Windows main()",
        ),
        (
            r"sched_init_cb\s*\([^)]*\)\s*\{[\s\S]*?#else[\s\S]*?win32_hires_enable_1ms_period\s*\(\s*\)\s*;[\s\S]*?#endif",
            "win32_hires_enable_1ms_period() in sched_init_cb() for CTIL_NO_MAIN builds",
        ),
    ]
    for pattern, desc in checks:
        if not re.search(pattern, src):
            print(f"FAIL: {WIN32_C} missing {desc}", file=sys.stderr)
            return 1

    clang = shutil.which("clang")
    if not clang or sys.platform != "win32":
        print("OK: 1 ms timer period startup & exit cleanup present (clang syntax check skipped)")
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

    print("OK: win32.c enables 1 ms timer period on modern Windows and passes clang -fsyntax-only")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

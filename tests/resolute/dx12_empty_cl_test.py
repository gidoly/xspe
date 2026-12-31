#!/usr/bin/env python3
"""Regression test: DX12 headless !need_dump skips empty CL submit when idle."""
# SPDX-License-Identifier: GPL-3.0-or-later

import os
import re
import shutil
import subprocess
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
PRESENT_C = os.path.join(ROOT, "tools", "ctil", "resolute", "dx12", "present.c")


def main() -> int:
    with open(PRESENT_C, "r", encoding="utf-8") as f:
        src = f.read()

    # Headless !need_dump path must skip host_dx12p_frame_begin / empty CL submit
    # whenever !P.recording && !P.wb_pending (for both NULL and non-NULL src).
    m = re.search(
        r"if\s*\(!need_dump\)\s*\{(?P<body>.*?)CTIL_N\(host_dx12p_frame_begin\)",
        src,
        re.S,
    )
    if not m:
        print(f"FAIL: {PRESENT_C} missing headless !need_dump block", file=sys.stderr)
        return 1
    head_before_begin = m.group("body")
    for pattern, desc in [
        (r"if\s*\(!P\.recording\s*&&\s*!P\.wb_pending\)", "!P.recording && !P.wb_pending guard"),
        (r"P\.last_shown_img\s*=\s*image;", "last_shown_img update"),
        (r"P\.read_stale\s*=\s*\(src\s*!=\s*NULL\);", "read_stale update"),
        (r"P\.frames\+\+;", "frames increment"),
        (r"P\.pending_present_mode\s*=\s*src\s*\?\s*3\s*:\s*0;", "pending_present_mode update"),
    ]:
        if not re.search(pattern, head_before_begin):
            print(
                f"FAIL: {PRESENT_C} headless !need_dump fast path missing {desc} before frame_begin",
                file=sys.stderr,
            )
            return 1

    # Syntax-check tools/ctil/resolute/dx12/present.c with clang -Werror on Windows
    clang = shutil.which("clang")
    if not clang or sys.platform != "win32":
        print("OK: DX12 headless empty-CL skip verified (present.c clang syntax check skipped)")
        return 0

    inc_dirs = [
        os.path.join(ROOT, "tools", "ctil", "resolute", "dx12"),
        os.path.join(ROOT, "tools", "ctil", "resolute", "common"),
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
        PRESENT_C,
    ]
    res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True)
    if res.returncode != 0:
        print(f"FAIL: clang syntax check on present.c failed (exit {res.returncode})", file=sys.stderr)
        if res.stdout:
            print(res.stdout, file=sys.stderr)
        if res.stderr:
            print(res.stderr, file=sys.stderr)
        return res.returncode

    print("OK: DX12 headless empty-CL skip verified and present.c passes clang -fsyntax-only")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

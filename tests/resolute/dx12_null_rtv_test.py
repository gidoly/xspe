#!/usr/bin/env python3
"""Regression test: dx12.c substitutes a valid null RTV descriptor for zero handles in OMSetRenderTargets."""
# SPDX-License-Identifier: GPL-3.0-or-later

import os
import re
import shutil
import subprocess
import sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
DX12_C = os.path.join(ROOT, "tools", "ctil", "resolute", "dx12", "dx12.c")


def main() -> int:
    with open(DX12_C, "r", encoding="utf-8") as f:
        src = f.read()

    checks = [
        (r"D3D12_DESCRIPTOR_HEAP_TYPE_RTV", "RTV descriptor heap type for null RTV"),
        (
            r"ID3D12Device_CreateRenderTargetView\s*\(\s*dev\s*,\s*NULL\s*,",
            "CreateRenderTargetView with NULL resource for null RTV descriptor",
        ),
        (r"DXGI_FORMAT_R8G8B8A8_UNORM", "valid format on null RTV desc"),
        (r"D3D12_RTV_DIMENSION_TEXTURE2D", "TEXTURE2D dimension on null RTV desc"),
        (r"dx12_release_null_rtv\s*\(\s*\)", "null RTV heap cleanup on device shutdown"),
        (r"rtvs\[i\]\.ptr\s*==\s*0", "zero RTV handle detection in host_dx12_cmd_om_set_render_targets"),
        (r"dx12_get_null_rtv\s*\(\s*cl\s*\)", "null RTV substitution in host_dx12_cmd_om_set_render_targets"),
        (r"dsv\.ptr\s*!=\s*0", "zero DSV handle guard in host_dx12_cmd_om_set_render_targets"),
    ]
    for pattern, desc in checks:
        if not re.search(pattern, src):
            print(f"FAIL: {DX12_C} missing {desc}", file=sys.stderr)
            return 1

    clang = shutil.which("clang")
    if not clang or sys.platform != "win32":
        print("OK: dx12.c null RTV descriptor handling present (clang syntax check skipped)")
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
        DX12_C,
    ]
    res = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True)
    if res.returncode != 0:
        print(f"FAIL: clang syntax check failed (exit {res.returncode})", file=sys.stderr)
        if res.stdout:
            print(res.stdout, file=sys.stderr)
        if res.stderr:
            print(res.stderr, file=sys.stderr)
        return res.returncode

    print("OK: dx12.c substitutes null RTV descriptor in OMSetRenderTargets and passes clang -fsyntax-only")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

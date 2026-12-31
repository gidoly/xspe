#!/usr/bin/env python3
"""Regression test: mid-frame DX12 blits pass live P.cl to dx12_cmd_state_reset."""
# SPDX-License-Identifier: GPL-3.0-or-later

import os
import re
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
DX12_DIR = os.path.join(ROOT, "tools", "ctil", "resolute", "dx12")
PRESENT_C = os.path.join(DX12_DIR, "present.c")
DX12_C = os.path.join(DX12_DIR, "dx12.c")


def extract_c_function(src: str, sig_regex: str) -> str:
    for m in re.finditer(sig_regex, src):
        # Skip forward declarations (those ending in ';' before '{').
        pos = m.end()
        if src[m.end() - 1] == "(":
            paren_depth = 1
            while pos < len(src) and paren_depth > 0:
                if src[pos] == "(":
                    paren_depth += 1
                elif src[pos] == ")":
                    paren_depth -= 1
                pos += 1
        while pos < len(src) and src[pos].isspace():
            pos += 1
        if pos >= len(src) or src[pos] != "{":
            continue
        brace = pos
        depth = 0
        for i in range(brace, len(src)):
            ch = src[i]
            if ch == "{":
                depth += 1
            elif ch == "}":
                depth -= 1
                if depth == 0:
                    return src[m.start() : i + 1]
    raise AssertionError(f"function definition matching {sig_regex!r} not found")


def check_blit_callers(present_src: str) -> None:
    targets = [
        ("dx12p_blit_to_rtv", r"static\s+int\s+dx12p_blit_to_rtv\s*\("),
        ("dx12p_blit_depth_image", r"static\s+int32_t\s+dx12p_blit_depth_image\s*\("),
    ]
    live_call = r"CTIL_N\(dx12_cmd_state_reset\)\s*\(\s*\(uint64_t\)\s*\(uintptr_t\)\s*P\.cl\s*\)\s*;"
    zero_call = r"CTIL_N\(dx12_cmd_state_reset\)\s*\(\s*0\s*\)\s*;"
    for name, sig in targets:
        body = extract_c_function(present_src, sig)
        if re.search(zero_call, body):
            raise AssertionError(f"{name} must not call dx12_cmd_state_reset(0) while P.cl is open")
        if not re.search(live_call, body):
            raise AssertionError(f"{name} must call CTIL_N(dx12_cmd_state_reset)((uint64_t)(uintptr_t)P.cl)")


def check_all_zero_resets_follow_close(path: str, src: str) -> None:
    lines = src.splitlines()
    for idx, line in enumerate(lines):
        if re.search(r"CTIL_N\(dx12_cmd_state_reset\)\s*\(\s*0\s*\)", line):
            window = "\n".join(lines[max(0, idx - 5) : idx + 1])
            if "ID3D12GraphicsCommandList_Close(" not in window:
                raise AssertionError(
                    f"{path}:{idx + 1}: dx12_cmd_state_reset(0) is not immediately after "
                    f"ID3D12GraphicsCommandList_Close"
                )


def check_reset_semantics(dx12_src: str) -> None:
    body = extract_c_function(dx12_src, r"void\s+CTIL_N\(dx12_cmd_state_reset\)\s*\(\s*uint64_t\s+cmd_list\s*\)")
    required = [
        (r"memset\s*\(\s*&g_dx12_state\s*,\s*0\s*,\s*sizeof\s+g_dx12_state\s*\)", "clear g_dx12_state"),
        (r"g_dx12_state\.cl\s*=\s*cmd_list\s*;", "preserve cmd_list in g_dx12_state.cl"),
        (r"g_dx12_state_closed\s*=\s*\(\s*cmd_list\s*==\s*0\s*\)\s*;", "keep g_dx12_state_closed == 0 for live cl"),
        (r"g_dx12_gfx_rs_gen\s*\+\+\s*;", "bump g_dx12_gfx_rs_gen"),
    ]
    for pattern, desc in required:
        if not re.search(pattern, body):
            raise AssertionError(f"dx12_cmd_state_reset missing: {desc}")


def run_behavioral_harness(dx12_src: str, cc: str) -> None:
    reset_body = extract_c_function(
        dx12_src, r"void\s+CTIL_N\(dx12_cmd_state_reset\)\s*\(\s*uint64_t\s+cmd_list\s*\)"
    )
    harness = f"""
#include <assert.h>
#include <stdint.h>
#include <string.h>

#define CTIL_N(x) x

static void dx12_cmd_lock(void) {{}}
static void dx12_cmd_unlock(void) {{}}

struct dx12_cmd_state {{
    uint64_t cl;
    uint64_t pso;
    uint64_t root_sig;
    uint32_t vp_count;
    uint32_t sc_count;
    int render_pass_active;
}};

static struct dx12_cmd_state g_dx12_state;
static int g_dx12_state_closed;
static uint64_t g_dx12_gfx_rs_gen = 1u;

{reset_body}

int main(void) {{
    const uint64_t live_cl = 0x12345678ULL;
    g_dx12_state.cl = live_cl;
    g_dx12_state.pso = 0xAAu;
    g_dx12_state.root_sig = 0xBBu;
    g_dx12_state.vp_count = 1u;
    g_dx12_state.sc_count = 1u;
    g_dx12_state.render_pass_active = 1;
    g_dx12_state_closed = 0;

    dx12_cmd_state_reset(live_cl);
    assert(g_dx12_state_closed == 0);
    assert(g_dx12_state.cl == live_cl);
    assert(g_dx12_state.pso == 0u);
    assert(g_dx12_state.root_sig == 0u);
    assert(g_dx12_state.vp_count == 0u);
    assert(g_dx12_state.sc_count == 0u);
    assert(g_dx12_state.render_pass_active == 0);
    assert(g_dx12_gfx_rs_gen == 2u);

    dx12_cmd_state_reset(0u);
    assert(g_dx12_state_closed == 1);
    assert(g_dx12_state.cl == 0u);
    assert(g_dx12_gfx_rs_gen == 3u);
    return 0;
}}
"""
    with tempfile.TemporaryDirectory() as td:
        src_path = os.path.join(td, "harness.c")
        exe_path = os.path.join(td, "harness.exe" if sys.platform == "win32" else "harness")
        with open(src_path, "w", encoding="utf-8") as f:
            f.write(harness)
        res = subprocess.run([cc, "-std=c99", "-Wall", "-Wextra", "-Werror", src_path, "-o", exe_path],
                             capture_output=True, text=True)
        if res.returncode != 0:
            raise AssertionError(f"harness compile failed:\n{res.stdout}\n{res.stderr}")
        run = subprocess.run([exe_path], capture_output=True, text=True)
        if run.returncode != 0:
            raise AssertionError(f"harness execution failed (exit {run.returncode}):\n{run.stdout}\n{run.stderr}")


def main() -> int:
    with open(PRESENT_C, "r", encoding="utf-8") as f:
        present_src = f.read()
    with open(DX12_C, "r", encoding="utf-8") as f:
        dx12_src = f.read()

    check_blit_callers(present_src)
    check_all_zero_resets_follow_close(PRESENT_C, present_src)
    check_all_zero_resets_follow_close(DX12_C, dx12_src)
    check_reset_semantics(dx12_src)

    cc = shutil.which("clang") or shutil.which("gcc") or shutil.which("cc")
    if cc:
        run_behavioral_harness(dx12_src, cc)

    clang = shutil.which("clang")
    if clang and sys.platform == "win32":
        inc_dirs = [
            DX12_DIR,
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

    print("OK: mid-frame DX12 blits pass live P.cl to dx12_cmd_state_reset and keep command list open")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

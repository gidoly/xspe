#!/usr/bin/env python3
"""Contract & compile checks for DX12 arena reset, SRV format guard, and clear-value fixes."""
# SPDX-License-Identifier: GPL-3.0-or-later

import pathlib
import re
import shutil
import subprocess
import sys

ROOT = pathlib.Path(__file__).resolve().parents[2]
FRAME_LISP = ROOT / "src" / "present" / "dx12frame.lisp"
GFX_LISP = ROOT / "src" / "present" / "dx12gfx.lisp"
PRESENT_C = ROOT / "tools" / "ctil" / "resolute" / "dx12" / "present.c"
DX12_C = ROOT / "tools" / "ctil" / "resolute" / "dx12" / "dx12.c"


def extract_defun(text: str, name: str) -> str:
    m = re.search(rf"^\(defun {re.escape(name)}\b", text, re.MULTILINE)
    assert m is not None, f"defun {name} not found"
    start = m.start()
    depth = 0
    in_str = False
    esc = False
    in_comment = False
    for i in range(start, len(text)):
        ch = text[i]
        if in_comment:
            if ch == "\n":
                in_comment = False
            continue
        if in_str:
            if esc:
                esc = False
            elif ch == "\\":
                esc = True
            elif ch == '"':
                in_str = False
            continue
        if ch == ";":
            in_comment = True
        elif ch == '"':
            in_str = True
        elif ch == "(":
            depth += 1
        elif ch == ")":
            depth -= 1
            if depth == 0:
                return text[start : i + 1]
    raise AssertionError(f"unbalanced parens in defun {name}")


def extract_c_func(text: str, name: str) -> str:
    m = re.search(rf"(?:CTIL_N\({re.escape(name)}\)|\b{re.escape(name)})\s*\([^;]*?\)\s*\{{", text, re.DOTALL)
    assert m is not None, f"C function {name} not found"
    start = m.start()
    brace = text.index("{", m.start())
    depth = 0
    for i in range(brace, len(text)):
        if text[i] == "{":
            depth += 1
        elif text[i] == "}":
            depth -= 1
            if depth == 0:
                return text[start : i + 1]
    raise AssertionError(f"unbalanced braces in C function {name}")


def test_dx12frame_arena_resets() -> None:
    text = FRAME_LISP.read_text(encoding="utf-8")

    # present-sampler must guard desc=0 and call dx12a-reset before returning
    ps = extract_defun(text, "present-sampler")
    assert "(when (= desc 0)" in ps, "present-sampler missing (= desc 0) guard"
    assert ps.count("(dx12a-reset ar)") >= 2, (
        "present-sampler must reset arena on both desc=0 and normal exit"
    )
    assert ps.index("(dx12a-reset ar)") < ps.index("(dx12-fill-sampler-desc"), (
        "present-sampler must guard & reset before dx12-fill-sampler-desc"
    )

    # present-show-black must reset arena after dx12-emit-clear-rtv
    sb = extract_defun(text, "present-show-black")
    assert "(dx12-emit-clear-rtv" in sb
    clear_pos = sb.index("(dx12-emit-clear-rtv")
    reset_pos = sb.index("(dx12a-reset (pr-arena p))")
    assert reset_pos > clear_pos, "present-show-black must reset arena after clear-rtv"

    # present-dx12-dispatch-uav must reset arena on all exits and guard allocs
    du = extract_defun(text, "present-dx12-dispatch-uav")
    assert du.count("(dx12a-reset ar)") >= 4, (
        "present-dx12-dispatch-uav must reset arena on early exits and normal return"
    )
    for guard in ("(= rp 0)", "(= rs-desc 0)", "(= cso-desc 0)", "(= dst-loc 0)", "(= src-loc 0)"):
        assert guard in du, f"present-dx12-dispatch-uav missing alloc guard {guard}"


def test_dx12gfx_tex_format_info() -> None:
    text = GFX_LISP.read_text(encoding="utf-8")
    fn = extract_defun(text, "present-dx12gfx-tex-format-info")
    assert "(if (/= tdxf 0) tdxf host-dxf)" in fn, (
        "present-dx12gfx-tex-format-info must honor non-zero rtcache-host-fmt for non-depth RTs too"
    )
    assert "(and (/= tdxf 0) (dx12-depth-format-p tdxf))" not in fn, (
        "must not restrict tdxf override to depth formats only"
    )


def test_present_c_contracts() -> None:
    text = PRESENT_C.read_text(encoding="utf-8")

    # is_typeless_format helper must exist and exclude concrete BGRA8/RGBA8 UNORM formats
    itf = extract_c_func(text, "is_typeless_format")
    assert "DXGI_FORMAT_B8G8R8A8_UNORM:" not in itf
    assert "DXGI_FORMAT_R8G8B8A8_UNORM:" not in itf
    assert "DXGI_FORMAT_B8G8R8A8_TYPELESS:" in itf
    assert "DXGI_FORMAT_R8G8B8A8_TYPELESS:" in itf

    # host_dx12p_srv_make must fall back to t->fmt on non-depth concrete format mismatch
    srv = extract_c_func(text, "host_dx12p_srv_make")
    assert "!t->is_depth && format != 0 && fmt != t->fmt && !is_typeless_format(t->fmt)" in srv
    assert "fmt = t->fmt;" in srv

    # dx12p_image_create_ex must always pass &cv (fast-clear enabled)
    img = extract_c_func(text, "dx12p_image_create_ex")
    assert "CreateCommittedResource(P.dev, &hp, heap_flags, &rd, init_state, &cv," in img
    assert "cv.DepthStencil.Depth = clear_val ? clear_val->depth : 1.0f;" in img
    assert "cv.Color[3] = 1.0f;" in img

    # dx12_attach_info_queue must suppress only id=820/821 mismatching clear value warnings
    dx12_text = DX12_C.read_text(encoding="utf-8")
    aiq = extract_c_func(dx12_text, "dx12_attach_info_queue")
    assert "D3D12_MESSAGE_ID_CLEARRENDERTARGETVIEW_MISMATCHINGCLEARVALUE" in aiq
    assert "D3D12_MESSAGE_ID_CLEARDEPTHSTENCILVIEW_MISMATCHINGCLEARVALUE" in aiq
    assert "ID3D12InfoQueue_PushStorageFilter(g_info_queue, &filter);" in aiq


def test_present_c_syntax_check() -> None:
    cc = shutil.which("clang") or shutil.which("gcc")
    if not cc:
        return
    rt = ROOT / "tools" / "ctil" / "resolute"
    cmd = [
        cc,
        "-std=c99",
        "-O2",
        "-ffp-contract=off",
        "-Wall",
        "-Wextra",
        "-Werror",
        "-Wno-unused-variable",
        "-Wno-unused-label",
        "-Wno-unused-parameter",
        "-Wno-unused-function",
        "-Wno-unused-but-set-variable",
        f"-I{rt / 'common'}",
        f"-I{rt / 'win32'}",
        f"-I{rt / 'unix'}",
        f"-I{rt / 'dx12'}",
        "-fsyntax-only",
    ]
    for src in (DX12_C, PRESENT_C):
        res = subprocess.run(cmd + [str(src)], capture_output=True, text=True)
        assert res.returncode == 0, f"{cc} syntax check failed for {src.name}:\n{res.stderr}"


def test_d32fs8_depth_target_format() -> None:
    frame_text = FRAME_LISP.read_text(encoding="utf-8")
    ptf = extract_defun(frame_text, "present-target-format")
    assert '(= dxf (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))' in ptf, (
        "present-target-format must allow DXGI_FORMAT_D24_UNORM_S8_UINT"
    )
    assert '(= dxf (dx12-value "DXGI_FORMAT_D32_FLOAT_S8X24_UINT"))' in ptf, (
        "present-target-format must allow DXGI_FORMAT_D32_FLOAT_S8X24_UINT"
    )

    pssf = extract_defun(frame_text, "present-stencil-srv-format")
    assert 'DXGI_FORMAT_D24_UNORM_S8_UINT' in pssf and 'DXGI_FORMAT_X24_TYPELESS_G8_UINT' in pssf
    assert 'DXGI_FORMAT_D32_FLOAT_S8X24_UINT' in pssf and 'DXGI_FORMAT_X32_TYPELESS_G8X24_UINT' in pssf

    present_text = PRESENT_C.read_text(encoding="utf-8")
    dtf = extract_c_func(present_text, "depth_typeless_format")
    assert re.search(
        r"case\s+DXGI_FORMAT_D32_FLOAT_S8X24_UINT\s*:\s*return\s+DXGI_FORMAT_R32G8X24_TYPELESS\s*;",
        dtf,
    ), "depth_typeless_format must map D32_FLOAT_S8X24_UINT to R32G8X24_TYPELESS"

    srv_d = extract_c_func(present_text, "srv_format_for_depth")
    assert re.search(
        r"case\s+DXGI_FORMAT_D32_FLOAT_S8X24_UINT\s*:\s*return\s+DXGI_FORMAT_R32_FLOAT_X8X24_TYPELESS\s*;",
        srv_d,
    ), "srv_format_for_depth must map D32_FLOAT_S8X24_UINT to R32_FLOAT_X8X24_TYPELESS"

    iss = extract_c_func(present_text, "is_stencil_srv_format")
    assert "DXGI_FORMAT_X32_TYPELESS_G8X24_UINT" in iss


def main() -> int:
    test_dx12frame_arena_resets()
    print("ok test_dx12frame_arena_resets")
    test_dx12gfx_tex_format_info()
    print("ok test_dx12gfx_tex_format_info")
    test_present_c_contracts()
    print("ok test_present_c_contracts")
    test_d32fs8_depth_target_format()
    print("ok test_d32fs8_depth_target_format")
    test_present_c_syntax_check()
    print("ok test_present_c_syntax_check")
    return 0


if __name__ == "__main__":
    sys.exit(main())

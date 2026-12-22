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
GPUPRESENT_LISP = ROOT / "src" / "sys" / "nx" / "gpupresent.lisp"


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


def test_gpupresent_sweep_crash_guards() -> None:
    text = GPUPRESENT_LISP.read_text(encoding="utf-8")

    xl = extract_defun(text, "mx-dx12-translate")
    assert "(< pl pe)" in xl, "mx-dx12-translate must guard mxgfx-part-words against pl < pe underflow"
    assert "(mxgfx-part-words pe pl)" in xl

    tex = extract_defun(text, "mx-dx12-texture-at")
    assert "(not (gfx-tex-dims-valid-p w h d layers levels (if d3 1 0) (if is-cube 1 0) 16384 2048 2048 15))" in tex


def test_dx12p_texture_desc_valid_unit() -> None:
    import tempfile

    text = PRESENT_C.read_text(encoding="utf-8")
    fn = extract_c_func(text, "dx12p_texture_desc_valid")
    ht = extract_c_func(text, "host_dx12p_texture")
    assert "dx12p_texture_desc_valid(width, height, depth, layers, levels, is_3d, is_cube, is_depth, res_fmt)" in ht

    cc = shutil.which("clang") or shutil.which("gcc")
    if not cc:
        return
    harness = f"""
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
typedef uint32_t DXGI_FORMAT;
#define DXGI_FORMAT_UNKNOWN 0u
#define DXGI_FORMAT_R8G8B8A8_UNORM 28u

static int {fn}

static void check(int cond, const char *msg) {{
    if (!cond) {{
        fprintf(stderr, "FAIL: %s\\n", msg);
        exit(1);
    }}
}}

int main(void) {{
    /* Valid 2D, array, cube, 3D */
    check(dx12p_texture_desc_valid(1280, 720, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 1, "1280x720 2D");
    check(dx12p_texture_desc_valid(16384, 1, 1, 1, 15, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 1, "16384x1 15 mips");
    check(dx12p_texture_desc_valid(256, 256, 1, 6, 9, 0, 1, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 1, "256 cube");
    check(dx12p_texture_desc_valid(64, 64, 64, 1, 7, 1, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 1, "64^3 3D");
    check(dx12p_texture_desc_valid(2048, 2048, 2048, 1, 12, 1, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 1, "2048^3 3D");
    check(dx12p_texture_desc_valid(64, 64, 1, 2048, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 1, "2048 layers");
    check(dx12p_texture_desc_valid(64, 64, 0, 0, 0, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 1, "defaults for 0");

    /* Invalid: >16384 2D (exact id=597 sweep crash widths 30720 and 65280) */
    check(dx12p_texture_desc_valid(30720, 1, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "30720x1 rejected");
    check(dx12p_texture_desc_valid(65280, 1, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "65280x1 rejected");
    check(dx12p_texture_desc_valid(16385, 1, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "16385x1 rejected");
    check(dx12p_texture_desc_valid(1, 16385, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "1x16385 rejected");
    check(dx12p_texture_desc_valid(64, 64, 1, 2049, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "2049 layers rejected");

    /* Invalid: 3D limits, cube mismatch, mip overflow, depth+3D, zero dims, UNKNOWN */
    check(dx12p_texture_desc_valid(2049, 1, 1, 1, 1, 1, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "3D w=2049 rejected");
    check(dx12p_texture_desc_valid(1, 2049, 1, 1, 1, 1, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "3D h=2049 rejected");
    check(dx12p_texture_desc_valid(1, 1, 2049, 1, 1, 1, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "3D d=2049 rejected");
    check(dx12p_texture_desc_valid(64, 32, 1, 6, 1, 0, 1, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "non-square cube rejected");
    check(dx12p_texture_desc_valid(64, 64, 1, 5, 1, 0, 1, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "5-layer cube rejected");
    check(dx12p_texture_desc_valid(16, 16, 1, 1, 6, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "16x16 6 mips rejected");
    check(dx12p_texture_desc_valid(16384, 1, 1, 1, 16, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "16 mips rejected");
    check(dx12p_texture_desc_valid(64, 64, 4, 1, 1, 1, 0, 1, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "depth 3D rejected");
    check(dx12p_texture_desc_valid(0, 64, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "zero w rejected");
    check(dx12p_texture_desc_valid(64, 0, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_R8G8B8A8_UNORM) == 0, "zero h rejected");
    check(dx12p_texture_desc_valid(64, 64, 1, 1, 1, 0, 0, 0, DXGI_FORMAT_UNKNOWN) == 0, "UNKNOWN fmt rejected");
    return 0;
}}
"""
    with tempfile.TemporaryDirectory() as td:
        src = pathlib.Path(td) / "t.c"
        exe = pathlib.Path(td) / "t.exe"
        src.write_text(harness, encoding="utf-8")
        res = subprocess.run([cc, "-std=c99", "-O2", "-Wall", "-Wextra", "-Werror", str(src), "-o", str(exe)],
                             capture_output=True, text=True)
        assert res.returncode == 0, f"{cc} compile failed:\n{res.stderr}"
        run = subprocess.run([str(exe)], capture_output=True, text=True)
        assert run.returncode == 0, f"unit test failed:\n{run.stderr}"


def test_host_dx12p_wait_queue_drain() -> None:
    text = PRESENT_C.read_text(encoding="utf-8")
    hw = extract_c_func(text, "host_dx12p_wait")
    assert "ID3D12CommandQueue_Signal(P.queue, P.fence," in hw
    assert "++P.next_fence_val" in hw
    assert hw.index("ID3D12CommandQueue_Signal(P.queue, P.fence,") < hw.index("wait_fence_value(wait_val)")
    assert "!P.recording || s != P.slot" in hw
    assert hw.index("!P.recording || s != P.slot") < hw.index("drain_retire(s)")


def test_pso_lib_buf_and_rtv_dsv_live_guards() -> None:
    present_text = PRESENT_C.read_text(encoding="utf-8")
    dx12_text = DX12_C.read_text(encoding="utf-8")

    # pso_lib_buf must be retained when CreatePipelineLibrary succeeds and freed after Release
    assert "uint8_t *pso_lib_buf;" in present_text
    plo = extract_c_func(present_text, "pso_lib_open")
    assert "P.pso_lib_buf = NULL;" in plo
    assert "P.pso_lib_buf = buf;" in plo
    assert "buf = NULL;" in plo
    plc = extract_c_func(present_text, "pso_lib_close")
    assert "ID3D12PipelineLibrary_Release(P.pso_lib);" in plc
    assert "free(P.pso_lib_buf);" in plc
    assert plc.index("ID3D12PipelineLibrary_Release(P.pso_lib);") < plc.index("free(P.pso_lib_buf);")

    # host_dx12_cmd_om_set_render_targets must validate both RTV and DSV handles
    om = extract_c_func(dx12_text, "host_dx12_cmd_om_set_render_targets")
    assert "dx12p_rtv_handle_live" in om
    assert "dx12p_dsv_handle_live" in om


def main() -> int:
    test_dx12frame_arena_resets()
    print("ok test_dx12frame_arena_resets")
    test_dx12gfx_tex_format_info()
    print("ok test_dx12gfx_tex_format_info")
    test_present_c_contracts()
    print("ok test_present_c_contracts")
    test_d32fs8_depth_target_format()
    print("ok test_d32fs8_depth_target_format")
    test_gpupresent_sweep_crash_guards()
    print("ok test_gpupresent_sweep_crash_guards")
    test_dx12p_texture_desc_valid_unit()
    print("ok test_dx12p_texture_desc_valid_unit")
    test_host_dx12p_wait_queue_drain()
    print("ok test_host_dx12p_wait_queue_drain")
    test_pso_lib_buf_and_rtv_dsv_live_guards()
    print("ok test_pso_lib_buf_and_rtv_dsv_live_guards")
    test_present_c_syntax_check()
    print("ok test_present_c_syntax_check")
    return 0


if __name__ == "__main__":
    sys.exit(main())

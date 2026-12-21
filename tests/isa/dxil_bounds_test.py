#!/usr/bin/env python3
"""Static regression test for DXIL instruction buffer capacity and bounds-checked patching."""

from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
EMIT_LISP = ROOT / "src" / "isa" / "dxil" / "emit.lisp"
PKG_LISP = ROOT / "src" / "isa" / "dxil" / "package.lisp"
GRVDXIL_LISP = ROOT / "src" / "isel" / "grvdxil.lisp"
DX12HOSTS_LISP = ROOT / "src" / "present" / "dx12hosts.lisp"
DX12GFX_LISP = ROOT / "src" / "present" / "dx12gfx.lisp"
NX_GPUPRESENT_LISP = ROOT / "src" / "sys" / "nx" / "gpupresent.lisp"


def main() -> int:
    emit = EMIT_LISP.read_text(encoding="utf-8")
    pkg = PKG_LISP.read_text(encoding="utf-8")
    grvdxil = GRVDXIL_LISP.read_text(encoding="utf-8")
    dx12hosts = DX12HOSTS_LISP.read_text(encoding="utf-8")
    dx12gfx = DX12GFX_LISP.read_text(encoding="utf-8")
    nx_gpupresent = NX_GPUPRESENT_LISP.read_text(encoding="utf-8")

    # 1. +dxil-max-ins+ raised to 65536, +dxil-max-cst+ to 4096, +dxil-buf-cap+ to 262144 and backing arrays match.
    m = re.search(r"\(defconstant\s+\+dxil-max-ins\+\s+(\d+)\)", emit)
    assert m and int(m.group(1)) == 65536, f"expected +dxil-max-ins+ = 65536, got {m and m.group(1)}"
    for slot in ("ins-kind", "ins-op", "ins-ty", "ins-nargs", "ins-has-res", "ins-vid"):
        assert re.search(rf"\({slot}\s+\(make-array\s+65536\b", emit), f"{slot} not resized to 65536"
        assert re.search(rf"\(simple-array\s+\(unsigned-byte\s+\d+\)\s+\(65536\)\)", emit), f"{slot} type mismatch"
    assert re.search(r"\(ins-args\s+\(make-array\s+1179648\b", emit), "ins-args not resized to 1179648 (65536*18)"
    assert "(simple-array (unsigned-byte 32) (1179648))" in emit, "ins-args type mismatch"

    mc = re.search(r"\(defconstant\s+\+dxil-max-cst\+\s+(\d+)\)", emit)
    assert mc and int(mc.group(1)) == 4096, f"expected +dxil-max-cst+ = 4096, got {mc and mc.group(1)}"
    for slot in ("cst-kind", "cst-ty", "cst-val"):
        assert re.search(rf"\({slot}\s+\(make-array\s+4096\b", emit), f"{slot} not resized to 4096"
        assert re.search(rf"\(simple-array\s+\(unsigned-byte\s+\d+\)\s+\(4096\)\)", emit), f"{slot} type mismatch"

    mb = re.search(r"\(defconstant\s+\+dxil-buf-cap\+\s+(\d+)\)", emit)
    assert mb and int(mb.group(1)) == 262144, f"expected +dxil-buf-cap+ = 262144, got {mb and mb.group(1)}"
    for slot in ("bc", "out"):
        assert re.search(rf"\({slot}\s+\(make-array\s+262144\b", emit), f"{slot} not resized to 262144"
    assert "(simple-array (unsigned-byte 8) (262144))" in emit, "bc/out type mismatch"
    assert "(simple-array (unsigned-byte 8) (262144))" in dx12hosts, "host-dx12p-shader-make type mismatch"
    assert "(simple-array (unsigned-byte 8) (262144))" in dx12gfx, "present-dx12gfx-make-shader type mismatch"

    # 1b. +gd-slots+ raised to 16384 and *gd-slots* matches.
    ms = re.search(r"\(defconstant\s+\+gd-slots\+\s+(\d+)\b", grvdxil)
    assert ms and int(ms.group(1)) == 16384, f"expected +gd-slots+ = 16384, got {ms and ms.group(1)}"
    assert "(type (simple-array u32 (16384)) *gd-slots*)" in grvdxil, "*gd-slots* declaim mismatch"
    assert "(defvar *gd-slots* (make-array 16384 " in grvdxil, "*gd-slots* make-array mismatch"

    # 1c. NX DX12 translator uniform-range 65536 and 18 banks.
    assert ":backend :dxil :uniform-range 65536" in nx_gpupresent, "expected :uniform-range 65536 in nx gpupresent.lisp"
    assert ":banks 18" in nx_gpupresent, "expected :banks 18 in nx gpupresent.lisp"

    # 2. dxil-patch-arg defined with bounds checks and sets dxm-overflow on OOB, and exported.
    patch_m = re.search(r"\(defun dxil-patch-arg\b.*?\n\s*nil\)", emit, re.S)
    assert patch_m, "dxil-patch-arg not found in src/isa/dxil/emit.lisp"
    patch_body = patch_m.group(0)
    assert "< ins-idx +dxil-max-ins+" in patch_body, "missing ins-idx bounds check in dxil-patch-arg"
    assert "< arg-slot +dxil-arg-stride+" in patch_body, "missing arg-slot bounds check in dxil-patch-arg"
    assert "(setf (dxm-overflow m) 1)" in patch_body, "dxil-patch-arg must set dxm-overflow on OOB"
    assert "(type dxil-module m)" in patch_body, "dxil-patch-arg must declare (type dxil-module m)"
    assert "#:dxil-patch-arg" in pkg, "dxil-patch-arg not exported from src/isa/dxil/package.lisp"

    # 3. gd-patch-br delegates to dxil-patch-arg with no raw unchecked dxm-ins-args setf aref.
    br_m = re.search(r"\(defun gd-patch-br\b.*?\)\)\)", grvdxil, re.S)
    assert br_m, "gd-patch-br not found in src/isel/grvdxil.lisp"
    br_body = br_m.group(0)
    assert "dxil-patch-arg" in br_body, "gd-patch-br must call dxil-patch-arg"
    assert "dxm-ins-args" not in grvdxil, "raw dxm-ins-args reference still present in grvdxil.lisp"

    # 4. gd-finish / grvdxil-compile-stage checks dxm-overflow and returns 0 on overflow.
    fin_m = re.search(r"\(defun gd-finish\b.*?\n\s*n\)\)\)", grvdxil, re.S)
    assert fin_m and "dxm-overflow" in fin_m.group(0), "gd-finish must check dxm-overflow"
    cs_m = re.search(r"\(defun grvdxil-compile-stage\b.*?\n\s*n\)\)", grvdxil, re.S)
    assert cs_m and "(gd-finish)" in cs_m.group(0), "grvdxil-compile-stage must call gd-finish"

    print("OK: dxil_bounds_test passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())

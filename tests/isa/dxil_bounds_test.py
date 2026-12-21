#!/usr/bin/env python3
"""Static regression test for DXIL instruction buffer capacity and bounds-checked patching."""

from pathlib import Path
import re
import sys

ROOT = Path(__file__).resolve().parents[2]
EMIT_LISP = ROOT / "src" / "isa" / "dxil" / "emit.lisp"
PKG_LISP = ROOT / "src" / "isa" / "dxil" / "package.lisp"
GRVDXIL_LISP = ROOT / "src" / "isel" / "grvdxil.lisp"


def main() -> int:
    emit = EMIT_LISP.read_text(encoding="utf-8")
    pkg = PKG_LISP.read_text(encoding="utf-8")
    grvdxil = GRVDXIL_LISP.read_text(encoding="utf-8")

    # 1. +dxil-max-ins+ raised to 16384 and backing arrays match.
    m = re.search(r"\(defconstant\s+\+dxil-max-ins\+\s+(\d+)\)", emit)
    assert m and int(m.group(1)) == 16384, f"expected +dxil-max-ins+ = 16384, got {m and m.group(1)}"
    for slot in ("ins-kind", "ins-op", "ins-ty", "ins-nargs", "ins-has-res", "ins-vid"):
        assert re.search(rf"\({slot}\s+\(make-array\s+16384\b", emit), f"{slot} not resized to 16384"
        assert re.search(rf"\(simple-array\s+\(unsigned-byte\s+\d+\)\s+\(16384\)\)", emit), f"{slot} type mismatch"
    assert re.search(r"\(ins-args\s+\(make-array\s+294912\b", emit), "ins-args not resized to 294912 (16384*18)"
    assert "(simple-array (unsigned-byte 32) (294912))" in emit, "ins-args type mismatch"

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

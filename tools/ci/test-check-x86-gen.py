#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Self-test for tools/ci/check-x86-gen.py (test ci_check_x86_gen)."""

import os
import subprocess
import sys
import tempfile

sys.dont_write_bytecode = True
CHECK = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'check-x86-gen.py')
bad = []


def case(label, files, want_rc, want_text=()):
    with tempfile.TemporaryDirectory(prefix='x86gen-') as d:
        for rel, text in files.items():
            full = os.path.join(d, rel)
            os.makedirs(os.path.dirname(full), exist_ok=True)
            with open(full, 'w', encoding='utf-8', newline='\n') as f:
                f.write(text)
        p = subprocess.run([sys.executable, CHECK, d], capture_output=True, text=True)
        out = p.stdout + p.stderr
        if p.returncode != want_rc or any(w not in out for w in want_text):
            bad.append(f'{label}: exit {p.returncode} (want {want_rc}), output:\n{out}')


GOOD = '''(in-package :isa.x86)
(definsn x86 vpshufhw.ymm.ymm/m256.imm8 "0"
  (:operands (dest :reg vec 256 :w) (src1 :rm vec 256 :r :mem 256) (src2 :imm imm 8 :r))
  (:props :vlen 256)
  (setq dest (dpb (bit-field (ash src1 (- (* (wrap 2 src2) 16))) 192 16) (byte 16 192) dest)))
(definsn x86 cmova.r32.r/m32 "0"
  (:operands (dest :reg gpr 32 :rw) (src :rm gpr 32 :r :mem 32))
  (:props :opsize 32)
  (setq dest (dpb 0 (byte 32 32) dest)))
'''

BAD_207192 = '''(in-package :isa.x86)
(definsn x86 vpshufhw.ymm.ymm/m256.imm8 "0"
  (:operands (dest :reg vec 256 :w) (src1 :rm vec 256 :r :mem 256) (src2 :imm imm 8 :r))
  (:props :vlen 256)
  (setq dest (dpb (bit-field (ash src1 0) 192 16) (byte 1 207192) dest)))
'''

BAD_OP_WIDTH = '''(in-package :isa.x86)
(definsn x86 badvec.xmm.xmm "0"
  (:operands (dest :reg vec 128 :w) (src1 :rm vec 128 :r))
  (:props :vlen 128)
  (setq dest (dpb src1 (byte 16 128) dest)))
'''

BAD_BIT_AT = '''(in-package :isa.x86)
(definsn x86 badbit.xmm.xmm "0"
  (:operands (dest :reg vec 128 :w) (src1 :rm vec 128 :r))
  (:props :vlen 128)
  (setq dest (bit-at src1 600)))
'''

case('valid vpshufhw and cmov32', {'src/isa/x86/gen/avx.lisp': GOOD}, 0)
case('6-digit SDM typo (byte 1 207192)', {'src/isa/x86/gen/avx.lisp': BAD_207192}, 1,
     ['src/isa/x86/gen/avx.lisp:5: vpshufhw.ymm.ymm/m256.imm8: out-of-range byte position 207192'])
case('dpb exceeding operand width', {'src/isa/x86/gen/sse.lisp': BAD_OP_WIDTH}, 1,
     ['src/isa/x86/gen/sse.lisp:5: badvec.xmm.xmm: (dpb ... (byte 16 128) dest) exceeds dest width 128'])
case('bit-at >= 512', {'src/isa/x86/gen/sse.lisp': BAD_BIT_AT}, 1,
     ['src/isa/x86/gen/sse.lisp:5: badbit.xmm.xmm: out-of-range bit-at position 600'])

print('\n'.join(bad) if bad else 'OK')
sys.exit(1 if bad else 0)

;;;; wii_hle_batch12.lisp - Wii HLE batch 12: XFB uninitialized bottom-field guard and cpu-block-fits n=0 underflow guard.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(gc-reset)

;; 1. xfb-pixel must return black (#xFF) when interlaced bottom-field XFB base (BFBL) is 0,
;;    instead of reading OS globals/vectors at MEM1 0x00000000.
(gc-write16 #x0C002000 (logior (ash 240 4) 1)) ; VTR: ACV=240, EQU=1 -> even half-lines = 483 (odd)
(gc-write16 #x0C002002 1)                      ; DCR: ENB=1, NIN=0 (interlaced)
(gc-write32 #x0C002010 0)                      ; VBE: PRB=0, PSB=0
(gc-write16 #x0C002048 #x0204)                 ; HSW: WPL=2 (32 px), STD=4 (128 bytes)
(gc-write32 #x0C00201C #x00100000)             ; TFBL: top field at MEM1 0x00100000
(gc-write32 #x0C002024 #x00000000)             ; BFBL: bottom field uninitialized (0)
(mem-write 32 #x00000000 #xCAFEBABE)           ; sentinel at MEM1 0x00000000
(mem-write 32 #x00100000 #xEB80EB80)           ; white Y'CbCr pair at top field
(let ((il (if (vi-interlaced-p) 1 0))
      (p-top (xfb-pixel 0 0))
      (p-bot (xfb-pixel 0 1))
      (expected (isa.gx:xfb-rgb #xEB #x80 #x80)))
  (format t "xfb-field-guard: il ~D top-ok ~D bot ~8,'0X~%"
          il (if (= p-top expected) 1 0) p-bot))

;; 2. cpu-block-fits must not underflow u32 (- n 1) when n = 0.
(setq *now* 100 *next-event* 105 *cpi* 1 *insns* 0 *insn-limit* 0)
(let ((f0 (if (cpu-block-fits 0) 1 0))
      (f5 (if (cpu-block-fits 5) 1 0))
      (f6 (if (cpu-block-fits 6) 1 0)))
  (setq *insn-limit* 3)
  (let ((fl0 (if (cpu-block-fits 0) 1 0))
        (fl3 (if (cpu-block-fits 3) 1 0))
        (fl4 (if (cpu-block-fits 4) 1 0)))
    (format t "block-fits: n0 ~D n5 ~D n6 ~D lim ~D/~D/~D~%"
            f0 f5 f6 fl0 fl3 fl4)))

(format t "hle-batch12: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)

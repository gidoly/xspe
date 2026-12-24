;;;; package.lisp - the SYS.ZXSPEC package: ZX Spectrum 48K Z80, ULA, .sna loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.zxspec
  (:use :cl :core :lib :isa.z80)
  (:export
    #:*cpu* #:*cycles* #:*insns* #:*frames* #:*zx-stop* #:*frame-limit* #:*insn-limit*
    #:*scanline* #:*ula-border* #:*ula-ear* #:*rom-size* #:*sna-loaded*
    #:+ram+ #:+rom+
    #:zx-clock-usec #:zx-power-on #:zx-step #:zx-run
    #:zx-peek8 #:zx-key-row-set #:zx-kempston-set
    #:*audio-on* #:*audio-samples* #:*audio-nonzero*
    #:zx-load #:zx-load-sna-bytes #:zx-rom-load
    #:zx-size #:screen-pixel #:zx-frame-hash #:zx-show #:*hash-every*))

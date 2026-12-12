;;;; package.lisp - the SYS.PCE package: HuC6280, HuC6270 VDC, HuC6260 VCE and HuCard loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pce
  (:use :cl :core :lib :isa.m6502)
  (:export
    ;; CPU and clock (sched.lisp, loop.lisp)
    #:*cpu* #:*now* #:*cycles* #:*insns* #:*frames* #:*scanline* #:*frame-limit* #:*insn-limit* #:*pce-stop* #:*frame-done*
    #:+cpu-hz+ #:+screen-w+ #:+screen-h+
    #:pce-clock-usec #:pce-reset #:pce-power-on #:pce-step #:pce-run
    ;; memory & I/O (sched.lisp, bus.lisp)
    #:+rom-base+ #:+ram-base+ #:+bram-base+ #:+vram-base+ #:+screen+
    #:*rom-size* #:*irq-disable* #:*irq-status* #:*timer-counter* #:*timer-reload* #:*timer-enable*
    #:*joy-pad* #:*pce-unmapped*
    #:pce-read8 #:pce-write8 #:pce-peek8
    ;; VDC & VCE (vdc.lisp, present.lisp)
    #:*vdc-sr* #:*vdc-regs* #:*vce-pal* #:*vdc-dmas*
    #:vdc-read8 #:vdc-write8 #:vce-read8 #:vce-write8 #:vdc-render-line
    #:pce-size #:screen-pixel #:pce-frame-hash #:pce-show #:pce-frame #:*hash-every*
    ;; loader (loader.lisp)
    #:pce-load-bytes #:pce-load-file))

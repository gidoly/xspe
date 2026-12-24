;;;; sched.lisp - ZX Spectrum 48K PAL timing, guest memory layout and shared state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PAL 48K timing: Z80 at 3.500000 MHz, 224 T-states/scanline, 312 scanlines/frame
;;;; (69,888 T-states/frame, ~50.08 Hz). Visible picture: 320x240 (256x192 paper
;;;; centred at x=32..287, y=24..215, corresponding to scanlines 64..255).

(in-package :sys.zxspec)

(defconstant +cpu-hz+ 3500000)
(defconstant +cycles-per-line+ 224)
(defconstant +lines-per-frame+ 312)
(defconstant +first-vis-line+ 40)       ; scanlines 40..279 -> y = 0..239 (paper: 64..255 -> y=24..215)
(defconstant +screen-w+ 320)
(defconstant +screen-h+ 240)
(defconstant +border-x+ 32)
(defconstant +border-y+ 24)
(defconstant +int-pulse-tstates+ 32)

;; Guest flat-memory regions (well below stage-base 60000000h)
(defconstant +ram+    #x00000000)       ; 64 KiB unified space (4000h-FFFFh is 48 KiB RAM)
(defconstant +rom+    #x00010000)       ; 16 KiB System ROM (0000h-3FFFh)

(declaim (type z80 *cpu*))
(defvar *cpu* (make-z80))

(declaim (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*)
         (type u32 *rom-size* *img-size*)
         (type u16 *scanline* *line-cycles* *bin-entry*)
         (type u8 *zx-stop* *frame-done* *ula-border* *ula-ear* *ula-mic*
               *sna-loaded* *int-rem*))

(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)
(defparameter *rom-size* 0)
(defparameter *img-size* 0)
(defparameter *scanline* 0)
(defparameter *line-cycles* 0)
(defparameter *bin-entry* #x0000)
(defparameter *zx-stop* 0)
(defparameter *frame-done* 0)
(defparameter *ula-border* 7)
(defparameter *ula-ear* 0)
(defparameter *ula-mic* 0)
(defparameter *sna-loaded* 0)
(defparameter *int-rem* 0)

(defun zx-clock-usec ()
  "machine time in microseconds (3.500000 MHz Z80 clock)"
  (floor (* *cycles* 1000000) +cpu-hz+))

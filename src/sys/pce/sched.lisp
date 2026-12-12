;;;; sched.lisp - PC Engine 7.15909 MHz NTSC HuC6280 clock, memory layout and 262-line frame timing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pce)

(defconstant +cpu-hz+ 7159090)          ; 7.15909 MHz high-speed HuC6280 clock
(defconstant +lines-per-frame+ 262)     ; NTSC 262 scanlines (0..239 visible, 240..261 VBlank)
(defconstant +line-cycles+ 455)         ; ~119,210 cycles per 60 Hz frame
(defconstant +screen-w+ 256)
(defconstant +screen-h+ 240)

;; Disjoint flat guest memory backing windows
(defconstant +rom-base+   #x00000000)   ; up to 1 MiB HuCard ROM
(defconstant +rom-max+    #x00100000)
(defconstant +bram-base+  #x001EE000)   ; 8 KiB Backup RAM
(defconstant +ram-base+   #x001F0000)   ; 8 KiB Work RAM
(defconstant +vram-base+  #x00200000)   ; 64 KiB VDC VRAM (32768 x 16-bit LE words)
(defconstant +satb-base+  #x00220000)   ; 512 B VDC Sprite Attribute Table Buffer (256 words)
(defconstant +screen+     #x00240000)   ; 256x240 32-bit XRGB8888 output framebuffer
(defconstant +stage-base+ #x00400000)   ; HuCard loader staging buffer

(declaim (type m6502 *cpu*)
         (type u8 *pce-stop* *frame-done*)
         (type u32 *scanline* *line-cyc* *rom-size*)
         (type u64 *cycles* *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-m6502))
(defparameter *pce-stop* 0)             ; 0: running, 1: limit, 2: fault
(defparameter *frame-done* 0)           ; 1: a frame ended at VBlank; cleared by run-until-frame-end
(defparameter *scanline* 0)
(defparameter *line-cyc* 0)
(defparameter *rom-size* 0)
(defparameter *cycles* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun pce-clock-usec ()
  (floor (* *cycles* 1000000) +cpu-hz+))

;;;; sched.lisp - N-Gage 104 MHz ARM920T (ARMv4T) clock and flat memory layout.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ngage)

(defconstant +cpu-hz+ 104000000)        ; 104 MHz ARM920T
(defconstant +frame-cycles+ 1733333)    ; ~60 Hz LCD refresh
(defconstant +screen-w+ 176)
(defconstant +screen-h+ 208)
(defconstant +device-uid+ #x101F8C19)   ; S60 / N-Gage machine UID

;; Flat 32-bit guest memory windows
(defconstant +sdram-base+ #x00000000)   ; 16 MiB main SDRAM
(defconstant +sdram-size+ #x01000000)
(defconstant +vram-base+  #x04000000)   ; 1 MiB LCD framebuffer RAM
(defconstant +vram-size+  #x00100000)
(defconstant +thunk-base+ #x0F000000)   ; 64 KiB Symbian HLE thunk area
(defconstant +code-base+  #x10000000)   ; 16 MiB E32 code / XIP ROM window
(defconstant +code-size+  #x01000000)
(defconstant +stage-base+ #x20000000)   ; Loader staging buffer

(declaim (type arm *cpu*)
         (type u8 *ngage-stop* *frame-done*)
         (type u32 *cpi* *exit-code*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *cpu* (make-arm))
(defparameter *cpi* 1)
(defparameter *ngage-stop* 0)           ; 0: running, 1: limit, 2: guest exit, 3: fault
(defparameter *frame-done* 0)
(defparameter *exit-code* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)
(defparameter *insn-limit* 0)

(defun ngage-clock-usec ()
  (floor (* *now* 1000000) +cpu-hz+))

(defconstant ev-vsync 0)
(define-event-slots ev-count 1 run-event)

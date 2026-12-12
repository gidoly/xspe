;;;; sched.lisp - Espresso tri-core state, 1.243125 GHz clock, timebase and VSync/decrementer events.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wiiu)

(defconstant +cpu-hz+ 1243125000)       ; 248.625 MHz bus * 5
(defconstant +tb-ratio+ 20)             ; 62.15625 MHz timebase (bus / 4)
(defconstant +frame-cycles+ 20718750)   ; 60 Hz TV frame (1243125000 / 60)

;; Three Espresso cores (PIR 0, 1, 2); Cafe OS runs user main on Core 1 by default.
(declaim (type ppu *core0* *core1* *core2*)
         (type u8 *core-id* *wiiu-stop* *frame-done* *dec-pending*)
         (type u32 *cpi* *exit-code*)
         (type u64 *insns* *frames* *frame-limit* *insn-limit*))
(defvar *core0* (make-ppu))
(defvar *core1* (make-ppu))
(defvar *core2* (make-ppu))
(defparameter *core-id* 1)
(defparameter *cpi* 1)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *frame-limit* 0)          ; 0: unlimited
(defparameter *insn-limit* 0)           ; 0: unlimited
(defparameter *wiiu-stop* 0)            ; 0: running; 1: limit; 2: guest exit; 3: fault
(defparameter *frame-done* 0)           ; 1: a frame ended (vsync-event / cafe-present-flip)
(defparameter *exit-code* 0)
(defparameter *dec-pending* 0)

(defun cur-cpu ()
  "Return the currently active Espresso core struct."
  (case *core-id* (0 *core0*) (2 *core2*) (t *core1*)))

(defun wiiu-select-core (id)
  "Select active Espresso core 0, 1 or 2."
  (declare (type u8 id))
  (setq *core-id* (if (< id 3) id 1))
  nil)

(defun wiiu-clock-usec ()
  "Virtual elapsed microseconds from Espresso core cycles."
  (floor (* *now* 1000000) +cpu-hz+))

;;; ---- events --------------------------------------------------------------------------------

(defconstant ev-vsync 0)
(defconstant ev-dec 1)
(define-event-slots ev-count 2 run-event)

;; Machine timebase hook (redefines ISA.PPC:PPU-TIMEBASE)
(defun ppu-timebase ()
  (floor *now* +tb-ratio+))

;; Decrementer written hook (redefines ISA.PPC:PPU-DEC-WRITTEN)
(defun ppu-dec-written (cpu old new)
  (declare (type ppu cpu) (type u32 old new) (ignore cpu))
  (cond ((and (= (ldb (byte 1 31) old) 0) (= (ldb (byte 1 31) new) 1))
         (setq *dec-pending* 1)
         (sched-cancel ev-dec))
        ((= (ldb (byte 1 31) new) 1)
         (sched-cancel ev-dec))
        (t
         (let ((at (* (+ (ppu-timebase) new 1) +tb-ratio+)))
           (declare (type u64 at))
           (setf (aref *ev-at* ev-dec) at)
           (sched-recompute))))
  nil)

(defun dec-event ()
  (setq *dec-pending* 1)
  nil)

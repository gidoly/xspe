;;;; exec.lisp - the MME2 as a guest: the executor, an instruction's three words, a macro's start, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after the instruction. A macro starts at a word of the code
;;;; (LOAD_MME_START_ADDRESS_RAM gives words, as LOAD_MME_INSTRUCTION_RAM_
;;;; POINTER does: NVK's nvk_push_draw_state_init counts both in words,
;;;; [MESAMME]); instruction N of the macro is its words 3 N to 3 N + 2.
;;;; Their order is the generated one (gen/enc.lisp, DEFMME2WORDS: Mesa
;;;; stores the 96 bits' high word first). A step runs one instruction; the
;;;; instruction itself moves to the next one, loops and ends the macro
;;;; (insn.lisp). A call that runs past +MME2-STEPS+ instructions is cut off
;;;; (*MME2-CUT*, said once), as the Switch's unit's (src/isa/nvmme).

(in-package :isa.nvmme)

(define-executor mme2-execute nvmme)
(define-decoder mme2-decode nvmme)

(declaim (type (unsigned-byte 64) *mme2-cut* *mme2-past-params*) (type (unsigned-byte 32) *mme2-steps*))
(defparameter *mme2-cut* 0)             ; calls cut off at +MME2-STEPS+
(defparameter *mme2-steps* 0)           ; the current call's instructions
(defparameter *mme2-past-params* 0)     ; parameters taken past a call's last (the engine counts them)

(defun mme2-insn-at (base ip)
  "instruction IP of the macro whose first word is BASE: 96 bits from its three words"
  (declare (type (unsigned-byte 32) base) (type (unsigned-byte 16) ip))
  (let ((w (wrap 32 (+ base (* ip 3)))))
    (declare (type (unsigned-byte 32) w))
    (logior (mme2-fetch (wrap 32 (+ w (mme2-word-order 0))))
            (ash (mme2-fetch (wrap 32 (+ w (mme2-word-order 1)))) 32)
            (ash (mme2-fetch (wrap 32 (+ w (mme2-word-order 2)))) 64))))

(defun mme2-start (cpu base)
  "a macro call from code word BASE: the registers and the unit's state 0 (insn.lisp's header)"
  (declare (type mme2 cpu) (type (unsigned-byte 32) base))
  (dotimes (i 24) (setf (aref (mme2-r cpu) i) 0))
  (setf (mme2-carry cpu) 0 (mme2-load0 cpu) 0 (mme2-load1 cpu) 0 (mme2-res0 cpu) 0 (mme2-res1 cpu) 0
        (mme2-method cpu) 0 (mme2-incr cpu) 0 (mme2-base cpu) base (mme2-ip cpu) 0 (mme2-next cpu) 0
        (mme2-ending cpu) 0 (mme2-took cpu) 0 (mme2-running cpu) 1 (mme2-paused cpu) 0 (mme2-loop-count cpu) 0
        (mme2-loop-start cpu) 0 (mme2-loop-end cpu) 0 (mme2-steps cpu) 0)
  (setq *mme2-steps* 0)
  nil)

(defun mme2-step (cpu)
  "one instruction"
  (declare (type mme2 cpu))
  (with-isa (nvmme)
    (step-begin)
    (mme2-execute cpu (mme2-insn-at (mme2-base cpu) (mme2-ip cpu)))
    (step-end))
  nil)

(defun mme2-pause (cpu)
  "pause a running macro after the current step (UNVERIFIED)"
  (declare (type mme2 cpu))
  (setf (mme2-paused cpu) 1)
  nil)

(defun mme2-run (cpu)
  "the macro runs until it ends, pauses, or is cut off past +MME2-STEPS+ instructions"
  (declare (type mme2 cpu))
  (loop
    (when (or (= (mme2-running cpu) 0) (/= (mme2-paused cpu) 0)) (return))
    (let ((s (+ (mme2-steps cpu) 1)))
      (declare (type (unsigned-byte 32) s))
      (setf (mme2-steps cpu) s)
      (setq *mme2-steps* s)
      (when (> s +mme2-steps+)
        (setf (mme2-running cpu) 0)
        (setq *mme2-cut* (+ *mme2-cut* 1))
        (when (= *mme2-cut* 1)
          (say 0 "mme2: a macro ran " (udec +mme2-steps+) " instructions and is cut off"))
        (return)))
    (mme2-step cpu))
  nil)

(defun mme2-resume (cpu)
  "resume a paused macro from its saved state (UNVERIFIED)"
  (declare (type mme2 cpu))
  (setf (mme2-paused cpu) 0)
  (mme2-run cpu))

(defun mme2-counts-reset ()
  "the unit's counts as at power on"
  (setq *mme2-illegal* 0 *mme2-extended* 0 *mme2-past-dram* 0 *mme2-cut* 0 *mme2-past-params* 0)
  nil)

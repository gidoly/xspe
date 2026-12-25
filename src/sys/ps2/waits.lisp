;;;; waits.lisp - an EE program that only waits: one turn of its loop run and proved, the others of the slice counted.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program waits by reading a word of RAM that an interrupt's handler or the IOP will write, some through a list of
;;;; functions that each look at one: a round of several blocks that stores nothing. The proof is core/waitturn.lisp's: a
;;;; turn is run, and when it comes back to its pc with every register as it was, the next turns are the same as long as
;;;; nobody else writes what it read.
;;;;
;;;; Who else writes: the IOP, the events (a vertical blank, a timer, an alarm), the SIF's answers and the interrupts'
;;;; handlers. All of them run between two slices of the EE (run.lisp, RUN-BETWEEN-SLICES) and none inside one: a DMA is done
;;;; where the EE's store starts it, and a turn holds no store. While the IOP is HLE-only or quietly idle before its next
;;;; event (*ICNT-NEXT*), nothing can write RAM before the next EE or IOP event, so a proved wait counts all the way to that
;;;; event in one turn instead of re-proving every +SLICE+ instructions; while an LLE IOP is actively running, the budget
;;;; stays at +SLICE+ so the IOP catches up at the same moments.
;;;;
;;;; A read of a device ends the proof (mem.lisp, EE-IO-READ and EE-GS-READ): of none of its registers is it told here
;;;; that it stands still. No block says that it may wait: the run loop looks once a slice, at the pc where it begins
;;;; (WAIT-PLACE-WORTH-P), and only when the slice before ran to its end: a slice that a kernel's call ended was no such
;;;; loop's, and a program may make one every few instructions. So one that does not wait pays a few compares a slice.

(in-package :sys.ps2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ee-expanded (body) (isa.mips::mips-expand-own body 'isa.mips::r5900)))

;; a 128-bit register is compared as its two halves; an instruction may name it whole (gprq)
(define-wait-insns ee-waits-p isa.mips::r5900 :files (gpr gprhi gprq hi lo hi1 lo1 sa) :decode isa.mips::r5900-decode
  :expand ee-expanded)

(defun ee-wait-word (cpu)
  "the word at the pc when it is RAM's; FFFFFFFFh, a store, for another place"
  (declare (type mips cpu))
  (let ((f (ee-flat (mips-pc cpu))))
    (declare (type (unsigned-byte 32) f))
    (if (< f +ram-size+) (ram-read32 (logand f #x1FFFFFC)) #xFFFFFFFF)))

;; NNPC is the branch's while its slot is due, and else what an earlier instruction left there, which nothing reads
(define-wait-turn ee-wait-turn (cpu mips) isa.mips::r5900 :files (gpr gprhi hi lo hi1 lo1 sa)
  :slots ((mips-npc cpu) (mips-bd cpu) (mips-jmp cpu) (if (= (logior (mips-bd cpu) (mips-jmp cpu)) 0) 0 (mips-nnpc cpu)))
  :pc (mips-pc cpu) :fetch (ee-wait-word cpu) :insns ee-waits-p :step (isa.mips::r5900-step cpu) :stop (/= (mips-exc cpu) 0))

(declaim (type (unsigned-byte 8) *idle-skip* *ee-waits* *ee-whole*) (type (unsigned-byte 64) *idle-skips* *idle-insns*))
(defparameter *idle-skip* 1 "1: a waiting loop's turns up to the slice's end are counted at once (--no-idle-skip: 0)")
(defparameter *ee-waits* 0 "1: the last slice was one of a loop that only waits")
(defparameter *ee-whole* 0 "1: the last slice ran to its end, no call or exception in it (run.lisp, PS2-RUN)")
(defparameter *idle-skips* 0 "slices in which turns were counted")
(defparameter *idle-insns* 0 "the instructions counted without running")
;; how a loop is run, not what the machine is: in no save state
(define-run-variables *idle-skip* *ee-waits* *ee-whole* *idle-skips* *idle-insns*)

(defun ee-wait (cpu n)
  "at the start of a slice of N instructions: a turn of the loop at the pc and those that it proves the same -> the instructions
   run or counted, 0 for none"
  (declare (type mips cpu) (type (unsigned-byte 32) n))
  (let ((pc (mips-pc cpu)) (ran 0))
    (declare (type (unsigned-byte 32) pc ran))
    ;; a VU0 program that waits runs at the next fetch (mem.lisp)
    (when (and (= *idle-skip* 1) (>= n 256) (not (logbitp 0 (aref (mips-cop2c cpu) 29)))
               (or (= *ee-waits* 1) (wait-place-worth-p pc)))
      (setq ran (ee-wait-turn cpu n))
      (wait-place-ended pc)
      (setq *ee-waits* (if (> *wait-counted* 0) 1 0))
      (when (= *ee-waits* 1)
        (setq *idle-skips* (wrap 64 (+ *idle-skips* 1)) *idle-insns* (wrap 64 (+ *idle-insns* *wait-counted*)))
        (setf (mips-retired cpu) (wrap 64 (+ (mips-retired cpu) *wait-counted*)))))
    ran))

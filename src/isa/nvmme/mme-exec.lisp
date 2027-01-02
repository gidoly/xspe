;;;; exec.lisp - the MME as a guest: the executor, the step with its delay slots and exit, a macro's run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/mme.c (step, mme_go,
;;;; mme_interpret; [SCARLETNX]), which is ported from Eden
;;;; (src/video_core/macro.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2020 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; Loaded after every file with instructions. A step fetches the word at
;;;; pc, runs it, and moves the pc chain (src/core/flow.lisp: a taken branch
;;;; that is not annulled has a delay slot). The exit:
;;;;
;;;;   * an instruction with bit 7 ends the macro after its delay slot (the
;;;;     next instruction), unless it is itself in a branch's delay slot, or
;;;;     it is a branch that is taken; a branch that is not taken honours it,
;;;;     as Ryujinx's interpreter does (ScarletNX's note)
;;;;   * the exit's delay slot ends the macro, unless it is a taken branch
;;;;     with a delay slot: then that branch's own slot runs first
;;;;
;;;; A word that is no instruction is counted (*MME-ILLEGAL*, said once) and
;;;; the macro goes on, as in ScarletNX. A call that runs past +MME-STEPS+
;;;; instructions is cut off (*MME-CUT*, said once).

(in-package :isa.nvmme)

(defun mme-illegal (cpu insn)
  (declare (type mme cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (nvmme) (raise :illegal)))

(define-executor mme-execute nvmme :illegal mme-illegal)
(define-decoder mme-decode nvmme)
;; the same semantics by the decoder's index, which the decode cache keeps (mme-decode-cached)
(define-index-executor mme-exec-index nvmme :illegal mme-illegal)

(declaim (type (unsigned-byte 64) *mme-illegal* *mme-cut*) (type (unsigned-byte 32) *mme-steps*))
(defparameter *mme-illegal* 0)          ; words that are no instruction
(defparameter *mme-cut* 0)              ; calls cut off at +MME-STEPS+
(defparameter *mme-steps* 0)            ; the current call's instructions

(defun mme-start (cpu pc first)
  "a macro call from code word PC, its first parameter FIRST in r1 (ScarletNX's mme_interpret)"
  (declare (type mme cpu) (type (unsigned-byte 32) pc first))
  (dotimes (i 8) (setf (aref (mme-r cpu) i) 0))
  (setf (aref (mme-r cpu) 1) first
        (mme-flags cpu) 0 (mme-maddr cpu) 0 (mme-pc cpu) pc (mme-npc cpu) (wrap 32 (1+ pc)) (mme-nnpc cpu) 0
        (mme-slot cpu) 0 (mme-took cpu) 0 (mme-exiting cpu) 0 (mme-running cpu) 1 (mme-paused cpu) 0 (mme-exc cpu) 0)
  (setq *mme-steps* 0)
  nil)

(defun mme-dc-invalidate-slot (cpu pc)
  "drop the cached decode entry for code word PC"
  (declare (type mme cpu) (type (unsigned-byte 32) pc))
  (setf (aref (mme-dc-ent cpu) (logand pc +mme-dc-mask+)) 0)
  nil)

(defun mme-dc-invalidate (cpu)
  "drop every cached decode entry in CPU"
  (declare (type mme cpu))
  (dotimes (i +mme-dc-size+)
    (setf (aref (mme-dc-ent cpu) i) 0))
  nil)

(defun mme-decode-cached (cpu pc word)
  "the decoder's index for WORD at PC, kept by the word at the cache slot: a changed or dropped slot decodes again"
  (declare (type mme cpu) (type (unsigned-byte 32) pc word))
  (let ((k (logand pc +mme-dc-mask+)))
    (declare (type (unsigned-byte 32) k))
    (let ((ent (aref (mme-dc-ent cpu) k)))
      (declare (type (unsigned-byte 32) ent))
      (if (and (logbitp 16 ent) (= (aref (mme-dc-word cpu) k) word))
          (- (logand ent #xFFFF) 1)
          (let ((i (mme-decode word)))
            (declare (type (signed-byte 32) i))
            (setf (aref (mme-dc-word cpu) k) word
                  (aref (mme-dc-ent cpu) k) (wrap 32 (logior #x10000 (+ i 1)))
                  (mme-dc-misses cpu) (wrap 64 (+ (mme-dc-misses cpu) 1)))
            i)))))

(defun mme-step (cpu)
  "one instruction, with the exit's rules (the header)"
  (declare (type mme cpu))
  (let* ((pc0 (mme-pc cpu))
         (insn (mme-fetch pc0))
         (idx (mme-decode-cached cpu pc0 insn))
         (in-slot (mme-slot cpu))
         (ends (mme-exiting cpu)))
    (declare (type (unsigned-byte 32) pc0 insn) (type (signed-byte 32) idx)
             (type (unsigned-byte 8) in-slot ends))
    (setf (mme-exiting cpu) 0 (mme-took cpu) 0)
    (with-isa (nvmme)
      (step-begin)
      (mme-exec-index cpu idx insn)
      (when (/= (mme-exc cpu) 0)
        (setf (mme-exc cpu) 0)
        (setq *mme-illegal* (+ *mme-illegal* 1))
        (when (= *mme-illegal* 1)
          (say 0 "mme: the word 0x" (hex insn 8) " at 0x" (hex (mme-pc cpu) 4)
               " is no instruction: it is skipped, and the macro goes on")))
      (cond ((= ends 1)
             (if (= (mme-slot cpu) 1) (setf (mme-exiting cpu) 1) (setf (mme-running cpu) 0)))
            ((and (logbitp 7 insn) (= in-slot 0) (= (mme-took cpu) 0))
             (setf (mme-exiting cpu) 1)))
      (step-end)))
  nil)

(defun mme-pause (cpu)
  "pause a running macro after the current step (UNVERIFIED, ScarletNX ch->park)"
  (declare (type mme cpu))
  (setf (mme-paused cpu) 1)
  nil)

(defun mme-run (cpu)
  "the macro runs until it ends, pauses, or is cut off past +MME-STEPS+ instructions"
  (declare (type mme cpu))
  (loop
    (when (or (= (mme-running cpu) 0) (/= (mme-paused cpu) 0)) (return))
    (setq *mme-steps* (+ *mme-steps* 1))
    (when (> *mme-steps* +mme-steps+)
      (setf (mme-running cpu) 0)
      (setq *mme-cut* (+ *mme-cut* 1))
      (when (= *mme-cut* 1)
        (say 0 "mme: a macro ran " (udec +mme-steps+) " instructions and is cut off"))
      (return))
    (mme-step cpu))
  nil)

(defun mme-resume (cpu)
  "resume a paused macro from its saved state (UNVERIFIED, ScarletNX mme_resume)"
  (declare (type mme cpu))
  (setf (mme-paused cpu) 0)
  (mme-run cpu))

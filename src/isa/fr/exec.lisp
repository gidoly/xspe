;;;; src/isa/fr/exec.lisp - Fujitsu FR decoder, executor, delayed-slot step, run, start, reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

(defun fr-illegal (cpu insn)
  (declare (type fr cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (with-isa (fr)
    (raise :illegal))
  (setf (fr-stop cpu) 2)
  0)

(define-decoder fr-decode fr)
(define-executor fr-execute fr :illegal fr-illegal)

(defun fr-step (cpu)
  "Execute one Fujitsu FR instruction (handling 16-bit delay slot when DS-ACTIVE=1)."
  (declare (type fr cpu))
  (if (or (/= (fr-stop cpu) 0) (/= (fr-exc cpu) +exc-none+))
      0
      (let* ((pc0 (fr-pc cpu))
             (pending-ds (fr-ds-active cpu))
             (pending-target (fr-ds-target cpu))
             (insn (with-isa (fr) (mem 16 pc0))))
        (declare (type (unsigned-byte 32) pc0 pending-target)
                 (type (unsigned-byte 8) pending-ds)
                 (type (unsigned-byte 16) insn))
        (setf (fr-ds-active cpu) 0
              (fr-npc cpu) (wrap 32 (+ pc0 2)))
        (fr-execute cpu insn)
        (if (/= (fr-exc cpu) +exc-none+)
            (setf (fr-stop cpu) 2)
            (setf (fr-pc cpu)
                  (if (= pending-ds 1)
                      (logand pending-target #xFFFFFFFE)
                      (logand (fr-npc cpu) #xFFFFFFFE))))
        0)))

(defun fr-run (cpu max-steps)
  "Run up to MAX-STEPS on CPU while stop=0 and exc=0, returning steps executed."
  (declare (type fr cpu) (type (unsigned-byte 64) max-steps))
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (loop while (and (< n max-steps)
                     (= (fr-stop cpu) 0)
                     (= (fr-exc cpu) +exc-none+))
          do (fr-step cpu) (setq n (+ n 1)))
    n))

(defun fr-reset (cpu &optional (pc 0))
  "Reset all FR architectural registers to hardware defaults and start at PC."
  (declare (type fr cpu) (type (unsigned-byte 32) pc))
  (dotimes (i 16) (setf (aref (fr-r cpu) i) 0))
  (setf (fr-ps cpu) #x000F0000
        (fr-tbr cpu) #x000FFC00
        (fr-rp cpu) 0
        (fr-ssp cpu) 0
        (fr-usp cpu) 0
        (fr-mdh cpu) 0
        (fr-mdl cpu) 0
        (fr-ds-active cpu) 0
        (fr-ds-target cpu) 0
        (fr-exc cpu) +exc-none+
        (fr-stop cpu) 0
        (fr-pc cpu) (logand pc #xFFFFFFFE)
        (fr-npc cpu) (logand pc #xFFFFFFFE))
  0)

(defun fr-start (cpu &optional (pc 0))
  (declare (type fr cpu) (type (unsigned-byte 32) pc))
  (fr-reset cpu pc))

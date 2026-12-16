;;;; src/isa/i4004/exec.lisp - Intel 4004 decoder, executor, step, run, reset, and start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

(defun i4004-illegal (cpu insn)
  (declare (type i4004 cpu) (type (unsigned-byte 8) insn) (ignore insn))
  (with-isa (i4004)
    (raise :illegal))
  (setf (i4004-stop cpu) 2)
  0)

(define-decoder i4004-decode i4004)
(define-executor i4004-execute i4004 :illegal i4004-illegal)

(defun i4004-step (cpu)
  "Execute one Intel 4004 instruction at PC."
  (declare (type i4004 cpu))
  (if (or (/= (i4004-stop cpu) 0) (/= (i4004-exc cpu) +exc-none+))
      0
      (let* ((pc0 (logand (i4004-pc cpu) #xFFF))
             (op (with-isa (i4004) (mem 8 pc0))))
        (declare (type (unsigned-byte 16) pc0)
                 (type (unsigned-byte 8) op))
        (setf (i4004-cycles cpu) (+ (i4004-cycles cpu) 1))
        (setf (i4004-npc cpu) (logand (+ pc0 1) #xFFF))
        (i4004-execute cpu op)
        (if (/= (i4004-exc cpu) +exc-none+)
            (setf (i4004-stop cpu) 2)
            (setf (i4004-pc cpu) (logand (i4004-npc cpu) #xFFF)))
        0)))

(defun i4004-run (cpu halt-pc max-steps)
  "Run CPU until PC = HALT-PC, exception/stop, or MAX-STEPS reached; return steps executed."
  (declare (type i4004 cpu)
           (type (unsigned-byte 16) halt-pc)
           (type (unsigned-byte 64) max-steps))
  (let ((n 0)
        (target (logand halt-pc #xFFF)))
    (declare (type (unsigned-byte 64) n)
             (type (unsigned-byte 16) target))
    (loop while (and (< n max-steps)
                     (= (i4004-stop cpu) 0)
                     (= (i4004-exc cpu) +exc-none+)
                     (/= (logand (i4004-pc cpu) #xFFF) target))
          do (i4004-step cpu) (setq n (+ n 1)))
    n))

(defun i4004-reset (cpu &optional (pc 0))
  "Reset all Intel 4004 architectural registers, stack, and MCS-4 RAM/ports."
  (declare (type i4004 cpu) (type (unsigned-byte 16) pc))
  (setf (i4004-a cpu) 0
        (i4004-cy cpu) 0
        (i4004-pc cpu) (logand pc #xFFF)
        (i4004-npc cpu) (logand pc #xFFF)
        (i4004-sp cpu) 0
        (i4004-src cpu) 0
        (i4004-bank cpu) 0
        (i4004-test-pin cpu) 1
        (i4004-wpm-hi cpu) 0
        (i4004-wpm-latch cpu) 0
        (i4004-cycles cpu) 0
        (i4004-exc cpu) +exc-none+
        (i4004-stop cpu) 0)
  (dotimes (i 16)
    (setf (aref (i4004-r cpu) i) 0)
    (setf (aref (i4004-rom-port cpu) i) 0))
  (dotimes (i 3) (setf (aref (i4004-stack cpu) i) 0))
  (dotimes (i 2048) (setf (aref (i4004-ram-main cpu) i) 0))
  (dotimes (i 512) (setf (aref (i4004-ram-stat cpu) i) 0))
  (dotimes (i 32) (setf (aref (i4004-ram-out cpu) i) 0))
  0)

(defun i4004-start (cpu &optional (pc 0))
  (declare (type i4004 cpu) (type (unsigned-byte 16) pc))
  (i4004-reset cpu pc))

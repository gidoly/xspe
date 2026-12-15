;;;; exec.lisp - Stormy16 guest executor, decoder, fetch, length, step, run, start and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stormy16)

(defun stormy16-illegal (cpu insn)
  (declare (type stormy16 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (stormy16)
    (block st-sem (raise :illegal) 0)))

(define-executor stormy16-execute stormy16 :illegal stormy16-illegal)
(define-decoder stormy16-decode stormy16)

(defun stormy16-fetch (cpu addr)
  "Read two little-endian 16-bit halfwords at ADDR as (w0 << 16) | w1."
  (declare (type stormy16 cpu) (type (unsigned-byte 32) addr))
  (with-isa (stormy16)
    (let* ((a (wrap 24 addr))
           (b0 (mem 8 a))
           (b1 (mem 8 (wrap 24 (+ a 1))))
           (b2 (mem 8 (wrap 24 (+ a 2))))
           (b3 (mem 8 (wrap 24 (+ a 3))))
           (w0 (logior (ash b1 8) b0))
           (w1 (logior (ash b3 8) b2)))
      (logior (ash w0 16) w1))))

(defun stormy16-insn-length (w)
  "Return instruction length in bytes (2 or 4) for normalized 32-bit fetch word W."
  (declare (type (unsigned-byte 32) w))
  (let ((op1 (ldb (byte 4 28) w))
        (op2 (ldb (byte 4 24) w))
        (op3 (ldb (byte 4 20) w))
        (op4m (ldb (byte 1 19) w)))
    (cond
      ((= op1 0) (if (or (and (>= op2 1) (<= op2 7)) (= op2 13)) 4 2))
      ((= op1 2) (if (= (logand op2 1) 0) 4 2))
      ((= op1 3) (if (or (= op2 1) (and (= op2 0) (= op3 14))) 4 2))
      ((= op1 6) (if (= op4m 1) 4 2))
      ((= op1 7) (if (or (>= op2 8) (= op4m 1)) 4 2))
      ((= op1 12) 4)
      (t 2))))

(defun stormy16-step (cpu)
  "Execute one Stormy16 instruction on CPU."
  (declare (type stormy16 cpu))
  (if (/= (stormy16-stop cpu) 0)
      0
      (with-isa (stormy16)
        (let* ((w (stormy16-fetch cpu (insn-pc)))
               (len (stormy16-insn-length w)))
          (step-begin len)
          (stormy16-execute cpu w)
          (if (= (stormy16-exc cpu) 0)
              (step-end)
              (setf (stormy16-stop cpu) 2)))
        0)))

(defun stormy16-run (cpu n)
  "Execute up to N Stormy16 instructions on CPU, returning steps taken."
  (declare (type stormy16 cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (stormy16-stop cpu) 0))
          do (stormy16-step cpu) (setq k (+ k 1)))
    k))

(defun stormy16-start (cpu pc sp)
  "Clear Stormy16 CPU state and start at byte PC with stack pointer SP."
  (declare (type stormy16 cpu) (type (unsigned-byte 32) pc sp))
  (setf (stormy16-exc cpu) 0
        (stormy16-faddr cpu) 0
        (stormy16-stop cpu) 0)
  (dotimes (i 16)
    (setf (aref (stormy16-gr cpu) i) 0))
  (setf (aref (stormy16-gr cpu) 15) (logand sp #xFFFF)
        (stormy16-pc cpu) (logand pc #xFFFFFF)
        (stormy16-npc cpu) (logand pc #xFFFFFF))
  0)

(defun stormy16-reset (cpu)
  "Reset Stormy16 CPU state at PC = 0 and SP = 0."
  (declare (type stormy16 cpu))
  (stormy16-start cpu 0 0))

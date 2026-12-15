;;;; exec.lisp - Xstormy16 guest executor, decoder, fetch, length, step, run, start and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.xstormy16)

(defun xstormy16-illegal (cpu insn)
  (declare (type xstormy16 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (xstormy16)
    (block st-sem (raise :illegal) 0)))

(define-executor xstormy16-execute xstormy16 :illegal xstormy16-illegal)
(define-decoder xstormy16-decode xstormy16)

(defun xstormy16-fetch (cpu addr)
  "Read two little-endian 16-bit halfwords at ADDR as (w0 << 16) | w1."
  (declare (type xstormy16 cpu) (type (unsigned-byte 32) addr))
  (with-isa (xstormy16)
    (let* ((a (wrap 24 addr))
           (b0 (mem 8 a))
           (b1 (mem 8 (wrap 24 (+ a 1))))
           (b2 (mem 8 (wrap 24 (+ a 2))))
           (b3 (mem 8 (wrap 24 (+ a 3))))
           (w0 (logior (ash b1 8) b0))
           (w1 (logior (ash b3 8) b2)))
      (logior (ash w0 16) w1))))

(defun xstormy16-insn-length (w)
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

(defun xstormy16-step (cpu)
  "Execute one Xstormy16 instruction on CPU."
  (declare (type xstormy16 cpu))
  (if (/= (xstormy16-stop cpu) 0)
      0
      (with-isa (xstormy16)
        (let* ((w (xstormy16-fetch cpu (insn-pc)))
               (len (xstormy16-insn-length w)))
          (step-begin len)
          (xstormy16-execute cpu w)
          (if (= (xstormy16-exc cpu) 0)
              (step-end)
              (setf (xstormy16-stop cpu) 2)))
        0)))

(defun xstormy16-run (cpu n)
  "Execute up to N Xstormy16 instructions on CPU, returning steps taken."
  (declare (type xstormy16 cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (xstormy16-stop cpu) 0))
          do (xstormy16-step cpu) (setq k (+ k 1)))
    k))

(defun xstormy16-start (cpu pc sp)
  "Clear Xstormy16 CPU state and start at byte PC with stack pointer SP."
  (declare (type xstormy16 cpu) (type (unsigned-byte 32) pc sp))
  (setf (xstormy16-exc cpu) 0
        (xstormy16-faddr cpu) 0
        (xstormy16-stop cpu) 0)
  (dotimes (i 16)
    (setf (aref (xstormy16-gr cpu) i) 0))
  (setf (aref (xstormy16-gr cpu) 15) (logand sp #xFFFF)
        (xstormy16-pc cpu) (logand pc #xFFFFFF)
        (xstormy16-npc cpu) (logand pc #xFFFFFF))
  0)

(defun xstormy16-reset (cpu)
  "Reset Xstormy16 CPU state at PC = 0 and SP = 0."
  (declare (type xstormy16 cpu))
  (xstormy16-start cpu 0 0))

;;;; exec.lisp - FTDI FT32 guest executor, decoder, fetch, step, run, start, and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

(defun ft32-illegal (cpu insn)
  (declare (type ft32 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (ft32)
    (block ft32-sem (raise :illegal) 0)))

(define-executor ft32-execute ft32 :illegal ft32-illegal)
(define-decoder ft32-decode ft32)

(defun ft32-fetch (addr)
  "Fetch 32-bit little-endian FT32 instruction word at aligned byte address ADDR."
  (declare (type (unsigned-byte 32) addr))
  (ft32-load 32 (logand addr #xFFFFFFFC)))

(defun ft32-step (cpu)
  "Execute one 32-bit FT32 instruction."
  (declare (type ft32 cpu))
  (if (/= (ft32-stop cpu) 0)
      0
      (with-isa (ft32)
        (let* ((pc0 (logand (insn-pc) #xFFFFFFFC))
               (word (ft32-load 32 pc0)))
          (declare (type (unsigned-byte 32) pc0 word))
          (step-begin 4)
          (ft32-execute cpu word)
          (if (/= (ft32-exc cpu) 0)
              (setf (ft32-stop cpu) 2)
              (step-end))
          0))))

(defun ft32-run (cpu n)
  "Run up to N steps on CPU until stopped or exception raised, returning steps executed."
  (declare (type ft32 cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (ft32-stop cpu) 0) (= (ft32-exc cpu) 0))
          do (ft32-step cpu) (setq k (+ k 1)))
    k))

(defun ft32-start (cpu &optional (pc 0))
  "Clear CPU state and start execution at 4-byte aligned byte address PC."
  (declare (type ft32 cpu) (type (unsigned-byte 32) pc))
  (let ((a (logand pc #xFFFFFFFC)))
    (dotimes (i 32) (setf (aref (ft32-r cpu) i) 0))
    (setf (ft32-pc cpu) a
          (ft32-npc cpu) a
          (ft32-exc cpu) 0
          (ft32-stop cpu) 0)
    0))

(defun ft32-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type ft32 cpu))
  (ft32-start cpu 0))

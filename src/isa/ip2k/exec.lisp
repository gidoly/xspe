;;;; exec.lisp - Ubicom IP2K guest executor, decoder, fetch, step, run, start and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(defun ip2k-illegal (cpu insn)
  (declare (type ip2k cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (with-isa (ip2k)
    (block ip2k-sem (raise :illegal) 0)))

(define-executor ip2k-execute ip2k :illegal ip2k-illegal)
(define-decoder ip2k-decode ip2k)

(defun ip2k-fetch (cpu addr)
  "Fetch 16-bit big-endian instruction word at word address ADDR (byte (* 2 addr))."
  (declare (type ip2k cpu) (type (unsigned-byte 16) addr) (ignore cpu))
  (with-isa (ip2k)
    (mem 16 (ash addr 1))))

(defun ip2k-step (cpu)
  "Execute one IP2K instruction word with skip latch."
  (declare (type ip2k cpu))
  (if (/= (ip2k-stop cpu) 0)
      0
      (let* ((pc0 (ip2k-pc cpu))
             (next-pc (logand (+ pc0 1) #xFFFF)))
        (if (/= (ip2k-skip cpu) 0)
            (setf (ip2k-skip cpu) 0
                  (ip2k-pc cpu) next-pc
                  (ip2k-npc cpu) next-pc)
            (let ((insn (ip2k-fetch cpu pc0)))
              (setf (ip2k-npc cpu) next-pc)
              (ip2k-execute cpu insn)
              (if (= (ip2k-exc cpu) 0)
                  (setf (ip2k-pc cpu) (ip2k-npc cpu))
                  (setf (ip2k-stop cpu) 2))))
        0)))

(defun ip2k-run (cpu n)
  "Run up to N steps on CPU, returning steps taken."
  (declare (type ip2k cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (ip2k-stop cpu) 0))
          do (ip2k-step cpu) (setq k (+ k 1)))
    k))

(defun ip2k-start (cpu &optional (pc 0))
  "Clear CPU state and start execution at word address PC."
  (declare (type ip2k cpu) (type (unsigned-byte 16) pc))
  (setf (ip2k-w cpu) 0
        (ip2k-status cpu) 0
        (ip2k-sp-hw cpu) 0
        (ip2k-skip cpu) 0
        (ip2k-exc cpu) 0
        (ip2k-stop cpu) 0
        (ip2k-pc cpu) pc
        (ip2k-npc cpu) pc)
  (dotimes (i 256) (setf (aref (ip2k-fr cpu) i) 0))
  (dotimes (i 16) (setf (aref (ip2k-stack cpu) i) 0))
  0)

(defun ip2k-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type ip2k cpu))
  (ip2k-start cpu 0))

;;;; exec.lisp - TI PRU guest executor, decoder, fetch, step (with hardware LOOP), run, start, reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

(defun pru-illegal (cpu insn)
  (declare (type pru cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (pru)
    (block pru-sem (raise :illegal) 0)))

(define-executor pru-execute pru :illegal pru-illegal)
(define-decoder pru-decode pru)

(defun pru-fetch (addr)
  "Fetch 32-bit little-endian TI PRU instruction word at aligned byte address ADDR."
  (declare (type (unsigned-byte 32) addr))
  (pru-load 32 (logand addr #xFFFFFFFC)))

(defun pru-step (cpu)
  "Execute one 32-bit TI PRU instruction with hardware LOOP/ILOOP support."
  (declare (type pru cpu))
  (if (/= (pru-stop cpu) 0)
      0
      (with-isa (pru)
        (let* ((pc0 (logand (insn-pc) #xFFFFFFFC))
               (word (pru-load 32 pc0)))
          (declare (type (unsigned-byte 32) pc0 word))
          (step-begin 4)
          (pru-execute cpu word)
          (if (/= (pru-exc cpu) 0)
              (setf (pru-stop cpu) 2)
              (progn
                (when (and (/= (pru-loop-active cpu) 0)
                           (= (pru-npc cpu) (pru-loop-end cpu)))
                  (let ((cnt (pru-loop-cnt cpu)))
                    (if (> cnt 1)
                        (setf (pru-loop-cnt cpu) (- cnt 1)
                              (pru-npc cpu) (pru-loop-top cpu))
                        (setf (pru-loop-cnt cpu) 0
                              (pru-loop-active cpu) 0))))
                (step-end)))
          0))))

(defun pru-run (cpu n)
  "Run up to N steps on CPU until stopped or exception raised, returning steps executed."
  (declare (type pru cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (pru-stop cpu) 0) (= (pru-exc cpu) 0))
          do (pru-step cpu) (setq k (+ k 1)))
    k))

(defun pru-start (cpu &optional (pc 0))
  "Clear CPU state and start execution at 4-byte aligned byte address PC."
  (declare (type pru cpu) (type (unsigned-byte 32) pc))
  (let ((a (logand pc #xFFFFFFFC)))
    (dotimes (i 32)
      (setf (aref (pru-r cpu) i) 0
            (aref (pru-ctable cpu) i) 0))
    (dotimes (i 384)
      (setf (aref (pru-spad cpu) i) 0))
    (setf (pru-mac-mode cpu) 0
          (pru-mac-acc-lo cpu) 0
          (pru-mac-acc-hi cpu) 0
          (pru-carry cpu) 0
          (pru-pc cpu) a
          (pru-npc cpu) a
          (pru-loop-active cpu) 0
          (pru-loop-top cpu) 0
          (pru-loop-end cpu) 0
          (pru-loop-cnt cpu) 0
          (pru-exc cpu) 0
          (pru-stop cpu) 0)
    0))

(defun pru-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type pru cpu))
  (pru-start cpu 0))

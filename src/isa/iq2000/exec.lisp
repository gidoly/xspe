;;;; exec.lisp - Vitesse IQ2000/IQ10 guest executor, decoder, fetch, step, run, start and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defun iq2000-illegal (cpu insn)
  (declare (type iq2000 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (iq2000)
    (block iq-sem (raise :illegal) 0)))

(define-executor iq2000-execute iq2000 :illegal iq2000-illegal)
(define-decoder iq2000-decode iq2000)

(defun iq2000-fetch (cpu addr)
  "Fetch 32-bit big-endian IQ2000 instruction word at ADDR."
  (declare (type iq2000 cpu) (type (unsigned-byte 32) addr) (ignore cpu))
  (with-isa (iq2000)
    (mem 32 addr)))

(defun iq2000-step (cpu)
  "Execute one IQ2000/IQ10 instruction with branch delay slot and nullify support."
  (declare (type iq2000 cpu))
  (if (/= (iq2000-stop cpu) 0)
      0
      (let ((pc0 (iq2000-pc cpu)))
        (if (/= (logand pc0 3) 0)
            (progn
              (setf (iq2000-faddr cpu) pc0
                    (iq2000-exc cpu) 5
                    (iq2000-stop cpu) 2)
              0)
            (let ((insn (iq2000-fetch cpu pc0))
                  (next4 (logand (+ (iq2000-npc cpu) 4) #xFFFFFFFF)))
              (setf (iq2000-nnpc cpu) next4
                    (iq2000-nullify cpu) 0)
              (iq2000-execute cpu insn)
              (if (= (iq2000-exc cpu) 0)
                  (if (/= (iq2000-nullify cpu) 0)
                      (let ((skip-pc next4))
                        (setf (iq2000-pc cpu) skip-pc
                              (iq2000-npc cpu) (logand (+ skip-pc 4) #xFFFFFFFF)
                              (iq2000-nnpc cpu) (logand (+ skip-pc 8) #xFFFFFFFF)))
                      (setf (iq2000-pc cpu) (iq2000-npc cpu)
                            (iq2000-npc cpu) (iq2000-nnpc cpu)))
                  (setf (iq2000-stop cpu) 2))
              0)))))

(defun iq2000-run (cpu n)
  "Run up to N steps on CPU, returning steps taken."
  (declare (type iq2000 cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (iq2000-stop cpu) 0))
          do (iq2000-step cpu) (setq k (+ k 1)))
    k))

(defun iq2000-start (cpu &optional (pc 0))
  "Clear CPU state and start execution at PC."
  (declare (type iq2000 cpu) (type (unsigned-byte 32) pc))
  (dotimes (i 32) (setf (aref (iq2000-gr cpu) i) 0))
  (setf (iq2000-pc cpu) pc
        (iq2000-npc cpu) (logand (+ pc 4) #xFFFFFFFF)
        (iq2000-nnpc cpu) (logand (+ pc 8) #xFFFFFFFF)
        (iq2000-nullify cpu) 0
        (iq2000-stop cpu) 0
        (iq2000-exc cpu) 0
        (iq2000-faddr cpu) 0)
  0)

(defun iq2000-reset (cpu)
  "Reset CPU state to PC = 0."
  (declare (type iq2000 cpu))
  (iq2000-start cpu 0))

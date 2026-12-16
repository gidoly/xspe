;;;; exec.lisp - Microchip PIC executor, decoder, fetch, step, run, and start.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(defun pic-illegal (cpu insn)
  (declare (type pic cpu) (type (unsigned-byte 16) insn) (ignore insn))
  (with-isa (pic)
    (block pic-sem (raise :illegal) 0)))

(define-executor pic-execute pic :illegal pic-illegal)
(define-decoder pic-decode pic)

(defun pic-fetch (cpu addr)
  "Fetch 14-bit instruction word (stored in 16-bit LE word at byte 2*ADDR)."
  (declare (type pic cpu) (type (unsigned-byte 16) addr) (ignore cpu))
  (with-isa (pic)
    (logand (mem 16 (ash addr 1)) #x3FFF)))

(defun pic-step (cpu)
  "Execute one PIC instruction (or consume skip latch as a NOP)."
  (declare (type pic cpu))
  (if (/= (pic-stop cpu) 0)
      0
      (let* ((pc0 (pic-pc cpu))
             (next-pc (logand (+ pc0 1) #x7FFF)))
        (declare (type (unsigned-byte 16) pc0 next-pc))
        (if (/= (pic-skip cpu) 0)
            (setf (pic-skip cpu) 0
                  (pic-pc cpu) next-pc
                  (pic-npc cpu) next-pc)
            (let ((insn (pic-fetch cpu pc0)))
              (declare (type (unsigned-byte 16) insn))
              (setf (pic-npc cpu) next-pc)
              (pic-execute cpu insn)
              (if (= (pic-exc cpu) 0)
                  (setf (pic-pc cpu) (pic-npc cpu))
                  (setf (pic-stop cpu) 2))))
        0)))

(defun pic-run (cpu n)
  "Run up to N steps on CPU, returning steps executed."
  (declare (type pic cpu) (type (unsigned-byte 32) n))
  (let ((k 0))
    (declare (type (unsigned-byte 32) k))
    (loop while (and (< k n) (= (pic-stop cpu) 0))
          do (pic-step cpu) (setq k (+ k 1)))
    k))

(defun pic-start (cpu &optional (pc 0))
  "Reset CPU state and start at word address PC."
  (declare (type pic cpu) (type (unsigned-byte 16) pc))
  (setf (pic-w cpu) 0
        (pic-status cpu) #x18
        (pic-pclath cpu) 0
        (pic-fsr cpu) 0
        (pic-bsr cpu) 0
        (pic-intcon cpu) 0
        (pic-sp cpu) 0
        (pic-skip cpu) 0
        (pic-exc cpu) 0
        (pic-stop cpu) 0
        (pic-pc cpu) (logand pc #x7FFF)
        (pic-npc cpu) (logand pc #x7FFF))
  (dotimes (i 512) (setf (aref (pic-ram cpu) i) 0))
  (dotimes (i 16) (setf (aref (pic-stack cpu) i) 0))
  0)

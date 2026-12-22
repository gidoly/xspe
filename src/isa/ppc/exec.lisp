;;;; exec.lisp - the PPU executor, decoder and step function.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after every file that defines PPU instructions. One step fetches
;;;; the word at pc (through the machine's PPC-BUS-FETCH32 with the ppc-bus
;;;; switch, bus.lisp), sets npc to pc + 4, runs the instruction
;;;; (a taken branch overwrites npc) and moves npc to pc. Exceptions are not
;;;; delivered here: the instruction leaves a code in (ppu-exc cpu), pc stays
;;;; at the faulting instruction, and the caller decides (the HLE has no
;;;; exception vectors to jump to). The caller clears ppu-exc to go on.

(in-package :isa.ppc)

(defun ppu-illegal (cpu insn)
  (declare (type ppu cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (ppu) (raise :illegal)))

(define-executor ppu-execute ppu :illegal ppu-illegal)
(define-decoder ppu-decode ppu)

;; the instruction word at pc: the machine's fetch with a bus (bus.lisp), else memory
(defmacro ppu-fetch ()
  ;; a model with :oea64 fetches at the full 64-bit address (the translation of bus.lisp takes it whole)
  (let ((a (if (ppu-model-has :oea64) '(insn-pc) '(wrap 32 (insn-pc)))))
    (if *ppc-bus* `(ppc-bus-fetch32 ,a) '(mem 32 (insn-pc)))))

;; the instruction runs unless its fetch faulted (a translation with :oea64 or :oea leaves
;; ppu-exc set and the word is 0; the other models have no fetch fault)
(defmacro ppu-exec-fetched (cpu insn)
  (if (or (ppu-model-has :oea64) (ppu-model-has :oea))
      `(when (= (ppu-exc ,cpu) 0) (ppu-execute ,cpu ,insn))
      `(ppu-execute ,cpu ,insn)))

;; on :oea, branch instructions traced by MSR.BE=1: bc (16), b (18), bclr (19/16), bcctr (19/528)
(defmacro ppu-branch-insn-p (insn)
  `(let ((op (ash ,insn -26)))
     (or (= op 16)
         (= op 18)
         (and (= op 19)
              (let ((xo (ldb (byte 10 1) ,insn)))
                (or (= xo 16) (= xo 528)))))))

;; on :oea, capture MSR.SE and MSR.BE before executing an instruction so trace (#xD00)
;; fires after a normal instruction (SE=1) or branch instruction (BE=1) finishes
;; (not on rfi, sc, or faulting insns)
(defmacro ppu-pre-trace (cpu)
  (if (ppu-model-has :oea)
      `(logand (ppu-msr ,cpu) ,(logior (ash 1 +msr-se+) (ash 1 +msr-be+)))
      0))

(defmacro ppu-post-trace (cpu insn pre-trace)
  (if (ppu-model-has :oea)
      `(let* ((msr (ppu-msr ,cpu))
              (se (and (= (ldb (byte 1 +msr-se+) ,pre-trace) 1)
                       (= (ldb (byte 1 +msr-se+) msr) 1)))
              (be (and (= (ldb (byte 1 +msr-be+) ,pre-trace) 1)
                       (= (ldb (byte 1 +msr-be+) msr) 1)
                       (ppu-branch-insn-p ,insn))))
         (when (and (or se be)
                    (/= (logand ,insn #xFC0007FE) #x4C000064))
           (setf (ppu-exc ,cpu) +exc-trace+)))
      nil))

(defun ppu-step (cpu)
  (declare (type ppu cpu))
  (with-isa (ppu)
    (let ((insn (ppu-fetch))
          (pre-trace (ppu-pre-trace cpu)))
      (declare (ignorable pre-trace))
      (step-begin)
      (ppu-exec-fetched cpu insn)
      (when (= (ppu-exc cpu) 0)
        (step-end)
        (ppu-post-trace cpu insn pre-trace)))))

;; step until pc = stop, an exception is pending, or max steps ran;
;; returns the number of steps
(defun ppu-run (cpu stop max)
  (declare (type ppu cpu) (type (unsigned-byte 64) stop) (type (unsigned-byte 32) max))
  (let ((n 0))
    (loop
      (when (or (= (ppu-pc cpu) stop) (/= (ppu-exc cpu) 0) (>= n max)) (return n))
      (ppu-step cpu)
      (setq n (+ n 1)))))

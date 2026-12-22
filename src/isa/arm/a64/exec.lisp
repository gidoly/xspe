;;;; exec.lisp - A64 as a guest: the executor, decoder, step and run loop.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; el0: the step runs the instruction at the pc; one that raises leaves
;;;; its kind in A64-EXC for the machine, the pc on it.
;;;;
;;;; a57 (el.lisp, mmu.lisp): a step is, in this order, nothing while the
;;;; core waits in WFI or WFE and nothing wakes it (A64-WAKE); else an
;;;; interrupt pending and unmasked, taken (A64-TAKE-INTERRUPT); else the
;;;; Illegal State exception when PSTATE.IL is set (AArch64.CheckIllegalState);
;;;; else the fetch (a PC alignment fault or an Instruction Abort is taken);
;;;; for a SIMD&FP instruction that CPACR_EL1, CPTR_EL2 or CPTR_EL3 disables,
;;;; the trap (EC #x07); else the instruction, whose exception, if it raises one, is taken
;;;; (A64-TAKE-RAISED). So A64-EXC is 0 after a step, but for a refusal
;;;; (+EXC-REFUSED+, A64-REFUSED), which stops A64-RUN.

(in-package :isa.a64)

(defun a64-illegal (cpu insn)
  (declare (type a64 cpu) (type (unsigned-byte 32) insn) (ignore insn))
  (with-isa (a64)
    (feature-case
      (:el3 (block a64-sem (raise :illegal) 0))
      (t (raise :illegal)))))

(define-executor a64-execute a64 :illegal a64-illegal)

;; a57: the word is a SIMD&FP instruction, by the A64 encoding's top level
;; ([SAILARM]'s decode tree, op0 = bits 28-25): x111 data processing of
;; SIMD&FP, or x1x0 a load or store with V (bit 26) set -> 1 or 0
(defmacro a64-fp-insn (insn)
  `(let ((op0 (bit-field ,insn 25 4)))
     (if (or (= (logand op0 7) 7) (and (= (logand op0 5) 4) (= (bit-at ,insn 26) 1))) 1 0)))
(define-decoder a64-decode a64)

(defun a64-step (cpu)
  (declare (type a64 cpu))
  (with-isa (a64)
    (feature-case
      (:el3
       (block step
         (when (and (/= (a64-wait cpu) 0) (= (a64-wake cpu) 0)) (return-from step nil))
         (when (= (a64-take-interrupt cpu) 1) (return-from step nil))
         (when (= (bit-at (a64-pstate cpu) 20) 1)
           (a64-take cpu (a64-route-low cpu) 0 +ec-illegal-state+ 0 0 0 (a64-pc cpu))
           (return-from step nil))
         (let ((insn (a64-fetch cpu (a64-pc cpu))))
           (if (/= (a64-exc cpu) 0)
               (a64-take-raised cpu 0)
               (let* ((mdscr (aref (a64-sr cpu) +sr-mdscr-el1+))
                      (el0 (= (bit-field (a64-pstate cpu) 2 2) 0)))
                 ;; Hardware breakpoint (DBGBVR0_EL1/DBGBCR0_EL1, MDSCR_EL1.MDE=bit 15, E=bit 0, PMC EL0=bit 2)
                 (when (and el0
                            (/= (logand mdscr #x8000) 0)
                            (= (logand (aref (a64-sr cpu) +sr-dbgbcr0-el1+) 5) 5)
                            (= (a64-pc cpu) (aref (a64-sr cpu) +sr-dbgbvr0-el1+)))
                   (a64-take cpu (a64-route-debug cpu) 0 +ec-hw-bp+ #x22 0 0 (a64-pc cpu))
                   (return-from step nil))
                 (let ((tel (if (= (a64-fp-insn insn) 1) (a64-fp-trap cpu) 0)))
                   (if (and (/= tel 0) (>= (a64-decode insn) 0))
                       ;; AArch64.CheckFPAdvSIMDEnabled, first in every SIMD&FP instruction
                       (a64-take cpu tel 0 +ec-fp+ #x1E00000 0 0 (a64-pc cpu))
                       (let ((sw-step-armed (and el0
                                                 (/= (logand mdscr 1) 0)
                                                 (= (bit-at (a64-pstate cpu) 21) 1))))
                         (setf (a64-unpriv cpu) 0)
                         (step-begin)
                         (a64-execute cpu insn)
                         (if (= (a64-exc cpu) 0)
                             (progn
                               (let ((pmcr (aref (a64-sr cpu) +sr-pmcr-el0+)))
                                 (when (and (/= (logand pmcr 1) 0)
                                            (/= (logand (a64-pmcnten cpu) #x80000000) 0))
                                   (if (= (logand pmcr 8) 0)
                                       (setf (a64-pmccntr cpu) (wrap 64 (+ (a64-pmccntr cpu) 1)))
                                       (let ((d (logand (+ (a64-pmccntr-div cpu) 1) 63)))
                                         (setf (a64-pmccntr-div cpu) d)
                                         (when (= d 0)
                                           (setf (a64-pmccntr cpu) (wrap 64 (+ (a64-pmccntr cpu) 1))))))))
                               (step-end)
                               (when sw-step-armed
                                 ;; Clear PSTATE.SS so SPSR_EL1 captures SS=0 on Software Step exception
                                 (setf (a64-pstate cpu) (logand (a64-pstate cpu) (lognot #x200000)))
                                 (a64-take cpu (a64-route-debug cpu) 0 +ec-sw-step+ #x01000022 0 0 (a64-pc cpu))))
                             (a64-take-raised cpu insn))))))))))
      (t
       (let ((insn (mem 32 (a64-pc cpu))))
         (step-begin)
         (a64-execute cpu insn)
         (when (= (a64-exc cpu) 0) (step-end)))))))

;; step until pc = STOP, an exception (in a57: a refusal), or MAX steps; -> the steps run
(defun a64-run (cpu stop max)
  (declare (type a64 cpu) (type (unsigned-byte 64) stop) (type (unsigned-byte 32) max))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (loop
      (when (or (= (a64-pc cpu) stop) (/= (a64-exc cpu) 0) (>= n max)) (return n))
      (a64-step cpu)
      (setq n (+ n 1)))))

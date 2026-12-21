;;;; sys.lisp - AArch32 at EL0's system instructions: the status register moves, the hints, SVC, BKPT and UDF.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp. At EL0 MRS reads the APSR: N Z C V Q and GE, with the bits
;;;; the Arm ARM makes UNKNOWN there (22, 9-6, 4-0) (undefined); SSBS and
;;;; DIT are not described (0). MSR writes the APSR: N Z C V Q where
;;;; mask<3>, GE where mask<2>; the other bytes are a privileged mode's
;;;; (CPSRWriteByInstr ignores them at EL0). The SPSR forms are UNPREDICTABLE
;;;; in User mode. The hints do nothing here: YIELD, WFE, WFI, SEV and SEVL
;;;; are a machine's to give a meaning (a candidate, README.md), and the
;;;; preloads are hints to the memory system.

(in-package :isa.a32)

;; MRS ([instrs32] MRS_Op_AS): the APSR
(defmacro mrs-op (d)
  `(set-r ,d (logior (logand (reg cpsr) #xF80F0000)
                     (ash (undefined 1) 22) (ash (undefined 4) 6) (undefined 5))))

;; MSR ([instrs32] MSR_i_Op_AS, MSR_r_Op_AS): CPSRWriteByInstr at EL0
(defmacro msr-op (value mask)
  (let ((v (gensym "V")) (k (gensym "K")))
    `(let ((,v ,value) (,k ,mask))
       (when (= (bit-at ,k 3) 1)
         (set-reg-fields cpsr n (bit-at ,v 31) z (bit-at ,v 30) c (bit-at ,v 29) v (bit-at ,v 28) q (bit-at ,v 27)))
       (when (= (bit-at ,k 2) 1)
         (set-reg-field cpsr ge (bit-field ,v 16 4))))))

;; MRS and MSR in a privileged model (mode.lisp): the CPSR whole, and the
;; current mode's SPSR (R 1; UNPREDICTABLE in User and System modes)
;; ([ARMARM5] A4.1.38-39). MSR's mask selects bytes (f 31-24, s 23-16,
;; x 15-8, c 7-0); of the CPSR it writes N Z C V, Q (ARMv5TE), GE and A
;; (ARMv6), and in a privileged mode I, F and M (a new M changes the bank);
;; never T (the branches' to change). User mode writes the flags and GE
;; alone. CPSR.E is refused (priv.lisp): an MSR that sets it is
;; :unpredictable. The SPSR's bytes are written whole.
(defmacro msr-cpsr-bits (user)
  `(logior #xF0000000 (feature-case (:armv5te #x08000000) (t 0))
           (feature-case (:armv6 #x000F0000) (t 0))
           ,@(unless user '((feature-case (:armv6 #x100) (t 0)) #xDF))))
(defmacro msr-priv-op (value mask spsr)
  `(let* ((v ,value) (k ,mask)
          (bytes (logior (if (= (bit-at k 3) 1) #xFF000000 0) (if (= (bit-at k 2) 1) #x00FF0000 0)
                         (if (= (bit-at k 1) 1) #x0000FF00 0) (if (= (bit-at k 0) 1) #x000000FF 0))))
     (cond ((= ,spsr 1)
            (if (= (arm-bank-of (reg cpsr)) 0)
                (raise :unpredictable)
                (arm-set-spsr-of cpu (logior (logand (arm-spsr-of cpu) (logxor bytes #xFFFFFFFF)) (logand v bytes)))))
           ((and (= (bit-at k 1) 1) (= (bit-at v 9) 1)) (raise :unpredictable))
           (t (let ((w (logand bytes (if (= (logand (reg cpsr) 31) +mode-usr+) (msr-cpsr-bits t) (msr-cpsr-bits nil)))))
                (arm-write-cpsr cpu (logior (logand (reg cpsr) (logxor w #xFFFFFFFF)) (logand v w))))))))

;; the bodies of MRS and MSR: EL0's, or a privileged model's
(defmacro mrs-a32 (&environment env)
  (if (a32-has-in env :privileged)
      `(cond ((= rd 15) (raise :unpredictable))
             ((= r 0) (set-r rd (reg cpsr)))
             ((= (arm-bank-of (reg cpsr)) 0) (raise :unpredictable))
             (t (set-r rd (arm-spsr-of cpu))))
      `(if (or (= rd 15) (= r 1)) (raise :unpredictable) (mrs-op rd))))
(defmacro msr-a32 (value (&rest unpredictable) &environment env)
  (if (a32-has-in env :privileged)
      `(if (or (= mask 0) ,@unpredictable) (raise :unpredictable) (msr-priv-op ,value mask r))
      `(if (or (= mask 0) ,@unpredictable (= r 1)) (raise :unpredictable) (msr-op ,value mask))))

;; WFI in a privileged model: wait for interrupt (ARM-HALTED, mode.lisp);
;; at EL0 (a9, a57) nothing
(defmacro wfi-op (&environment env) (if (a32-has-in env :privileged) '(setf (arm-halted cpu) 1) nil))

;;; ---- A32 ------------------------------------------------------------------------------
(defa32 mrs-a1 (mrs-a32))
;; mask 0000 with R 0 is a hint's encoding, taken first
(defa32 msr-i-a1 (msr-a32 (imm-a32) ()))
(defa32 msr-r-a1 (msr-a32 (r rn) ((= rn 15))))

(defa32 nop-a1)
(defa32 yield-a1)
(defa32 wfe-a1)
(defa32 wfi-a1 (wfi-op))
(defa32 sev-a1)
(defa32 sevl-a1)
;; PLD, PLDW, PLI: no access; PLD (register)'s Rm 15, and Rn 15 for PLDW, are UNPREDICTABLE
(defa32 pld-i-a1)
(defa32 pld-l-a1)
(defa32 pld-r-a1 (when (or (= rm 15) (and (= rn 15) (= r 0))) (raise :unpredictable)))
(defa32 pli-i-a1)
(defa32 pli-r-a1 (when (= rm 15) (raise :unpredictable)))

;; SVC ([instrs32] SVC_Op_A): AArch32_CallSupervisor; the immediate stays in the word
(defa32 svc-a1 (raise :syscall))
;; BKPT: unconditional (cond must be 1110, else UNPREDICTABLE)
(defa32 bkpt-a1 (if (/= cond 14) (raise :unpredictable) (raise :breakpoint)))
(defa32 udf-a1 (raise :illegal))

;;;; thumb-media.lisp - T32's and T16's multiplies, saturation, parallel arithmetic, extends, bit fields and system instructions: their decode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As thumb-int.lisp: each body is the encoding's decode function over the
;;;; execute functions A32 shares (mul.lisp, sat.lisp, ext.lisp, sys.lisp).
;;;; The T32 encodings' register 15 is UNPREDICTABLE wherever A32's is; the
;;;; one-operand ones (CLZ, RBIT, REV ...) repeat Rm in the Rn field, and a
;;;; Rn that differs is UNPREDICTABLE.

(in-package :isa.a32)

;;; ---- multiplies and divides ------------------------------------------------------------
;; MULS of the low registers sets the flags outside an IT block
(deft16 mul-t1 (mul-op rdm rn rdm nil (outside-it)))
(deft32 mul-t2 (unless-pc (rd rn rm) (mul-op rd rn rm nil nil)))
;; Ra 1111 is MUL's encoding, taken first
(deft32 mla-t1 (unless-pc (rd rn rm) (mul-op rd rn rm ra nil)))
(deft32 mls-t1 (unless-pc (rd rn rm ra) (mul-op rd rn rm ra nil :sub t)))
(deft32 umull-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (mull-op rdlo rdhi rn rm nil)))
(deft32 umlal-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (mull-op rdlo rdhi rn rm nil :accumulate t)))
(deft32 smull-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (mull-op rdlo rdhi rn rm nil :signed t)))
(deft32 smlal-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (mull-op rdlo rdhi rn rm nil :signed t :accumulate t)))
(deft32 umaal-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (umaal-op rdlo rdhi rn rm)))
;; Ra 1111 is the multiply's encoding (SMUL<x><y>, SMULW<y>, SMUAD, SMUSD, SMMUL), taken first
(deft32 smlabb-t1 (unless-pc (rd rn rm) (smlaxy-op rd rn rm n m ra)))
(deft32 smulbb-t1 (unless-pc (rd rn rm) (smlaxy-op rd rn rm n m nil)))
(deft32 smlalbb-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (smlalxy-op rdlo rdhi rn rm n m)))
(deft32 smlawb-t1 (unless-pc (rd rn rm) (smlawy-op rd rn rm m ra)))
(deft32 smulwb-t1 (unless-pc (rd rn rm) (smlawy-op rd rn rm m nil)))
(deft32 smlad-t1 (unless-pc (rd rn rm) (smlad-op rd rn rm m ra)))
(deft32 smlsd-t1 (unless-pc (rd rn rm) (smlad-op rd rn rm m ra :sub t)))
(deft32 smuad-t1 (unless-pc (rd rn rm) (smlad-op rd rn rm m nil)))
(deft32 smusd-t1 (unless-pc (rd rn rm) (smlad-op rd rn rm m nil :sub t)))
(deft32 smlald-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (smlald-op rdlo rdhi rn rm m)))
(deft32 smlsld-t1 (unless-pc-or-same (rdlo rdhi rn rm) rdlo rdhi (smlald-op rdlo rdhi rn rm m :sub t)))
(deft32 smmla-t1 (unless-pc (rd rn rm) (smmla-op rd rn rm ra r)))
(deft32 smmls-t1 (unless-pc (rd rn rm ra) (smmla-op rd rn rm ra r :sub t)))
(deft32 smmul-t1 (unless-pc (rd rn rm) (smmla-op rd rn rm nil r)))
(deft32 sdiv-t1 (:feature :idiv)
  (if (or (= rd 15) (= rn 15) (= rm 15) (/= ra 15)) (raise :unpredictable) (sdiv-op rd rn rm)))
(deft32 udiv-t1 (:feature :idiv)
  (if (or (= rd 15) (= rn 15) (= rm 15) (/= ra 15)) (raise :unpredictable) (udiv-op rd rn rm)))

;;; ---- saturation, parallel arithmetic, packing --------------------------------------------
;; sh 1 with a shift of 0 is the 16 form's encoding, taken first
(deft32 ssat-t1 (unless-pc (rd rn)
                  (ssat-op rd rn (+ sat-imm 1) (if (= sh 1) 2 0) (imm-shift-amount (* 2 sh) (t32-amount)))))
(deft32 usat-t1 (unless-pc (rd rn)
                  (ssat-op rd rn sat-imm (if (= sh 1) 2 0) (imm-shift-amount (* 2 sh) (t32-amount)) :unsigned t)))
(deft32 ssat16-t1 (unless-pc (rd rn) (ssat16-op rd rn (+ sat-imm 1))))
(deft32 usat16-t1 (unless-pc (rd rn) (ssat16-op rd rn sat-imm :unsigned t)))
(deft32 qadd-t1 (unless-pc (rd rn rm) (qadd-op rd rm rn)))
(deft32 qsub-t1 (unless-pc (rd rn rm) (qadd-op rd rm rn :sub t)))
(deft32 qdadd-t1 (unless-pc (rd rn rm) (qadd-op rd rm rn :double t)))
(deft32 qdsub-t1 (unless-pc (rd rn rm) (qadd-op rd rm rn :sub t :double t)))
(def-parallel deft32 "T1")
(deft32 sel-t1 (unless-pc (rd rn rm) (sel-op rd rn rm)))
(deft32 usad8-t1 (unless-pc (rd rn rm) (usad8-op rd rn rm nil)))
(deft32 usada8-t1 (unless-pc (rd rn rm) (usad8-op rd rn rm ra)))
;; S and T must be 0 (UNDEFINED); tb 1 is ASR, by 32 for a shift of 0
(deft32 pkh-t1 (if (or (= s 1) (= tt 1))
                   (raise :illegal)
                   (unless-pc (rd rn rm) (pkh-op rd rn rm tb (imm-shift-amount (* 2 tb) (t32-amount))))))

;;; ---- extends, reversals, bit fields -------------------------------------------------------
;; T16's: no rotation, the low registers
(deft16 sxtb-t1 (xt-op rd rm nil 0 8 t))
(deft16 sxth-t1 (xt-op rd rm nil 0 16 t))
(deft16 uxtb-t1 (xt-op rd rm nil 0 8 nil))
(deft16 uxth-t1 (xt-op rd rm nil 0 16 nil))
(deft16 rev-t1 (rev-op rd rm))
(deft16 rev16-t1 (rev16-op rd rm))
(deft16 revsh-t1 (revsh-op rd rm))
;; T32's; Rn 1111 is the plain form's encoding, taken first
(deft32 sxtb-t2 (unless-pc (rd rm) (xt-op rd rm nil rotate 8 t)))
(deft32 sxth-t2 (unless-pc (rd rm) (xt-op rd rm nil rotate 16 t)))
(deft32 uxtb-t2 (unless-pc (rd rm) (xt-op rd rm nil rotate 8 nil)))
(deft32 uxth-t2 (unless-pc (rd rm) (xt-op rd rm nil rotate 16 nil)))
(deft32 sxtab-t1 (unless-pc (rd rm) (xt-op rd rm rn rotate 8 t)))
(deft32 sxtah-t1 (unless-pc (rd rm) (xt-op rd rm rn rotate 16 t)))
(deft32 uxtab-t1 (unless-pc (rd rm) (xt-op rd rm rn rotate 8 nil)))
(deft32 uxtah-t1 (unless-pc (rd rm) (xt-op rd rm rn rotate 16 nil)))
(deft32 sxtb16-t1 (unless-pc (rd rm) (xt16-op rd rm nil rotate t)))
(deft32 uxtb16-t1 (unless-pc (rd rm) (xt16-op rd rm nil rotate nil)))
(deft32 sxtab16-t1 (unless-pc (rd rm) (xt16-op rd rm rn rotate t)))
(deft32 uxtab16-t1 (unless-pc (rd rm) (xt16-op rd rm rn rotate nil)))
;; Rm twice: Rn must be Rm
(defmacro one-operand (form) `(if (or (/= rn rm) (= rd 15) (= rm 15)) (raise :unpredictable) ,form))
(deft32 clz-t1 (one-operand (clz-op rd rm)))
(deft32 rbit-t1 (one-operand (rbit-op rd rm)))
(deft32 rev-t2 (one-operand (rev-op rd rm)))
(deft32 rev16-t2 (one-operand (rev16-op rd rm)))
(deft32 revsh-t2 (one-operand (revsh-op rd rm)))
;; lsb is imm3:imm2
(defmacro t32-lsb () '(logior (ash imm3 2) imm2))
(deft32 bfc-t1 (if (or (= rd 15) (< msb (t32-lsb))) (raise :unpredictable) (bfi-op rd nil (t32-lsb) msb)))
(deft32 bfi-t1 (if (or (= rd 15) (< msb (t32-lsb))) (raise :unpredictable) (bfi-op rd rn (t32-lsb) msb)))
(deft32 sbfx-t1 (if (or (= rd 15) (= rn 15) (> (+ (t32-lsb) widthm1) 31)) (raise :unpredictable)
                    (bfx-op rd rn (t32-lsb) (+ widthm1 1) t)))
(deft32 ubfx-t1 (if (or (= rd 15) (= rn 15) (> (+ (t32-lsb) widthm1) 31)) (raise :unpredictable)
                    (bfx-op rd rn (t32-lsb) (+ widthm1 1) nil)))

;;; ---- the status register, the hints, SVC, BKPT, UDF --------------------------------------
;; a privileged model's: the CPSR whole and the SPSR (sys.lisp's MRS-A32 and MSR-A32)
(deft32 mrs-t1 (mrs-a32))
(deft32 msr-r-t1 (msr-a32 (r rn) ((= rn 15))))
(deft16 nop-t1)
(deft16 yield-t1)
(deft16 wfe-t1)
(deft16 wfi-t1 (wfi-op))
(deft16 sev-t1)
(deft16 sevl-t1)
(deft32 nop-t2)
(deft32 yield-t2)
(deft32 wfe-t2)
(deft32 wfi-t2 (wfi-op))
(deft32 sev-t2)
(deft32 sevl-t2)
;; the preloads: Rn 1111 is the literal form's encoding, taken first; Rm 15 UNPREDICTABLE
(deft32 pld-i-t1)
(deft32 pld-i-t2)
(deft32 pld-l-t1)
(deft32 pld-r-t1 (when (= rm 15) (raise :unpredictable)))
(deft32 pli-i-t1)
(deft32 pli-i-t2)
(deft32 pli-i-t3)
(deft32 pli-r-t1 (when (= rm 15) (raise :unpredictable)))
(deft16 svc-t1 (raise :syscall))
;; BKPT is unconditional, in an IT block too (its decode has no ConditionPassed)
(deft16 bkpt-t1 (:own-cond t) (raise :breakpoint))
(deft16 udf-t1 (raise :illegal))
(deft32 udf-t2 (raise :illegal))

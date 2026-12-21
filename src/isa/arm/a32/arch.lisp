;;;; arch.lisp - which architecture version each AArch32 encoding needs: the model features that define it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; gen/enc.lisp has ARMv8's AArch32 encodings; each CPU model has the
;;;; architecture versions and extensions it implements as features
;;;; (model/*.lisp). An encoding a model's architecture does not have is not
;;;; defined there (DEFINSN's (:feature ...)), so it decodes as no
;;;; instruction and raises :illegal, as UNDEFINED. %DEFARM (defa.lisp) adds
;;;; to each encoding the features this table gives it; an encoding the table
;;;; does not name is ARMv3's (the A32 base: arm7di). Nothing is decided at
;;;; run time: the a9 and a57 models have every feature here, so their
;;;; builds define the same instructions as before.
;;;;
;;;; The versions, each from the "Encoding" lines of [ARMARM7] (A8.8: "ARMv5T*,
;;;; ARMv6*, ARMv7" ...), the ARMv3-ARMv5 ones from [ARMARM5] (A4.1, A7.1):
;;;;
;;;;   :armv3m   the 64-bit long multiplies: UMULL, UMLAL, SMULL, SMLAL
;;;;   :armv4    the halfword and signed-byte loads and stores: LDRH, LDRSB,
;;;;             LDRSH, STRH (immediate, literal, register)
;;;;   :armv4t   Thumb (every T16 encoding) and A32's BX
;;;;   :armv5t   CLZ, BKPT, BLX (immediate and register), A32 and T16
;;;;   :armv5te  the DSP additions: QADD, QSUB, QDADD, QDSUB, the halfword
;;;;             multiplies (SMLA<x><y>, SMLAL<x><y>, SMLAW<y>, SMUL<x><y>,
;;;;             SMULW<y>), LDRD, STRD, PLD, MCRR, MRRC
;;;;   :jazelle  ARMv5TEJ: BXJ (branch.lisp)
;;;;   :armv6    the media instructions (the parallel adds and subtracts,
;;;;             SEL, USAD8, USADA8, PKH, SSAT, USAT and their 16 forms, the
;;;;             extends, REV, REV16, REVSH, the dual and most-significant
;;;;             multiplies, UMAAL), LDREX, STREX; T16's REV* and extends
;;;;   :armv6k   LDREX and STREX of bytes, halfwords and doublewords, CLREX,
;;;;             the A32 hints YIELD, WFE, WFI, SEV (and SEVL, a NOP hint)
;;;;   :thumb2   ARMv6T2: every T32 encoding (BL and BLX (immediate) as one
;;;;             32-bit instruction too: before, two halves, below); in
;;;;             A32 MOVW, MOVT, BFC, BFI, SBFX, UBFX, RBIT, MLS, LDRHT,
;;;;             LDRSBT, LDRSHT, STRHT; in T16 CBZ, CBNZ, IT and the hints
;;;;   :armv7    DMB, DSB, ISB, PLI (A32)
;;;;   :vfp      VFPv2: the VFP's data processing, loads, stores and moves
;;;;   :vfpv3    VMOV (immediate) and VCVT (fixed point) of the VFP
;;;;   :fp16     the half-precision conversions (VCVTB, VCVTT, VCVT.F16.F32)
;;;;   :neon     Advanced SIMD (and the crypto, which is on its registers)
;;;;   :d32      D16-D31: without it an operand there is UNDEFINED (vfp.lisp)
;;;;
;;;; :privileged (mode.lisp) is not an encoding's version: a model with it
;;;; runs every processor mode (arm7tdmi, arm946e, arm11; a9 and a57 run
;;;; User mode alone).
;;;;
;;;; :bl-halves is the other way round: an ARMv6T2 or later model does not
;;;; have it. Without :thumb2, Thumb's BL and BLX (immediate) are two 16-bit
;;;; instructions ([ARMARM5] A7.1.17, thumb-branch.lisp), and the step
;;;; fetches no 32-bit Thumb instruction (exec.lisp, THUMB32-FIRST-P).

(in-package :isa.a32)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *a32-arch*
    '((:armv3m umull-a1 umlal-a1 smull-a1 smlal-a1)
      (:armv4 ldrh-i-a1 ldrh-l-a1 ldrh-r-a1 ldrsb-i-a1 ldrsb-l-a1 ldrsb-r-a1
       ldrsh-i-a1 ldrsh-l-a1 ldrsh-r-a1 strh-i-a1 strh-r-a1)
      (:armv4t bx-a1)
      (:armv5t clz-a1 bkpt-a1 bkpt-t1 blx-r-a1 blx-r-t1 bl-i-a2)
      (:armv5te qadd-a1 qsub-a1 qdadd-a1 qdsub-a1 smlabb-a1 smlalbb-a1 smlawb-a1 smulbb-a1 smulwb-a1
       ldrd-i-a1 ldrd-l-a1 ldrd-r-a1 strd-i-a1 strd-r-a1 pld-i-a1 pld-l-a1 pld-r-a1 mcrr-a1 mrrc-a1)
      (:armv6 pkh-a1 qadd16-a1 qadd8-a1 qasx-a1 qsax-a1 qsub16-a1 qsub8-a1
       sadd16-a1 sadd8-a1 sasx-a1 ssax-a1 ssub16-a1 ssub8-a1
       shadd16-a1 shadd8-a1 shasx-a1 shsax-a1 shsub16-a1 shsub8-a1
       uadd16-a1 uadd8-a1 uasx-a1 usax-a1 usub16-a1 usub8-a1
       uhadd16-a1 uhadd8-a1 uhasx-a1 uhsax-a1 uhsub16-a1 uhsub8-a1
       uqadd16-a1 uqadd8-a1 uqasx-a1 uqsax-a1 uqsub16-a1 uqsub8-a1
       usad8-a1 usada8-a1 sel-a1 ssat-a1 ssat16-a1 usat-a1 usat16-a1
       sxtab16-a1 sxtab-a1 sxtah-a1 sxtb16-a1 sxtb-a1 sxth-a1
       uxtab16-a1 uxtab-a1 uxtah-a1 uxtb16-a1 uxtb-a1 uxth-a1
       rev-a1 rev16-a1 revsh-a1 smlad-a1 smlald-a1 smlsd-a1 smlsld-a1 smmla-a1 smmls-a1 smmul-a1
       smuad-a1 smusd-a1 umaal-a1 ldrex-a1 strex-a1
       rev-t1 rev16-t1 revsh-t1 sxtb-t1 sxth-t1 uxtb-t1 uxth-t1)
      (:armv6k ldrexb-a1 ldrexh-a1 ldrexd-a1 strexb-a1 strexh-a1 strexd-a1 clrex-a1
       yield-a1 wfe-a1 wfi-a1 sev-a1 sevl-a1)
      (:thumb2 mov-i-a2 movt-a1 bfc-a1 bfi-a1 sbfx-a1 ubfx-a1 rbit-a1 mls-a1
       ldrht-a1 ldrht-a2 ldrsbt-a1 ldrsbt-a2 ldrsht-a1 ldrsht-a2 strht-a1 strht-a2
       cbnz-t1 it-t1 nop-t1 yield-t1 wfe-t1 wfi-t1 sev-t1 sevl-t1)
      (:armv7 dmb-a1 dsb-a1 isb-a1 pli-i-a1 pli-r-a1)))

  ;; the VFP's encodings (vfp.lisp, vfpldst.lisp); the other V* encodings are Advanced SIMD's
  (defparameter *a32-vfp*
    '(vabs-a2 vadd-f-a2 vcmp-a1 vcmp-a2 vcvt-ds-a1 vcvt-iv-a1 vcvt-xv-a1 vcvtb-a1 vdiv-a1 vfma-a2
      vfnma-a1 vldm-a1 vldm-a2 vldr-a1 vmla-f-a2 vmov-d-a1 vmov-i-a2 vmov-r-a2 vmov-rs-a1 vmov-s-a1
      vmov-sr-a1 vmov-ss-a1 vmrs-a1 vmsr-a1 vmul-f-a2 vneg-a2 vnmla-a1 vnmla-a2 vsqrt-a1 vstm-a1
      vstm-a2 vstr-a1 vsub-f-a2 vcvta-vfp-a1 vrinta-vfp-a1 vrintx-vfp-a1 vrintz-vfp-a1 vsel-a1 vmaxnm-a2
      vabs-t2 vadd-f-t2 vcmp-t1 vcmp-t2 vcvt-ds-t1 vcvt-iv-t1 vcvt-xv-t1 vcvtb-t1 vdiv-t1 vfma-t2
      vfnma-t1 vldm-t1 vldm-t2 vldr-t1 vmla-f-t2 vmov-d-t1 vmov-i-t2 vmov-r-t2 vmov-rs-t1 vmov-s-t1
      vmov-sr-t1 vmov-ss-t1 vmrs-t1 vmsr-t1 vmul-f-t2 vneg-t2 vnmla-t1 vnmla-t2 vsqrt-t1 vstm-t1
      vstm-t2 vstr-t1 vsub-f-t2 vcvta-vfp-t1 vrinta-vfp-t1 vrintx-vfp-t1 vrintz-vfp-t1 vsel-t1 vmaxnm-t2))
  (defparameter *a32-vfpv3* '(vmov-i-a2 vmov-i-t2 vcvt-xv-a1 vcvt-xv-t1))
  (defparameter *a32-fp16* '(vcvtb-a1 vcvtb-t1 vcvt-hs-a1 vcvt-hs-t1))

  (defun a32-prefix-p (prefix name)
    (let ((s (symbol-name name)))
      (and (>= (length s) (length prefix)) (string= prefix (subseq s 0 (length prefix))))))

  (defun a32-arch-features (name set)
    "the model features that encoding NAME of SET needs (the header)"
    (let ((fs nil))
      (dolist (entry *a32-arch*)
        (when (member name (cdr entry)) (push (car entry) fs)))
      (when (eq set 't16) (push :armv4t fs))
      (when (eq set 't32) (push :thumb2 fs))
      (cond ((member name *a32-vfp*) (push :vfp fs))
            ((or (a32-prefix-p "V" name) (a32-prefix-p "AES" name) (a32-prefix-p "SHA" name))
             (push :neon fs)))
      (when (member name *a32-vfpv3*) (push :vfpv3 fs))
      (when (member name *a32-fp16*) (push :fp16 fs))
      fs)))

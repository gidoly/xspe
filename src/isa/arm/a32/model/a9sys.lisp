;;;; a9sys.lisp - the AArch32 model of the Cortex-A9 at every privilege level: ARMv7-A with its system state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The a9 model's ARMv7-A (a9.lisp: VFPv3-D32 with the half-precision
;;;; conversions, Advanced SIMD; [ARMARM7], [A9TRM]) with what a CPU that
;;;; boots runs too: every processor mode, the banked registers, the SPSRs,
;;;; exception entry and return (:privileged, mode.lisp, priv.lisp), and
;;;; CP15's system registers (:cp15, cp15.lisp: the ARMv7 VMSA's with the
;;;; Security Extensions, as [A9TRM] 4.2 lists them for the Cortex-A9), SWP
;;;; and SWPB (ARMv7 keeps them; :swp). The FPEXC, FPSID and the MVFRs are
;;;; reached from a privileged mode (vfpldst.lisp). A machine whose
;;;; firmware runs on a Cortex-A9 uses it: the Tegra X1's audio DSP (the
;;;; ADSP of the APE, src/sys/nx/adsp). The MMU, the caches and the TLB are
;;;; the machine's (cp15.lisp's header): their registers are kept here and
;;;; the machine's hook hears each write.

(in-package :isa.a32)

(defmodel a9sys :family a32 :isa (a32 t32 t16)
  :doc "Cortex-A9 at PL1 and PL0: ARMv7-A, every mode, CP15's VMSA registers, VFPv3-D32, Advanced SIMD"
  :features (:armv3m :armv4 :armv4t :armv5t :armv5te :armv6 :armv6k :thumb2 :armv7 :vfp :vfpv3 :fp16 :neon :d32
             :privileged :cp15 :swp))

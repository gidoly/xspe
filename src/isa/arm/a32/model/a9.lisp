;;;; a9.lisp - the AArch32 model of the Cortex-A9 MPCore at PL0 (the PS Vita's): ARMv7-A.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARMv7-A [ARMARM7] as the Cortex-A9 r4p1 implements it [A9TRM]: VFPv3-D32
;;;; with the half-precision conversions, and Advanced SIMD (NEON) with its
;;;; half-precision conversions [A9FPU] [A9NEON]. None of a57.lisp's own
;;;; features (:armv8 ... :generic-timer): what ARMv8 added to AArch32, the VFPv4 fused multiply-adds, the
;;;; hardware divide (the Cortex-A9 has none in A32 or T32), CRC32, the
;;;; crypto and the generic timer are UNDEFINED. VRECPS and VRSQRTS are
;;;; ARMv7's: the product rounded, then the step (not fused). The differences
;;;; are tabled in docs/a32-from-sail.md ("The models"). It has every
;;;; architecture feature of arch.lisp: ARMv7-A with VFPv3-D32, the
;;;; half-precision conversions and Advanced SIMD.

(in-package :isa.a32)

(defmodel a9 :family a32 :isa (a32 t32 t16)
  :doc "Cortex-A9 MPCore at PL0: ARMv7-A, VFPv3-D32 with FP16 conversions, Advanced SIMD"
  :features (:armv3m :armv4 :armv4t :armv5t :armv5te :armv6 :armv6k :thumb2 :armv7 :vfp :vfpv3 :fp16 :neon :d32))

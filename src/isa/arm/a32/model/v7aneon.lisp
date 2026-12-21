;;;; v7aneon.lisp - the AArch32 host model of an armeabi-v7a device with NEON: ARMv7-A, Thumb-2, VFPv3-D32, NEON.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; v7a.lisp with Advanced SIMD [ARMARM7]: an Advanced SIMD unit has the
;;;; 32 D registers (A2.6) *(unverified: the section from memory)*. A
;;;; Cortex-A5, A7, A8, A15 or A17 with NEON (XSPE_ANDROID_CPU,
;;;; cmake/androidapi.cmake); no half-precision conversions and no divide,
;;;; as the floor. Chosen at build time: never a run-time test of the CPU.

(in-package :isa.a32)

(defmodel v7aneon :family a32 :isa (a32 t32 t16)
  :doc "armeabi-v7a with NEON: ARMv7-A, Thumb-2, VFPv3-D32, Advanced SIMD"
  :features (:armv3m :armv4 :armv4t :armv5t :armv5te :armv6 :armv6k :thumb2 :armv7 :vfp :vfpv3 :neon :d32))

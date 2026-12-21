;;;; v7a.lisp - the AArch32 host model of Android's armeabi-v7a: ARMv7-A, Thumb-2, VFPv3-D16, no NEON.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The floor every armeabi-v7a device has [NDK-ABIS]: ARMv7-A [ARMARM7]
;;;; with Thumb-2 and VFPv3-D16 (D0-D15 only), no Advanced SIMD and no
;;;; half-precision conversions, the integer divide absent (it is an
;;;; extension of the Cortex-A7, A15 and later). The host role's model
;;;; (XSPE_HOST=a32, src/isa/a32/files.cmake: XSPE_A32_HOST_MODEL): the
;;;; recompiler covers with the instructions it defines and nothing more.
;;;; A build for one device with NEON takes v7aneon, a57 or a9
;;;; (cmake/androidapi.cmake, xspe_android_a32_model). User mode only.

(in-package :isa.a32)

(defmodel v7a :family a32 :isa (a32 t32 t16)
  :doc "armeabi-v7a's floor: ARMv7-A, Thumb-2, VFPv3-D16, no Advanced SIMD"
  :features (:armv3m :armv4 :armv4t :armv5t :armv5te :armv6 :armv6k :thumb2 :armv7 :vfp :vfpv3))

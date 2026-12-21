;;;; a57.lisp - the AArch32 model of the Cortex-A57 at EL0 (the Switch's): ARMv8-A's AArch32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARMv8.0-A's AArch32 [ARMARM-A] with what the Cortex-A57 implements
;;;; [A57TRM]: the hardware divide, the VFPv4 fused multiply-adds, CRC32, the
;;;; Cryptographic Extension, the generic timer, and ARMv8's AArch32
;;;; additions (the acquire and release accesses, VSEL, VRINT, VCVTA/N/P/M,
;;;; VMAXNM, VMINNM, the f16 <-> f64 conversions, the fused VRECPS and
;;;; VRSQRTS). Its features, read by (:feature ...) on an encoding and by
;;;; FEATURE-CASE in a body:
;;;;
;;;;   :armv8          ARMv8's AArch32 additions above
;;;;   :vfpv4          VFMA, VFMS, VFNMA, VFNMS (VFP and Advanced SIMD)
;;;;   :idiv           SDIV, UDIV in A32 and T32
;;;;   :crc32          CRC32, CRC32C
;;;;   :crypto         AESE, AESD, AESMC, AESIMC, SHA1*, SHA256*, VMULL.P64
;;;;   :generic-timer  CNTFRQ, CNTVCT, CNTPCT read at EL0 (MRC, MRRC p15)
;;;;
;;;; and every architecture feature of arch.lisp (:armv5t ... :d32), and its
;;;; counter's frequency: 19.2 MHz, the Switch's system counter (as
;;;; src/isa/a64/sys.lisp).

(in-package :isa.a32)

(defmodel a57 :family a32 :isa (a32 t32 t16)
  :doc "Cortex-A57 AArch32 at EL0: ARMv8.0-A, VFPv4-D32, Advanced SIMD, CRC32, crypto"
  :features (:armv3m :armv4 :armv4t :armv5t :armv5te :armv6 :armv6k :thumb2 :armv7 :vfp :vfpv3 :fp16 :neon :d32
             :armv8 :vfpv4 :idiv :crc32 :crypto :generic-timer)
  :cntfrq 19200000)

;;;; arm11.lisp - the AArch32 model of the ARM11 MPCore (the Nintendo 3DS's application cores): ARMv6K, VFPv2.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARMv6K [ARMARM7] (its ARMv6 notes) as the ARM11 MPCore implements it
;;;; [ARM11MPTRM]: ARMv5TE with the media instructions, REV*, the extends,
;;;; LDREX and STREX of every size, CLREX, the hints YIELD, WFE, WFI, SEV
;;;; (arch.lisp's :armv6 and :armv6k), and the VFP11's VFPv2 with 16 D
;;;; registers (:vfp, no :d32: an operand in D16-D31 is UNDEFINED). No
;;;; VFPv3 (VMOV (immediate), VCVT (fixed point)), no half-precision
;;;; conversions, no Advanced SIMD, no Thumb-2: Thumb's BL and BLX
;;;; (immediate) are two 16-bit instructions (:bl-halves), as they are
;;;; before ARMv6T2 ([ARMARM7] A6.1). It runs every processor mode
;;;; (:privileged, mode.lisp), with ARMv6's CPS, SRS, RFE and SETEND, and
;;;; its CP15 (:cp15, cp15.lisp: control, the thread ID registers, the
;;;; barriers; the MMU, caches and TLB stored but not described); WFI halts
;;;; the core until an interrupt line is 1 (ARM-HALTED). The differences are tabled in
;;;; docs/a32-from-sail.md ("The models").

(in-package :isa.a32)

(defmodel arm11 :family a32 :isa (a32 t32 t16)
  :doc "ARM11 MPCore: ARMv6K, ARM and Thumb-1, VFPv2-D16"
  :features (:armv3m :armv4 :armv4t :armv5t :armv5te :armv6 :armv6k :vfp :privileged :cp15 :swp :bl-halves))

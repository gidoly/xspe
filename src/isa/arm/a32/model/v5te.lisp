;;;; v5te.lisp - the AArch32 host model of Android's armeabi: ARMv5TE, ARM and Thumb-1, no VFP (soft float).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The floor of armeabi [NDK-ABIS]: ARMv5TE [ARMARM5] in User mode, with
;;;; the soft-float AAPCS [AAPCS32] (no VFP is assumed: a float is a call
;;;; or integer code). As arm946e.lisp without its privileged state and its
;;;; CP15: CLZ, BLX, the DSP additions, LDRD and STRD; Thumb's BL as two
;;;; halves (:bl-halves); SWP. No media instructions, no exclusives (an
;;;; atomic on armeabi is the kernel's helper at 0xffff0fc0 *(unverified)*),
;;;; no Thumb-2, so no MOVW and MOVT: a constant is a literal or built.

(in-package :isa.a32)

(defmodel v5te :family a32 :isa (a32 t32 t16)
  :doc "armeabi's floor: ARMv5TE User mode, ARM and Thumb-1, soft float"
  :features (:armv3m :armv4 :armv4t :armv5t :armv5te :swp :bl-halves)
  :fetch-bytes 4)

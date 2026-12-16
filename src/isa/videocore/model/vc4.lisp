;;;; model/vc4.lisp - Broadcom VideoCore IV VPU scalar core model definition.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.videocore)

(defmodel vc4
  :family videocore
  :isa videocore
  :doc "Broadcom VideoCore IV 32-bit little-endian VPU scalar core (16/32/48-bit instructions, IEEE 754 scalar FPU)"
  :endian :little
  :features (:vc4 :fpu)
  :undescribed (:vector48 :vector80 :qpu))

(defisa videocore
  :width 16
  :endian :little
  :state vc4-cpu
  :doc "Broadcom VideoCore IV scalar ISA (16/32/48-bit variable-length little-endian)")

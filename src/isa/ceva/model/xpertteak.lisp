;;;; src/isa/ceva/model/xpertteak.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defmodel xpertteak
  :family ceva
  :isa ceva
  :doc "CEVA XpertTeak DSP (16-bit/32-bit instructions, 40-bit accumulators, Harvard IMEM/DMEM)"
  :endian :little
  :features (:xpertteak :teak :teaklite)
  :undescribed ())

(defisa ceva
  :width 16
  :endian :little
  :state ceva
  :doc "CEVA XpertTeak DSP (16-bit primary word + optional 16-bit extension word)")

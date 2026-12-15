;;;; src/isa/mep/model/mepc4.lisp - Toshiba MeP-c4 / Vita F00D little-endian core model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

(defmodel mepc4
  :family mep
  :isa mep
  :doc "Toshiba MeP-c4 32-bit RISC core (16/32-bit little-endian, PS Vita F00D)"
  :endian :little
  :features (:mepc4 :mul :div :dsp :bit)
  :undescribed ())

(defisa mep
  :width 32
  :endian :little
  :state mep
  :doc "Toshiba MeP 32-bit RISC ISA (16/32-bit little-endian encodings)")

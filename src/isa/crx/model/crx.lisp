;;;; model/crx.lisp - National Semiconductor CompactRISC CRX model descriptor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defmodel crx
  :family crx
  :isa crx
  :doc "National Semiconductor CompactRISC CRX 32-bit embedded RISC core"
  :endian :little
  :features (:crx :dsp :mac :cop)
  :props ((:addr-width 32) (:reg-count 16) (:gpr-width 32))
  :undescribed ())

(defisa crx
  :width 32
  :endian :little
  :state crx-cpu
  :doc "National Semiconductor CompactRISC CRX 32-bit RISC ISA (16/32/48-bit insns)")

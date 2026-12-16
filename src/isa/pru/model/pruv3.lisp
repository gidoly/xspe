;;;; src/isa/pru/model/pruv3.lisp - TI PRU-ICSS Rev 3 32-bit little-endian RISC core model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pru)

(defmodel pruv3
  :family pru
  :isa pru
  :doc "TI PRU-ICSS Rev 3 32-bit little-endian RISC core"
  :endian :little
  :features (:pruv1 :pruv2 :pruv3 :xfr :loop :mvi :mac)
  :undescribed ())

(defisa pru
  :width 32
  :endian :little
  :state pru
  :doc "TI PRU 32-bit fixed-width little-endian RISC ISA")

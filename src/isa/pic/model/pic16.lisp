;;;; model/pic16.lisp - Microchip PIC16 Mid-Range + Enhanced Mid-Range model definition.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.pic)

(defmodel pic16
  :family pic
  :isa pic
  :doc "Microchip PIC16 Mid-Range + Enhanced Mid-Range 14-bit Harvard MCU"
  :endian :little
  :features (:midrange :enhanced)
  :undescribed ())

(defisa pic
  :width 16
  :endian :little
  :state pic
  :doc "Microchip PIC 14-bit instruction set (stored in 16-bit little-endian words, top 2 bits zero)")

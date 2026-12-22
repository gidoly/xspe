;;;; model/stm8.lisp - STMicroelectronics STM8 model descriptor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

(defmodel stm8
  :family stm8
  :isa stm8
  :doc "STMicroelectronics STM8 8-bit CISC MCU core (24-bit linear address space)"
  :endian :big
  :features (:stm8 :ext24)
  :props ((:addr-width 24) (:gpr-width 8))
  :undescribed ())

(defisa stm8
  :width 8
  :word 16
  :endian :big
  :state stm8-cpu
  :doc "STMicroelectronics STM8 8-bit MCU ISA (prefixes 72h/90h/91h/92h)")

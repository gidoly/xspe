;;;; src/isa/i4004/model/i4004.lisp - Intel 4004 model and ISA header.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.i4004)

(defmodel i4004
  (:doc "Intel 4004 (MCS-4) 4-bit microprocessor."))

(defisa i4004 :width 8 :endian :little :state i4004)

;;;; src/isa/ip2k/model/ip2022.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(defmodel ip2022
  :family ip2k
  :isa ip2k
  :doc "Ubicom IP2022 Internet Processor (16-bit instructions, 8-bit Harvard W/FR)"
  :endian :big
  :features (:ip2022)
  :undescribed ())

(defisa ip2k
  :width 16
  :endian :big
  :state ip2k
  :doc "Ubicom IP2022 (16-bit instructions)")

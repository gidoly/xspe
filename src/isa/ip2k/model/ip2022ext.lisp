;;;; src/isa/ip2k/model/ip2022ext.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ip2k)

(defmodel ip2022ext
  :family ip2k
  :isa ip2k
  :doc "Ubicom IP2022 Extended Internet Processor"
  :endian :big
  :features (:ip2022 :ip2022ext)
  :undescribed ())

(defisa ip2k
  :width 16
  :endian :big
  :state ip2k
  :doc "Ubicom IP2022 Extended (16-bit instructions)")

;;;; src/isa/iq2000/model/iq10.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defmodel iq10
  :family iq2000
  :isa iq2000
  :doc "Vitesse IQ10 32-bit network processor (big-endian)"
  :endian :big
  :features (:iq10)
  :undescribed ())

(defisa iq2000
  :width 32
  :endian :big
  :state iq2000
  :doc "Vitesse IQ10 (32-bit instructions)")

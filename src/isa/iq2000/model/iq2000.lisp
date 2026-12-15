;;;; src/isa/iq2000/model/iq2000.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.iq2000)

(defmodel iq2000
  :family iq2000
  :isa iq2000
  :doc "Vitesse IQ2000 32-bit network processor (big-endian)"
  :endian :big
  :features (:iq2000)
  :undescribed ())

(defisa iq2000
  :width 32
  :endian :big
  :state iq2000
  :doc "Vitesse IQ2000 (32-bit instructions)")

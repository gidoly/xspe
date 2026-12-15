;;;; src/isa/stormy16/model/xstormy16.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.stormy16)

(defmodel xstormy16
  :family stormy16
  :isa stormy16
  :doc "Sanyo Xstormy16 16-bit core (little-endian, 24-bit addresses)"
  :endian :little
  :features ()
  :undescribed ())

(defisa stormy16
  :width 32
  :endian :little
  :state stormy16
  :doc "Sanyo Xstormy16 (16/32-bit instructions)")

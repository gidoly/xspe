;;;; src/isa/xstormy16/model/xstormy16.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.xstormy16)

(defmodel xstormy16
  :family xstormy16
  :isa xstormy16
  :doc "Sanyo Xstormy16 16-bit core (little-endian, 24-bit addresses)"
  :endian :little
  :features ()
  :undescribed ())

(defisa xstormy16
  :width 32
  :endian :little
  :state xstormy16
  :doc "Sanyo Xstormy16 (16/32-bit instructions)")

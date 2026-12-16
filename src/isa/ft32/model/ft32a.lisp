;;;; src/isa/ft32/model/ft32a.lisp - FTDI FT32A (FT90x) little-endian 32-bit RISC model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ft32)

(defmodel ft32a
  :family ft32
  :isa ft32
  :doc "FTDI FT32A 32-bit little-endian RISC core (FT90x MCU family)"
  :endian :little
  :features (:ft32a :ffu :bit :stream)
  :undescribed ())

(defisa ft32
  :width 32
  :endian :little
  :state ft32
  :doc "FTDI FT32 32-bit fixed-width little-endian RISC ISA")

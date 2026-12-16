;;;; src/isa/ixp/model/ixp2800.lisp - Intel IXP2800 Microengine v2 model (16 MEs).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ixp)

(define-model-family ixp)

(defmodel ixp2800
  :family ixp
  :isa ixp
  :doc "Intel IXP2800 Microengine v2 network processor (16 MEs, 8 contexts/ME, 40-bit microwords)"
  :endian :big
  :me-count 16 :contexts 8 :cs-words 4096 :gpr-per-bank 128 :gpr-per-ctx 16
  :xfer-per-bank 128 :nn-regs 128 :lmem-words 640 :cam-entries 16 :word-bits 40
  :features (:mev2 :cam :crc :lmem :nn :mul :ctx8)
  :undescribed (:no-public-encoding :pipeline-timing :hash-unit :msf-media))

(defisa ixp
  :width 40
  :endian :big
  :state ixp
  :doc "Intel IXP2400/IXP2800 Microengine v2: architectural state and semantics (:no-public-encoding)")

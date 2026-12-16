;;;; model/gc2000.lisp - Vivante GC2000/GCxxx unified shader model definition.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vivante)

(defmodel gc2000
  :family vivante
  :isa vivante
  :doc "Vivante GC2000/GCxxx 128-bit vec4 unified shader ISA (etna_viv / Mesa Etnaviv)"
  :endian :little
  :features (:gc2000 :int :f32)
  :undescribed (:tex-hw-filter :dual16))

(defisa vivante
  :width 32
  :endian :little
  :state viv-gpu
  :doc "Vivante GCxxx 128-bit (4x32-bit) little-endian unified shader ISA")

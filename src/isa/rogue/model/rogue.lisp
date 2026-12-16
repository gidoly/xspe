;;;; model/rogue.lisp - Imagination PowerVR Rogue USC model definition (upstream Mesa PCO).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rogue)

(defmodel rogue
  :family rogue
  :isa rogue
  :doc "Imagination PowerVR Rogue USC (Unified Shading Cluster) shader ISA grounded in upstream Mesa src/imagination/pco"
  :endian :little
  :features (:rogue :f32 :bitwise :ctrl :backend)
  :undescribed (:smp-hw-filter :itr-hw-persp))

(defisa rogue
  :width 32
  :endian :little
  :state rogue-usc
  :doc "PowerVR Rogue USC instruction-group shader ISA (Mesa PCO)")

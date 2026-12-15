(in-package :isa.ucom)

(defmodel ucom45
  :family ucom
  :isa ucom
  :doc "NEC uCOM-4 (uCOM-45)"
  :endian :little
  :pc-bits 10
  :prg-mask #x3FF
  :data-mask #x1F
  :dph-mask #x1
  :stack-levels 1
  :features ()
  :undescribed ())

(defisa ucom
  :width 16
  :endian :little
  :state ucom
  :doc "NEC uCOM-4 (uCOM-45)")

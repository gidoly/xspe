(in-package :isa.ucom4)

(defmodel ucom45
  :family ucom4
  :isa ucom4
  :doc "NEC uCOM-4 (uCOM-45)"
  :endian :little
  :pc-bits 10
  :prg-mask #x3FF
  :data-mask #x1F
  :dph-mask #x1
  :stack-levels 1
  :features ()
  :undescribed ())

(defisa ucom4
  :width 16
  :endian :little
  :state ucom4
  :doc "NEC uCOM-4 (uCOM-45)")

(in-package :isa.ucom)

(defmodel ucom44
  :family ucom
  :isa ucom
  :doc "NEC uCOM-4 (uCOM-44)"
  :endian :little
  :pc-bits 10
  :prg-mask #x3FF
  :data-mask #x3F
  :dph-mask #x3
  :stack-levels 1
  :features ()
  :undescribed ())

(defisa ucom
  :width 16
  :endian :little
  :state ucom
  :doc "NEC uCOM-4 (uCOM-44)")

(in-package :isa.ucom)

(defmodel ucom43
  :family ucom
  :isa ucom
  :doc "NEC uCOM-4 (uCOM-43)"
  :endian :little
  :pc-bits 11
  :prg-mask #x7FF
  :data-mask #x7F
  :dph-mask #x7
  :stack-levels 3
  :features (:ucom43 :timer :interrupt)
  :undescribed ())

(defisa ucom
  :width 16
  :endian :little
  :state ucom
  :doc "NEC uCOM-4 (uCOM-43)")

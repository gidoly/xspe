(in-package :isa.ucom4)

(defmodel ucom43
  :family ucom4
  :isa ucom4
  :doc "NEC uCOM-4 (uCOM-43)"
  :endian :little
  :pc-bits 11
  :prg-mask #x7FF
  :data-mask #x7F
  :dph-mask #x7
  :stack-levels 3
  :features (:ucom43 :timer :interrupt)
  :undescribed ())

(defisa ucom4
  :width 16
  :endian :little
  :state ucom4
  :doc "NEC uCOM-4 (uCOM-43)")

;;;; src/isa/fr/model/fr60.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

(defparameter *fr-features* '(:fr60 :delay-slot :step-div :dmov :enter-leave))

(defun fr-model-has (feat)
  "Return non-NIL if the active FR model provides FEAT."
  (not (null (member feat *fr-features*))))

(defmodel fr60
  :family fr
  :isa fr
  :doc "Fujitsu FR60 (MB91460) 32-bit big-endian RISC microcontroller"
  :endian :big
  :features (:fr60 :delay-slot :step-div :dmov :enter-leave)
  :undescribed ())

(defisa fr
  :width 16
  :endian :big
  :state fr
  :doc "Fujitsu FR / F2MC 32-bit big-endian RISC ISA (16-bit primary word + optional extensions)")

;;;; grvnv.lisp - print grvrules.lisp's plans for NVIDIA SASS from sm89.lisp's proved tiles (#3988).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)
(grv-dump-host-plans
 :nv (list :tiles #'sm89-grv-tiles :leaf-p #'sm89-float-leaf-p
           :cost #'sm89-scalar-tile-cost :operand #'sm89-operand-value
           :floats t :wide64 t :partial t)
 'define-grvnv-plans)

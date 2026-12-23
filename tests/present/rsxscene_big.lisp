;;;; rsxscene_big.lisp - a larger rsxscene.lisp for i9f_lanes.lisp and am3ddraw.lisp: 160 x 120, five tiles of the rasterizer by four.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setf (get :rsx-scene :width) 160 (get :rsx-scene :height) 120))

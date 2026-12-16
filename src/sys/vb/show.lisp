;;;; show.lisp - Virtual Boy stereo display through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vb)

(define-picture-show vb-show (vb-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF))

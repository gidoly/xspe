;;;; show.lisp - Amstrad CPC screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cpc)

(define-picture-show cpc-show (cpc-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::cpcga-screen-nodes :rows cpc-rows)

;;;; show.lisp - Apple II screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.apple2)

(define-picture-show apple2-show (apple2-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::apple2video-screen-nodes :rows a2-rows)

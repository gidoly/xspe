;;;; show.lisp - BBC Micro screen through the presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.bbcmicro)

(define-picture-show bbc-show (bbc-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::bbcvula-screen-nodes :rows bbc-rows)

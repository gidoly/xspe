;;;; show.lisp - the Mega Drive's screen through the presenter: MD-SHOW defined again for the binary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture (render.lisp) as a picture of the VDP's mode's size (320 or
;;;; 256 x 224 or 240, present.lisp's MD-SIZE), each pixel's colour and
;;;; shade as RGB (present.lisp's PIXEL-RGB), shown at 4:3 (main.lisp's video
;;;; mode).

(in-package :sys.md)

;; src/lib/picture.lisp: the presenter's picture from the pixels (#xRRGGBBAA)
(define-picture-show md-show (md-size) (x y) (logior (ash (screen-pixel x y) 8) #xFF)
  :nodes core::mdvdp-mode5-nodes :rows md-vdp-rows)

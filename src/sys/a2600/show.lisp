;;;; show.lisp - the Atari 2600 through the presenter: the TIA's frame shown.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded by the binary only (XSPE_MACHINE_MAIN), after the presenter. The frame
;;;; the TIA drew (tia.lisp) becomes a picture of the window's size
;;;; (src/present/picture.lisp), blitted to the window or, offscreen, to the image
;;;; the device layer reads back and, with --dump-frames, writes as a PPM. Each
;;;; pixel is a palette entry (pal.lisp) as #xRRGGBBAA; the window shows the rows
;;;; the frame's own lines put in it, win-height rows (tia.lisp) (README.md, a
;;;; choice: no source gives the lines a television shows). A frame that ends
;;;; early is dark below its last row: the beam never comes there.

(in-package :sys.a2600)

;; src/lib/picture.lisp: the presenter's picture from the frame's pixels, or black
(define-picture-show a2600-show (+ +win-w+ (* 65536 (win-height))) (x y) (logior (ash (tia-picture-pixel x y) 8) #xFF)
  :nodes core::tia-picture-nodes :rows tia-picture-rows)

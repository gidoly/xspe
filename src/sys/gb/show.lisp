;;;; show.lisp - the Game Boy's screen through the presenter: GB-SHOW defined again for the binary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 160 x 144 screen (ppu.lisp) as a picture of its size, each pixel's
;;;; shade or colour as RGB (present.lisp's SHADE-RGB), shown at the screen's
;;;; 10:9 shape (main.lisp's video mode); with the LCD off the screen is white.

(in-package :sys.gb)

;; the picture of src/isa/gbppu/lcd.lisp, run by the graphics chip on what each line saw (present.lisp)
(define-picture-show gb-show +screen-size+ (x y) (logior (ash (screen-pixel x y) 8) #xFF) :nodes core::gbppu-lcd-nodes :rows gb-lcd-rows)

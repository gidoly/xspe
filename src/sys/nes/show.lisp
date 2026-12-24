;;;; show.lisp - the NES's screen through the presenter: NES-SHOW defined again for the binary.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 256 x 240 screen (present.lisp's colours), shown at the pixels' aspect of
;;;; the TV standard (main.lisp's video mode).

(in-package :sys.nes)

;; src/lib/picture.lisp: the presenter's picture from the pixels (#xRRGGBBAA)
(define-picture-show nes-show +screen-size+ (x y) (logior (ash (screen-pixel x y) 8) #xFF)
  :nodes core::ppu2c02-picture-nodes :rows nes-picture-rows)

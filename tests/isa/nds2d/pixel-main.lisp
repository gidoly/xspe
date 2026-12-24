;;;; pixel-main.lisp - the judge of the 2D engine's pixel (pixel.lisp), run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :isa.nds2d)

(define-entry main "main" ()
  (fill-memories)
  (if (= (+ (ds-2d-pixel) (gba-2d-pixel)) 0) 0 1))

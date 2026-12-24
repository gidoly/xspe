;;;; loops.lisp - the DS's rules of a 2D pixel (pixel.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; What differs from pixel to pixel before the program begins: the dot's place, the objects' dot and the 3D picture's in BG.

(in-package :isa.nds2d)

(define-pixel-loops p2-loops p2 :pixel (x o-col o-prio o-kind o-alpha o-win bg) :words ((unsigned-byte 64) 32))

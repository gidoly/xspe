;;;; loops.lisp - the DS's rules of a 3D pixel (pixel.lisp) and of the passes over the picture (pass.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kit's build writes out what this defines (src/sys/nds/machine.cmake, XSPE_MACHINE_LOOPS). What PX-ROW gives a row
;;;; differs from pixel to pixel in a line that goes over more than one.

(in-package :isa.ndsgx)

(define-pixel-loops px-loops px :pixel (x y keep left len rim end-w end-z end-c end-t) :words ((unsigned-byte 64) 20))
(define-pixel-loops pass-loops pass :pixel (x y) :words ((unsigned-byte 64) 20))

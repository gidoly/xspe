;;;; loops.lisp - the GS's rules of a pixel (pixel.lisp) as loops over a line of pixels (src/core/pixelloops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The kit's build writes out what this defines (src/sys/ps2/machine.cmake, XSPE_MACHINE_LOOPS). What GS-ROW gives a row
;;;; differs from pixel to pixel in a line that goes over more than one. The three views of local memory are taken for
;;;; memories apart: GS-APART-P (line.lisp) looks at that before a primitive is drawn so.

(in-package :isa.gs)

(define-pixel-loops gs-loops gs-pixel :pixel (x y first aq ar af ew w) :words ((unsigned-byte 128) 48) :apart (vram target depth))

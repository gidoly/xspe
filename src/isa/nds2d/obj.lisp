;;;; obj.lisp - a DS 2D engine's objects on a line: what they are and the shapes. The board's E2D-DRAW-OBJECTS draws the line by
;;;; the rules of an object's pixel (objpixel.lisp, objlines.lisp) over its own copy of the engine's memories.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 128 objects of the engine's OAM, in order; at each pixel the one
;;;; with the best priority and, of those, the first in OAM shows ([GBATEK]
;;;; "DS Video OBJs", "LCD OBJ - OAM Attributes" *(unverified)*; the rules
;;;; as [SCARLETNX-NDSGPU]'s compose.comp has them, from melonDS's
;;;; GPU2D_Soft.cpp). The result is a line of o-col (15-bit colour),
;;;; o-prio (0-3, 4 none), o-kind (0 plain, 1 semi-transparent, 2 bitmap,
;;;; whose alpha + 1 is in o-alpha) and o-win (the object window covers the
;;;; pixel). On the GBA (E2D-AGB): the 1D mapping is DISPCNT bit 6
;;;; at 32 bytes a tile, there are no extended palettes and no bitmap objects
;;;; (attribute 0's mode 3 shows nothing), and in the bitmap modes tiles
;;;; 0-511 show nothing ([NBA] Sources/HW/PPU/Sprite.cc). There a transparent
;;;; pixel counts too: over a pixel that an object has taken, one of a better
;;;; priority gives it that priority, and the colour stays (Sprite.cc's Plot
;;;; *(unverified on a console)*). On the DS it changes nothing ([MELONDS]
;;;; GPU2D_Soft.cpp's DrawSpritePixel).
;;;; An object with the mosaic bit shows at each pixel what it has
;;;; at its mosaic block's first pixel. The objects take no time: the
;;;; console's limit of object pixels a line is not described.

(in-package :isa.nds2d)

(declaim (type (simple-array (unsigned-byte 8) (16)) +obj-w+ +obj-h+))
(defvar +obj-w+ (make-array 16 :element-type '(unsigned-byte 8)
                               :initial-contents '(8 16 8 8 16 32 8 8 32 32 16 8 64 64 32 8)))
(defvar +obj-h+ (make-array 16 :element-type '(unsigned-byte 8)
                               :initial-contents '(8 8 16 8 16 8 32 8 32 16 32 8 64 32 64 8)))

;;;; format.lisp - the 3D engine's seven texture formats as core formats.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; TEXIMAGE_PARAM bits 26-28 ([GBATEK] "DS 3D Texture Formats"
;;;; *(unverified)*; [SCARLETNX-NDSGPU] src/nds/gpu/vk/shaders/texture.glsl
;;;; decodes the same seven):
;;;;
;;;;   1 A3I5     8 bits: a 5-bit palette index, a 3-bit alpha
;;;;   2 4-colour 2 bits a texel, the first in the low bits; the palette base in 8-byte steps
;;;;   3 16-colour, 4 256-colour: 4 and 8 bits a texel (core's index4 and index8)
;;;;   5 4x4      blocks of 4 x 4 texels, 2 bits each (a 32-bit word a block), and for each block a
;;;;              16-bit word in texture slot 1 (its palette offset in 4-byte steps, its mode)
;;;;   6 A5I3     8 bits: a 3-bit palette index, a 5-bit alpha
;;;;   7 direct   16 bits: 5 bits R G B, bit 15 alpha (core's a1b5g5r5)
;;;;
;;;; Palette colours are 15-bit (B G R, 5 bits each). Codes #x16000 + the format number where core
;;;; has no format with the same bits; the packed formats are codecs (their texels are not whole
;;;; bytes), as core's index4 is. A texel's rule is an instruction for each (pixel.lisp, stage TEXEL; usage :raster).

(in-package :isa.ndsgx)

(defconstant +gx-format-base+ #x16000)

(deftexfmt nds-a3i5 (:code #x16001 :usage (:raster) :channels (i 0 0 a)) (8 (a 3 unorm) (i 5 uint)))
(deftexfmt nds-index2 (:code #x16002 :usage (:raster) :codec "INDEX2" :block (4 1 1)))
(deftexfmt nds-4x4 (:code #x16005 :usage (:raster) :codec "NDS4X4" :block (4 4 4)))
(deftexfmt nds-a5i3 (:code #x16006 :usage (:raster) :channels (i 0 0 a)) (8 (a 5 unorm) (i 3 uint)))

(defun gx-format-code (fmt)
  "the core format code of TEXIMAGE_PARAM's format FMT (0 none)"
  (declare (type u8 fmt))
  (case fmt
    (1 (texfmt-code nds-a3i5)) (2 (texfmt-code nds-index2)) (3 (texfmt-code index4))
    (4 (texfmt-code index8)) (5 (texfmt-code nds-4x4)) (6 (texfmt-code nds-a5i3))
    (7 (texfmt-code a1b5g5r5)) (t 0)))

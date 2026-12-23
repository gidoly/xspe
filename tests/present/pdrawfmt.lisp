;;;; pdrawfmt.lisp - minimal guest colour and vertex formats for present_pdraw.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(deftexfmt test-pdraw-r8g8b8a8 (:code #x1F200 :usage (:color) :props (:endian :little) :channels (r g b a))
  (32 (a 8 unorm) (b 8 unorm) (g 8 unorm) (r 8 unorm)))
(deftexfmt test-pdraw-vtx-f32x4 (:code #x1F201 :usage (:vertex) :props (:endian :little) :channels (x y z w))
  (32 (x 32 sfloat)) (32 (y 32 sfloat)) (32 (z 32 sfloat)) (32 (w 32 sfloat)))
(deftexfmt test-pdraw-vtx-repack8 (:code #x1F202 :usage (:vertex) :props (:endian :little) :channels (x y z w))
  (32 (y 8 unorm) (z 8 unorm) (x 8 unorm) (w 8 unorm)))

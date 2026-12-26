;;;; mtlvfmt.lisp - two guest vertex formats for present_mtl_trace and present_mtl_gpu, loaded before the Metal
;;;; presenter so that its vertex conversion knows them: four little-endian 32-bit floats, which Metal reads as they
;;;; are, and four big-endian ones, whose bytes it would have to swap.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(deftexfmt test-vtx-u8x2-le (:code #x1F022 :usage (:vertex) :channels (r g) :props (:endian :little))
  (8 (r 8 unorm)) (8 (g 8 unorm)))
(deftexfmt test-vtx-f32x4-le (:code #x1F004 :usage (:vertex) :channels (x y z w) :props (:endian :little))
  (32 (x 32 sfloat)) (32 (y 32 sfloat)) (32 (z 32 sfloat)) (32 (w 32 sfloat)))
(deftexfmt test-vtx-f32x4-be (:code #x1F014 :usage (:vertex) :channels (x y z w))
  (32 (x 32 sfloat)) (32 (y 32 sfloat)) (32 (z 32 sfloat)) (32 (w 32 sfloat)))

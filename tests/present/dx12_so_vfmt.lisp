;;;; dx12_so_vfmt.lisp - guest vertex formats for present_dx12_so_vrepack_indirect.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(deftexfmt test-so-f32x2-le (:code #x1F101 :usage (:vertex) :channels (r g) :props (:endian :little))
  (32 (r 32 sfloat)) (32 (g 32 sfloat)))
(deftexfmt test-so-f16x3-le (:code #x1F102 :usage (:vertex) :channels (r g b) :props (:endian :little))
  (16 (r 16 sfloat)) (16 (g 16 sfloat)) (16 (b 16 sfloat)))
(deftexfmt test-so-u8x4-uscaled-le (:code #x1F103 :usage (:vertex) :channels (r g b a) :props (:endian :little))
  (8 (r 8 uscaled)) (8 (g 8 uscaled)) (8 (b 8 uscaled)) (8 (a 8 uscaled)))
(deftexfmt test-so-s16x2-sscaled-le (:code #x1F104 :usage (:vertex) :channels (r g) :props (:endian :little))
  (16 (r 16 sscaled)) (16 (g 16 sscaled)))
(deftexfmt test-so-r10g10b10a2-snorm-le (:code #x1F105 :usage (:vertex) :channels (r g b a) :props (:endian :little))
  (32 (a 2 snorm) (b 10 snorm) (g 10 snorm) (r 10 snorm)))

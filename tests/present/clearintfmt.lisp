;;;; Guest colour formats for integer masked clear tests (UINT, SINT, UNORM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(deftexfmt test-r8g8b8a8-uint (:code #x100F1 :usage (:color) :props (:endian :little))
  (32 (a 8 uint) (b 8 uint) (g 8 uint) (r 8 uint)))

(deftexfmt test-r8g8b8a8-sint (:code #x100F2 :usage (:color) :props (:endian :little))
  (32 (a 8 sint) (b 8 sint) (g 8 sint) (r 8 sint)))

(deftexfmt test-r8g8b8a8-unorm (:code #x100F3 :usage (:color) :props (:endian :little))
  (32 (a 8 unorm) (b 8 unorm) (g 8 unorm) (r 8 unorm)))

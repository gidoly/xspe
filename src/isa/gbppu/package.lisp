;;;; package.lisp - the ISA.GBPPU package: the picture of the Game Boy's PPU, the Color's too.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.gbppu
  (:use :cl :core)
  (:export #:lcd #:make-lcd #:lcd-step))

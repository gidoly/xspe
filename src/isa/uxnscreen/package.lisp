;;;; package.lisp - the ISA.UXNSCREEN package: the drawing of Varvara's Screen device, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.uxnscreen
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-dst #:screen-keep #:screen-ch1 #:screen-ch2 #:screen-col #:screen-row #:screen-src
           #:screen-x #:screen-y #:screen-sx #:screen-sy #:screen-w #:screen-h #:screen-addr
           #:screen-auto-x #:screen-auto-y #:screen-dx #:screen-dy #:screen-da #:screen-left #:screen-top #:screen-wide #:screen-high
           #:paint-step #:setup-step
           #:+setup-rect+ #:+setup-after+ #:+setup-place+ #:+setup-row+ #:+setup-next+ #:+setup-done+
           #:+paint-pixel+ #:+paint-sprite+))

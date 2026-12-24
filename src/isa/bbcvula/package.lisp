;;;; package.lisp - the ISA.BBCVULA package: the Video ULA's picture, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.bbcvula
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-pens #:screen-palette #:screen-x #:screen-y #:screen-shown
           #:screen-hdisp #:screen-ma #:screen-ra #:screen-wrap #:screen-rgb #:screen-insn #:screen-step #:screen-class
           #:screen-colour #:screen-address #:+screen-steps+ #:+screen-width+ #:+screen-height+
           #:+mode0+ #:+mode1+ #:+mode2+ #:+mode4+ #:+mode5+))

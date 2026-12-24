;;;; package.lisp - the ISA.CPCGA package: the Gate Array's picture, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cpcga
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-inks #:screen-palette #:screen-x #:screen-shown #:screen-hdisp
           #:screen-ma #:screen-ra #:screen-rgb #:screen-insn #:screen-step #:screen-colour #:screen-block
           #:+screen-steps+ #:+screen-width+ #:+screen-height+))

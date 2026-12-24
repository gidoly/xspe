;;;; package.lisp - the ISA.APPLE2VIDEO package: the Apple II's picture, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.apple2video
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-chargen #:screen-palette #:screen-x #:screen-y #:screen-page
           #:screen-flash #:screen-rgb #:screen-insn #:screen-step #:screen-kind #:screen-line-address #:screen-glyph
           #:screen-colour #:screen-phase #:+screen-steps+ #:+screen-width+ #:+screen-height+
           #:+text+ #:+lores+ #:+hires+))

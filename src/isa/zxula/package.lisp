;;;; package.lisp - the ISA.ZXULA package: the picture of the ZX Spectrum's ULA, as instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.zxula
  (:use :cl :core)
  (:export #:screen #:make-screen #:screen-memory #:screen-x #:screen-y #:screen-border #:screen-flash #:screen-rgb
           #:screen-insn #:screen-step #:zx-flash #:+screen-steps+ #:+screen-width+ #:+screen-height+ #:+screen-bytes+))

;;;; package.lisp - the DEV.COPROC.SAMPLE package: instructional coprocessor device template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.coproc.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-coproc #:make-sample-coproc #:sample-coproc-reset
    #:sample-coproc-read #:sample-coproc-write))

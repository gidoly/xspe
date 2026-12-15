;;;; package.lisp - the DEV.INPUT.SAMPLE package: instructional input controller template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.input.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-input #:make-sample-input #:sample-input-reset
    #:sample-input-poll #:sample-input-read #:sample-input-write))

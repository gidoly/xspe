;;;; package.lisp - the DEV.MISC.SAMPLE package: instructional board-glue device template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.misc.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-misc #:make-sample-misc #:sample-misc-reset
    #:sample-misc-read #:sample-misc-write))

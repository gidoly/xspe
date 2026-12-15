;;;; package.lisp - the DEV.IO.SAMPLE package: instructional GPIO/UART I/O template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.io.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-io #:make-sample-io #:sample-io-reset
    #:sample-io-set-pins #:sample-io-read #:sample-io-write))

;;;; package.lisp - the DEV.BUS.SAMPLE package: instructional bus/bridge device template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.bus.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-bus #:make-sample-bus #:sample-bus-reset
    #:sample-bus-attach #:sample-bus-read #:sample-bus-write))

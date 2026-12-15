;;;; package.lisp - the DEV.NET.SAMPLE package: instructional NIC/wireless controller template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.net.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-net #:make-sample-net #:sample-net-reset
    #:sample-net-read #:sample-net-write))

;;;; package.lisp - the DEV.USB.SAMPLE package: instructional USB controller template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.usb.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-usb #:make-sample-usb #:sample-usb-reset
    #:sample-usb-read #:sample-usb-write))

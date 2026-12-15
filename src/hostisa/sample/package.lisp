;;;; package.lisp - the HOSTISA.SAMPLE package: instructional host-only binding template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :hostisa.sample
  (:use :cl :core)
  (:export
    #:sample-host-submit #:sample-host-wait #:sample-host-last-seq
    #:host-sample-submit #:host-sample-wait #:*sample-host-seq*))

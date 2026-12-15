;;;; package.lisp - the DEV.TIMER.SAMPLE package: instructional programmable timer template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.timer.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-timer #:make-sample-timer #:sample-timer-reset
    #:sample-timer-tick #:sample-timer-read #:sample-timer-write))

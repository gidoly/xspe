;;;; package.lisp - the DEV.IRQ.SAMPLE package: instructional interrupt controller template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.irq.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-irq #:make-sample-irq #:sample-irq-reset
    #:sample-irq-raise #:sample-irq-lower #:sample-irq-pending-p
    #:sample-irq-read #:sample-irq-write))

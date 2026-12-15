;;;; package.lisp - the DEV.SOC.SAMPLE package: instructional multi-block SoC template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.soc.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-soc #:make-sample-soc #:sample-soc-reset
    #:sample-soc-read #:sample-soc-write))

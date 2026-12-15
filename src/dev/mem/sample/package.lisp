;;;; package.lisp - the DEV.MEM.SAMPLE package: instructional memory controller template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.mem.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-mem #:make-sample-mem #:sample-mem-reset
    #:sample-mem-read #:sample-mem-write #:sample-mem-translate))

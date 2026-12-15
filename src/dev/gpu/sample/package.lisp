;;;; package.lisp - the DEV.GPU.SAMPLE package: instructional GPU device block template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.gpu.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-gpu #:make-sample-gpu #:sample-gpu-reset
    #:sample-gpu-read #:sample-gpu-write))

;;;; package.lisp - the DEV.STORAGE.SAMPLE package: instructional block storage controller template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-storage #:make-sample-storage #:sample-storage-reset
    #:sample-storage-read #:sample-storage-write))

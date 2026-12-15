;;;; package.lisp - the DEV.CRYPTO.SAMPLE package: instructional cryptographic engine template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.crypto.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-crypto #:make-sample-crypto #:sample-crypto-reset
    #:sample-crypto-read #:sample-crypto-write))

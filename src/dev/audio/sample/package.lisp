;;;; package.lisp - the DEV.AUDIO.SAMPLE package: instructional audio device template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.audio.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-audio #:make-sample-audio #:sample-audio-reset
    #:sample-audio-read #:sample-audio-write #:sample-audio-step))

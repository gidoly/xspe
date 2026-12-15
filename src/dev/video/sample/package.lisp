;;;; package.lisp - the DEV.VIDEO.SAMPLE package: instructional display/CRTC device template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.video.sample
  (:use :cl :core :lib :dev)
  (:export
    #:sample-video #:make-sample-video #:sample-video-reset
    #:sample-video-read #:sample-video-write #:sample-video-scanout))

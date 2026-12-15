;;;; package.lisp - the OS.SAMPLE package: instructional ISA-parametric OS/HLE layer template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.sample
  (:use :cl :core :lib)
  (:export
    #:*sample-os-stop* #:*sample-os-frames* #:*sample-os-gfx* #:*sample-os-aud-rs*
    #:sample-os-reset #:sample-os-syscall #:sample-os-service-call
    #:sample-os-audio-submit #:sample-os-gfx-present #:sample-os-hid-read
    #:sample-os-read-arg #:sample-os-write-ret))

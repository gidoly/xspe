;;;; package.lisp - the ISA.SAMPLE package: instructional ISA description template.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sample
  (:use :cl :core)
  (:export
    #:sample-cpu #:make-sample-cpu #:sample-cpu-p #:copy-sample-cpu
    #:sample-cpu-r #:sample-cpu-pc #:sample-cpu-npc #:sample-cpu-exc
    #:+exc-none+ #:+exc-illegal+ #:+exc-halt+
    #:sample-decode #:sample-execute #:sample-step #:sample-run))

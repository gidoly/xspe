;;;; src/isa/ucom/package.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ucom
  (:use :cl :core)
  (:export
   #:ucom
   #:make-ucom
   #:ucom-p
   #:copy-ucom
   #:ucom-acc
   #:ucom-dpl
   #:ucom-dph
   #:ucom-carry
   #:ucom-carry-s
   #:ucom-timer-f
   #:ucom-int-f
   #:ucom-inte-f
   #:ucom-skip
   #:ucom-pc
   #:ucom-npc
   #:ucom-prev-op
   #:ucom-stack
   #:ucom-ram
   #:ucom-port-in
   #:ucom-port-out
   #:ucom-exc
   #:ucom-stop
   #:uc-model-has
   #:uc-model-value
   #:defuc
   #:uc-encoding
   #:ucom-execute
   #:ucom-decode
   #:ucom-fetch
   #:ucom-insn-length
   #:ucom-step
   #:ucom-run
   #:ucom-start
   #:ucom-reset
   #:ucom-labels
   #:ucom-assemble
   #:ucom-emit
   #:ucom-insn-cost-units
   #:+enc-refused+))

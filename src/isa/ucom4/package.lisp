;;;; src/isa/ucom4/package.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ucom4
  (:use :cl :core)
  (:export
   #:ucom4
   #:make-ucom4
   #:ucom4-p
   #:copy-ucom4
   #:ucom4-acc
   #:ucom4-dpl
   #:ucom4-dph
   #:ucom4-carry
   #:ucom4-carry-s
   #:ucom4-timer-f
   #:ucom4-int-f
   #:ucom4-inte-f
   #:ucom4-skip
   #:ucom4-pc
   #:ucom4-npc
   #:ucom4-prev-op
   #:ucom4-stack
   #:ucom4-ram
   #:ucom4-port-in
   #:ucom4-port-out
   #:ucom4-exc
   #:ucom4-stop
   #:uc-model-has
   #:uc-model-value
   #:defuc
   #:uc-encoding
   #:ucom4-execute
   #:ucom4-decode
   #:ucom4-fetch
   #:ucom4-insn-length
   #:ucom4-step
   #:ucom4-run
   #:ucom4-start
   #:ucom4-reset
   #:ucom4-labels
   #:ucom4-assemble
   #:ucom4-emit
   #:ucom4-insn-cost-units
   #:+enc-refused+))

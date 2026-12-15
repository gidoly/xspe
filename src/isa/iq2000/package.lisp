;;;; src/isa/iq2000/package.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.iq2000
  (:use :cl :core)
  (:export
   #:iq2000
   #:make-iq2000
   #:iq2000-p
   #:copy-iq2000
   #:iq2000-gr
   #:iq2000-pc
   #:iq2000-npc
   #:iq2000-nnpc
   #:iq2000-nullify
   #:iq2000-stop
   #:iq2000-exc
   #:iq2000-faddr
   #:iq-model-has
   #:iq-model-value
   #:defiq
   #:iq-encoding
   #:iq2000-execute
   #:iq2000-decode
   #:iq2000-fetch
   #:iq2000-step
   #:iq2000-run
   #:iq2000-start
   #:iq2000-reset
   #:iq2000-labels
   #:iq2000-assemble
   #:iq2000-emit
   #:iq2000-insn-cost-units
   #:+enc-refused+))

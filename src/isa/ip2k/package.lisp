;;;; src/isa/ip2k/package.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.ip2k
  (:use :cl :core)
  (:export
   #:ip2k
   #:make-ip2k
   #:ip2k-p
   #:copy-ip2k
   #:ip2k-w
   #:ip2k-status
   #:ip2k-fr
   #:ip2k-ram
   #:ip2k-stack
   #:ip2k-sp-hw
   #:ip2k-pc
   #:ip2k-npc
   #:ip2k-skip
   #:ip2k-exc
   #:ip2k-stop
   #:ip2k-read-fr
   #:ip2k-write-fr
   #:ip2k-model-has
   #:defip2k
   #:ip2k-encoding
   #:ip2k-execute
   #:ip2k-decode
   #:ip2k-fetch
   #:ip2k-step
   #:ip2k-run
   #:ip2k-start
   #:ip2k-reset
   #:ip2k-labels
   #:ip2k-assemble
   #:ip2k-emit
   #:ip2k-insn-cost-units
   #:+enc-refused+
   #:w
   #:status))

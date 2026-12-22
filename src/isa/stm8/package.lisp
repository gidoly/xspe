;;;; package.lisp - the ISA.STM8 package: STMicroelectronics STM8 MCU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.stm8
  (:use :cl :core)
  (:export
   #:stm8-cpu
   #:make-stm8-cpu
   #:stm8-cpu-p
   #:copy-stm8-cpu
   #:stm8-cpu-a
   #:stm8-cpu-x
   #:stm8-cpu-y
   #:stm8-cpu-sp
   #:stm8-cpu-cc
   #:stm8-cpu-pc
   #:stm8-cpu-npc
   #:stm8-cpu-cycles
   #:stm8-cpu-exc
   #:stm8-cpu-stop
   #:stm8-cpu-illegal-op
   #:+cc-c+ #:+cc-z+ #:+cc-n+ #:+cc-i0+ #:+cc-h+ #:+cc-i1+ #:+cc-v+
   #:+exc-none+ #:+exc-illegal+ #:+exc-trap+ #:+exc-break+ #:+exc-halt+ #:+exc-wfi+
   #:stm8-rd8 #:stm8-rd16 #:stm8-rd24 #:stm8-wr8 #:stm8-wr16
   #:stm8-cond-p
   #:stm8-decode #:stm8-execute
   #:stm8-step #:stm8-run #:stm8-start #:stm8-reset
   #:stm8-emit8 #:stm8-emit16 #:stm8-emit24))

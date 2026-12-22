;;;; package.lisp - the ISA.SPC700 package: Sony SPC700 8-bit audio CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.spc700
  (:use :cl :core)
  (:export
    #:spc700 #:make-spc700 #:spc700-p #:copy-spc700
    #:spc700-a #:spc700-x #:spc700-y #:spc700-sp #:spc700-psw
    #:spc700-pc #:spc700-npc #:spc700-stopped
    #:spc700-cycles #:spc700-exc #:spc700-refused
    #:spc700-ya #:spc700-set-ya
    #:+psw-c+ #:+psw-z+ #:+psw-i+ #:+psw-h+ #:+psw-b+ #:+psw-p+ #:+psw-v+ #:+psw-n+
    #:+vec-brk+ #:+vec-reset+
    ;; 16-bit memory bus (bus.lisp), redefined by machines
    #:spc700-bus-read8 #:spc700-bus-write8
    ;; guest execution (exec.lisp)
    #:spc700-decode #:spc700-execute
    #:spc700-reset #:spc700-step #:spc700-run
    ;; assembler helper (asm.lisp)
    #:spc700-assemble))

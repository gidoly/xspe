;;;; package.lisp - the ISA.MCS48 package: Intel MCS-48 (8048/8049/8035/8039) MCU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.mcs48
  (:use :cl :core)
  (:export
    #:mcs48 #:make-mcs48 #:mcs48-p #:copy-mcs48
    #:mcs48-a #:mcs48-psw #:mcs48-f1 #:mcs48-pc #:mcs48-npc #:mcs48-dbf
    #:mcs48-timer #:mcs48-tprescale #:mcs48-tmode #:mcs48-tf
    #:mcs48-tirq-en #:mcs48-tirq-pend #:mcs48-irq-en #:mcs48-irq #:mcs48-in-irq
    #:mcs48-t0 #:mcs48-t1 #:mcs48-t1-last
    #:mcs48-p1 #:mcs48-p2 #:mcs48-bus #:mcs48-ram-mask #:mcs48-ram
    #:mcs48-cycles #:mcs48-exc #:mcs48-refused
    #:+psw-cy+ #:+psw-ac+ #:+psw-f0+ #:+psw-bs+ #:+psw-fixed+ #:+psw-sp-mask+
    #:+vec-reset+ #:+vec-irq+ #:+vec-timer+
    #:mcs48-ram-read #:mcs48-ram-write #:mcs48-reg-read #:mcs48-reg-write
    ;; Harvard bus callbacks (bus.lisp), redefined by machines
    #:mcs48-rom-read8 #:mcs48-xram-read8 #:mcs48-xram-write8
    #:mcs48-io-read8 #:mcs48-io-write8
    ;; guest execution (exec.lisp)
    #:mcs48-decode #:mcs48-execute
    #:mcs48-reset #:mcs48-step #:mcs48-run #:mcs48-set-t1
    ;; assembler helper (asm.lisp)
    #:mcs48-assemble))

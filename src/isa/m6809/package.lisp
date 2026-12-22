;;;; package.lisp - the ISA.M6809 package: the Motorola MC6809 CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.m6809
  (:use :cl :core)
  (:export
    #:m6809 #:make-m6809 #:m6809-p #:copy-m6809
    #:m6809-a #:m6809-b #:m6809-x #:m6809-y #:m6809-u #:m6809-s
    #:m6809-dp #:m6809-cc #:m6809-pc #:m6809-npc
    #:m6809-irq #:m6809-firq #:m6809-nmi #:m6809-nmilast #:m6809-nmi-armed
    #:m6809-cwai #:m6809-sync #:m6809-cycles #:m6809-exc #:m6809-refused
    #:m6809-d #:m6809-set-d
    #:+cc-c+ #:+cc-v+ #:+cc-z+ #:+cc-n+ #:+cc-i+ #:+cc-h+ #:+cc-f+ #:+cc-e+
    #:+vec-swi3+ #:+vec-swi2+ #:+vec-firq+ #:+vec-irq+ #:+vec-swi+ #:+vec-nmi+ #:+vec-reset+
    ;; the bus interface (bus.lisp), defined again by the machine
    #:m6809-bus-read8 #:m6809-bus-write8
    ;; the guest role (exec.lisp)
    #:m6809-decode #:m6809-execute
    #:m6809-reset #:m6809-step #:m6809-run #:m6809-step-dt #:m6809-report-stop #:m6809-step-or-fault
    ;; assembler helper (asm.lisp)
    #:m6809-assemble))

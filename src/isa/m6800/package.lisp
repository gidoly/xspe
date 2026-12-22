;;;; package.lisp - the ISA.M6800 package: the Motorola MC6800 / MC6801 / MC6803 CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.m6800
  (:use :cl :core)
  (:export
    #:m6800 #:make-m6800 #:m6800-p #:copy-m6800
    #:m6800-a #:m6800-b #:m6800-x #:m6800-sp #:m6800-cc #:m6800-pc #:m6800-npc
    #:m6800-irq #:m6800-nmi #:m6800-nmilast #:m6800-ocf #:m6800-tof #:m6800-icf #:m6800-sci
    #:m6800-wai #:m6800-cycles #:m6800-exc #:m6800-refused
    #:m6800-d #:m6800-set-d
    #:+cc-c+ #:+cc-v+ #:+cc-z+ #:+cc-n+ #:+cc-i+ #:+cc-h+ #:+cc-fixed+
    #:+vec-sci+ #:+vec-tof+ #:+vec-ocf+ #:+vec-icf+
    #:+vec-irq+ #:+vec-swi+ #:+vec-nmi+ #:+vec-reset+
    ;; the bus interface (bus.lisp), defined again by the machine
    #:m6800-bus-read8 #:m6800-bus-write8
    ;; memory helpers
    #:m6800-rd8 #:m6800-wr8 #:m6800-rd16 #:m6800-wr16
    ;; the guest role (exec.lisp)
    #:m6800-decode #:m6800-execute
    #:m6800-reset #:m6800-step #:m6800-run
    ;; assembler helper (asm.lisp)
    #:m6800-assemble))

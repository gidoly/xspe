;;;; package.lisp - the ISA.S2650 package: Signetics 2650 8-bit microprocessor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.s2650
  (:use :cl :core)
  (:export
    #:s2650 #:make-s2650 #:s2650-p #:copy-s2650
    #:s2650-reg #:s2650-psu #:s2650-psl #:s2650-pc #:s2650-npc #:s2650-ras
    #:s2650-halt #:s2650-irq #:s2650-irq-vec
    #:s2650-cycles #:s2650-exc #:s2650-refused
    #:+psu-s+ #:+psu-f+ #:+psu-ii+ #:+psu-sp-mask+
    #:+psl-cc-mask+ #:+psl-idc+ #:+psl-rs+ #:+psl-wc+ #:+psl-ovf+ #:+psl-com+ #:+psl-c+
    #:+io-ctrl+ #:+io-data+
    ;; bus & I/O callbacks (bus.lisp), redefined by machines
    #:s2650-read8 #:s2650-write8 #:s2650-io-read8 #:s2650-io-write8
    #:s2650-sense-read #:s2650-flag-write
    ;; register helpers & execution (exec.lisp)
    #:s2650-reg-read #:s2650-reg-write
    #:s2650-decode #:s2650-execute
    #:s2650-reset #:s2650-raise-irq #:s2650-step #:s2650-run
    ;; compile-time assembler (asm.lisp)
    #:s2650-assemble))

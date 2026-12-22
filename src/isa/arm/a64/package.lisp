;;;; package.lisp - the ISA.A64 package: AArch64's A64 instructions at EL0 (docs/a64-from-sail.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.a64
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:a64 #:make-a64 #:a64-p #:copy-a64 #:a64-x #:a64-v #:a64-nzcv #:a64-pc #:a64-npc #:a64-exc
    #:a64-excl-on #:a64-excl-addr #:a64-excl-size #:a64-excl-lo #:a64-excl-hi
    #:a64-tpidr #:a64-tpidrro #:a64-fpcr #:a64-fpsr #:host-a64-counter #:a64-counter #:+a64-cntfrq+
    #:+exc-none+ #:+exc-illegal+ #:+exc-syscall+ #:+exc-breakpoint+
    ;; the encodings (defa.lisp, gen/enc.lisp)
    #:defa64enc #:defa64 #:defa64w #:a64-encoding #:a64-encodings
    ;; the guest role (exec.lisp)
    #:a64-execute #:a64-decode #:a64-step #:a64-run
    ;; the a57 model's machine side (state.lisp, el.lisp, bus.lisp, sys.lisp, sreg.lisp): one A64 per core
    #:a64-reset #:a64-warm-reset #:a64-warm-req #:a64-mpidr #:a64-rvbar #:a64-irq #:a64-fiq #:a64-serror #:a64-virq #:a64-vfiq
    #:a64-wait #:a64-event #:a64-send-event #:a64-tlbi-local #:a64-tlbi-broadcast #:a64-timer-lines #:a64-el #:a64-sr #:a64-refused
    #:+exc-refused+ #:+refused-aarch32+ #:+refused-granule+ #:+refused-stage2+ #:+refused-bigend+
    #:+sr-esr-el1+ #:+sr-elr-el1+ #:+sr-esr-el3+ #:+sr-elr-el3+ #:+sr-ttbr0-el1+ #:+sr-vbar-el1+ #:+sr-far-el1+
    #:a64-bus-read8 #:a64-bus-read16 #:a64-bus-read32 #:a64-bus-read64
    #:a64-bus-write8 #:a64-bus-write16 #:a64-bus-write32 #:a64-bus-write64 #:a64-excl-global
    #:*a64-watch-va* #:*a64-watch-pa* #:*a64-watch-n* #:*a64-watch*
    ;; the host role (cost.lisp)
    #:a64-insn-cost #:a64-insn-cost-units))

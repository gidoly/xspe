;;;; package.lisp - the ISA.A64 package: AArch64's A64 instructions at EL0 (docs/a64-from-sail.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.a64
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:a64 #:make-a64 #:a64-p #:copy-a64 #:a64-x #:a64-v #:a64-nzcv #:a64-pc #:a64-npc #:a64-exc
    #:a64-excl-on #:a64-excl-addr #:a64-excl-size #:a64-excl-lo #:a64-excl-hi
    #:a64-tpidr #:a64-tpidrro #:a64-fpcr #:a64-fpsr #:host-a64-counter #:a64-counter #:+a64-cntfrq+
    #:a64-stack-neg-lo #:a64-stack-neg-size
    #:+exc-none+ #:+exc-illegal+ #:+exc-syscall+ #:+exc-breakpoint+
    ;; the encodings (defa.lisp, gen/enc.lisp)
    #:defa64enc #:defa64 #:defa64w #:a64-encoding #:a64-encodings
    ;; the guest role (exec.lisp)
    #:a64-execute #:a64-decode #:a64-step #:a64-run #:a64-run-plain
    ;; the a57 model's machine side (state.lisp, el.lisp, bus.lisp, sys.lisp, sreg.lisp): one A64 per core
    #:a64-reset #:a64-warm-reset #:a64-warm-req #:a64-mpidr #:a64-rvbar #:a64-irq #:a64-fiq #:a64-serror #:a64-virq #:a64-vfiq
    #:a64-wait #:a64-event #:a64-send-event #:a64-timer-lines #:a64-timer-gen #:a64-el #:a64-sr #:a64-refused
    #:+exc-refused+ #:+refused-aarch32+ #:+refused-granule+ #:+refused-stage2+ #:+refused-bigend+
    #:+sr-esr-el1+ #:+sr-elr-el1+ #:+sr-esr-el3+ #:+sr-elr-el3+ #:+sr-ttbr0-el1+ #:+sr-vbar-el1+ #:+sr-far-el1+
    #:a64-bus-read8 #:a64-bus-read16 #:a64-bus-read32 #:a64-bus-read64
    #:a64-bus-write8 #:a64-bus-write16 #:a64-bus-write32 #:a64-bus-write64
    #:a64-bus-fetch-direct-p #:a64-fetch-flush-all
    #:a64-bus-data-direct-p #:a64-data-flush-all #:a64-store-pages-forget #:a64-code-page-p #:*a64-pages-gen* #:a64-data-write-flush-all #:a64-excl-set #:a64-excl-clear #:*a64-excl-mask*
    #:a64-tlb-flush #:a64-tlb-switch #:a64-tlb-flush-others #:*a64-map-gen* #:a64-tlb-flush-asid #:a64-tlb-flush-asid-others #:a64-asid #:*a64-asid-gen* #:*a64-upper-ng* #:a64-upper-ng-note
    #:a64-link-ctx #:a64-mmu-gen #:a64-fetch-pa #:a64-fp-trap #:+xl-fault+
    #:a64-interrupt-due-p #:a64-code-changed #:a64-code-written #:a64-rec-burst #:*a64-code-watch*
    #:*a64-watch-va* #:*a64-watch-pa* #:*a64-watch-n* #:*a64-watch*
    ;; the host role + GCC AArch64 -mcpu= fallback models (cost.lisp)
    #:a64-insn-cost #:a64-insn-cost-units
    #:a64-a53 #:a64-a73 #:a64-oryon-perf #:a64-oryon-prime
    #:a64-generic-gcc #:a64-cortex-a34-gcc #:a64-cortex-a35-gcc #:a64-cortex-a53-gcc
    #:a64-cortex-a55-gcc #:a64-cortex-a510-gcc #:a64-cortex-a520-gcc #:a64-cortex-r82-gcc
    #:a64-cortex-a57-gcc #:a64-cortex-a65-gcc #:a64-cortex-a72-gcc #:a64-cortex-a73-gcc
    #:a64-cortex-a75-gcc #:a64-cortex-a76-gcc #:a64-cortex-a77-gcc #:a64-cortex-a78-gcc
    #:a64-cortex-a78c-gcc #:a64-cortex-a710-gcc #:a64-cortex-a715-gcc #:a64-cortex-a720-gcc
    #:a64-cortex-a725-gcc
    #:a64-cortex-x1-gcc #:a64-cortex-x2-gcc #:a64-cortex-x3-gcc #:a64-cortex-x4-gcc
    #:a64-cortex-x925-gcc
    #:a64-neoverse-e1-gcc #:a64-neoverse-n1-gcc #:a64-neoverse-n2-gcc #:a64-neoverse-n3-gcc
    #:a64-neoverse-v1-gcc #:a64-neoverse-v2-gcc #:a64-neoverse-v3-gcc #:a64-neoverse-v3ae-gcc
    #:a64-apple-a12-gcc #:a64-apple-m1-gcc #:a64-apple-m2-gcc #:a64-apple-m3-gcc #:a64-apple-m4-gcc
    #:a64-ampere1-gcc #:a64-ampere1a-gcc #:a64-ampere1b-gcc
    #:a64-grace-gcc #:a64-olympus-gcc
    #:a64-falkor-gcc #:a64-saphira-gcc #:a64-oryon-1-gcc #:a64-xgene1-gcc
    #:a64-thunderx-gcc #:a64-thunderx2t99-gcc #:a64-thunderx3t110-gcc #:a64-octeontx2-gcc
    #:a64-a64fx-gcc #:a64-fujitsu-monaka-gcc
    #:a64-exynos-m1-gcc #:a64-exynos-m3-gcc #:a64-exynos-m4-gcc #:a64-exynos-m5-gcc
    #:a64-tsv110-gcc #:a64-emag-gcc #:a64-cobalt-100-gcc #:a64-demeter-gcc))

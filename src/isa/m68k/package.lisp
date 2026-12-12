;;;; package.lisp - the ISA.M68K package: the Motorola 680x0 family on one description; its state contract.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.m68k
  (:use :cl :core)
  (:export
    ;; CPU models (model.lisp, model/*.lisp)
    #:m68k-models #:m68k-model-isa #:with-m68k-model
    #:m68000 #:m68008 #:m68010 #:m68ec020 #:m68020 #:m68ec030 #:m68030
    #:m68ec040 #:m68lc040 #:m68040 #:m68ec060 #:m68lc060 #:m68060 #:cpu32 #:scc68070
    ;; the state (state.lisp): one struct for every model
    #:m68k #:make-m68k #:m68k-p #:copy-m68k
    #:m68k-d #:m68k-a #:m68k-usp #:m68k-isp #:m68k-msp #:m68k-sr #:m68k-pc #:m68k-npc #:m68k-ir
    #:m68k-vbr #:m68k-sfc #:m68k-dfc #:m68k-cacr #:m68k-caar #:m68k-exc #:m68k-faddr #:m68k-fssw
    #:m68k-stop #:m68k-irq #:m68k-ivec #:m68k-ppc #:m68k-irqlast #:m68k-resets #:m68k-refused
    #:m68k-fp #:m68k-fpcr #:m68k-fpsr #:m68k-fpiar
    #:m68k-tc #:m68k-crp #:m68k-srp #:m68k-drp #:m68k-tt0 #:m68k-tt1 #:m68k-mmusr
    #:m68k-pcsr #:m68k-cal #:m68k-val #:m68k-scc #:m68k-ac #:m68k-bad #:m68k-bac #:m68k-pstate
    #:m68k-urp #:m68k-itt0 #:m68k-itt1 #:m68k-dtt0 #:m68k-dtt1 #:m68k-pcr #:m68k-buscr
    ;; the encodings (defm68k.lisp, gen/opcodes.lisp)
    #:defm68kenc #:defm68k #:m68k-encoding #:m68k-encodings
    ;; the guest role (exec.lisp, exc.lisp, asm.lisp), per model: m68000-step, m68040-run ...
    #:m68k-reset #:m68k-report-stop #:m68k-step-or-fault #:m68k-assemble #:m68k-load-program
    #:+ivec-autovector+ #:+ivec-spurious+ #:+ivec-uninitialized+
    ;; a machine's bus (bus.lisp, XSPE_M68K_BUS), defined again by the machine
    #:m68k-bus-read8 #:m68k-bus-read16 #:m68k-bus-read32 #:m68k-bus-write8 #:m68k-bus-write16 #:m68k-bus-write32
    #:m68k-bus-peek16 #:m68k-bus-iack
    ;; the host role (enc.lisp, cost.lisp)
    #:m68k-encoder-name #:m68k-emit16 #:m68k-insn-cost #:m68k-insn-cost-units))

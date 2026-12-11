;;;; package.lisp - the ISA.SM86 package: NVIDIA Ampere (SM86) shader instructions (docs/a64-from-sail.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sm86
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:sm86 #:make-sm86 #:sm86-p #:copy-sm86 #:sm86-r #:sm86-pr #:sm86-local #:sm86-lane #:+warp+
    #:sm86-warp #:make-sm86-warp #:sm86-warp-lanes #:sm86-warp-mask #:sm86-warp-pc #:sm86-warp-exc
    #:*sm86-ur* #:*sm86-up* #:*sm86-cb* #:*sm86-shared*
    #:sm86-pc #:sm86-npc #:sm86-done #:sm86-killed #:sm86-exc #:sm86-ain #:sm86-aout #:sm86-sv
    #:+exc-none+ #:+exc-illegal+ #:+exc-refused+ #:+attr-words+
    ;; the encodings (defsm.lisp, gen/enc.lisp)
    #:defsm86enc #:defsm86 #:sm86-encoding #:sm86-encodings #:defsm86-alu #:*sm86-uniform-guarded*
    ;; the guest role (exec.lisp)
    #:sm86-execute #:sm86-decode #:sm86-guard #:sm86-uniform-guard-p
    #:sm86-lane-step #:sm86-warp-start #:sm86-warp-step #:sm86-warp-run
    ;; the assembler (asm.lisp)
    #:sm86-assemble #:sm86-program #:sm86-disassemble
    ;; host interface, modifier sets, handle tracking and SPH v4 (host.lisp)
    #:*sm86-modifier-sets*
    #:sm86-btag-make #:sm86-btag-mode #:sm86-btag-op #:sm86-btag-bank1 #:sm86-btag-off1
    #:sm86-btag-bank2 #:sm86-btag-off2 #:sm86-btag-imm #:sm86-track-handle
    #:+sph4-words+ #:+sph-type-vtg+ #:+sph-type-ps+
    #:+sph4-refused-output+ #:+sph4-refused-input+ #:+sph4-refused-interp+
    #:+sph4-refused-type+ #:+sph4-refused-room+ #:*sm86-sph4-refused*
    #:sm86-sph4-input #:sm86-sph4-output #:sm86-sph4-dual #:sm86-sph4-iface
    ;; scheduling cost model (cost/sm86.lisp, cost.lisp)
    #:sm86-sass #:sm86-mnemonic-base #:sm86-op-class #:sm86-op-pipe
    #:sm86-insn-cost #:sm86-pair-latency))

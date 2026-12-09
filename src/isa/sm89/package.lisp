;;;; package.lisp - the ISA.SM89 package: NVIDIA Ada Lovelace (SM89) shader instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.sm89
  (:use :cl :core)
  (:export
    ;; the state (state.lisp)
    #:sm89 #:make-sm89 #:sm89-p #:copy-sm89 #:sm89-r #:sm89-pr #:sm89-local #:sm89-lane #:+warp+
    #:sm89-warp #:make-sm89-warp #:sm89-warp-lanes #:sm89-warp-mask #:sm89-warp-pc #:sm89-warp-exc
    #:sm89-warp-diverged
    #:*sm89-ur* #:*sm89-up* #:*sm89-cb* #:*sm89-shared*
    #:sm89-pc #:sm89-npc #:sm89-exc #:sm89-done #:sm89-killed #:sm89-ain #:sm89-aout #:sm89-sv
    #:+exc-none+ #:+exc-illegal+ #:+exc-refused+ #:+attr-words+
    ;; scheduling control-code bits 105..125 (state.lisp)
    #:sm89-ctrl-stall #:sm89-ctrl-yield #:sm89-ctrl-wr-bar #:sm89-ctrl-rd-bar
    #:sm89-ctrl-wait-mask #:sm89-ctrl-reuse #:sm89-ctrl-pack
    ;; the encodings (defsm.lisp, gen/enc.lisp)
    #:defsm89enc #:defsm89 #:sm89-encoding #:sm89-encodings #:sm89-alu-encodings
    #:defsm89-alu #:*sm89-uniform-guarded*
    ;; the guest role (exec.lisp)
    #:sm89-execute #:sm89-decode #:sm89-lane-step #:sm89-warp-step #:sm89-warp-run
    ;; the assembler (asm.lisp)
    #:sm89-assemble #:sm89-program #:sm89-disassemble
    ;; the host role runtime emitter (enc.lisp)
    #:sm89-encoder-name #:sm89-set-ctrl #:sm89-with-ctrl #:sm89-emit128 #:sm89-emit128-ctrl
    #:sm89-module #:make-sm89-module #:sm89m-words #:sm89m-count #:sm89m-next-reg #:sm89m-next-pred #:sm89m-overflow
    #:sm89-alloc-reg #:sm89-alloc-pred #:sm89-push-word #:sm89-push-word-ctrl
    #:sm89-module-bytes #:sm89-module-words #:sm89-encode-word
    ;; scheduling cost model (cost/sm89.lisp, cost.lisp)
    #:sm89-sass #:sm89-mnemonic-base #:sm89-op-class #:sm89-op-pipe
    #:sm89-insn-cost #:sm89-insn-cost-units #:sm89-pair-latency))

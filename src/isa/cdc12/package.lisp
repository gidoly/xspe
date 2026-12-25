;;;; package.lisp - the ISA.CDC12 package: CDC's 12-bit line (the 160, the 160-A, the 6000 and Cyber 170 PPs) on one description; its state contract.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cdc12
  (:use :cl :core)
  ;; one's complement as this machine's adder does it, not core's of the same name (core/non2c.lisp)
  (:shadow #:oc-add #:oc-sub)
  (:export
    ;; CPU models (model.lisp, model/*.lisp)
    #:cdc12-models #:cdc12-model-isa #:with-cdc12-model #:cdc12-model-prop
    #:cdc160 #:cdc160a #:pp6000 #:pp170
    ;; the state (state.lisp): one struct for every model
    #:cdc12 #:make-cdc12 #:cdc12-p #:copy-cdc12
    #:cdc12-r #:cdc12-pc #:cdc12-npc #:cdc12-bank #:cdc12-ber #:cdc12-bxr #:cdc12-sw #:cdc12-m
    #:cdc12-stop #:cdc12-wait #:cdc12-exc #:cdc12-refused #:cdc12-id
    #:+ra+ #:+stop-run+ #:+stop-err+ #:+stop-hlt+ #:+stop-sel+ #:+stop-switch+
    #:+bank-r+ #:+bank-d+ #:+bank-i+ #:+bank-b+
    ;; the encodings (ops.lisp)
    #:cdc12-encodings #:cdc12-encoding #:cdc12-words #:cdc12-cycles
    ;; a machine's devices (io.lisp, XSPE_CDC12_IO), defined again by the machine
    #:cdc12-cm-read #:cdc12-cm-write #:cdc12-chan-active #:cdc12-chan-full #:cdc12-chan-activate
    #:cdc12-chan-disconnect #:cdc12-chan-function #:cdc12-chan-in #:cdc12-chan-out
    #:cdc12-exchange #:cdc12-cp-address
    #:cdc12-io-function #:cdc12-io-in #:cdc12-io-out
    ;; the guest role (exec.lisp, asm.lisp), per model: cdc160-step, pp6000-run ...
    #:cdc12-assemble #:cdc12-peek #:cdc12-poke
    ;; the host role (enc.lisp, cost.lisp)
    #:cdc12-encoder-name #:cdc12-insn-cost-units))

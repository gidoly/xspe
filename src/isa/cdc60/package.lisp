;;;; package.lisp - the ISA.CDC60 package: the 60-bit central processor of the 6000 series, the 7600 and the Cyber 170 on one description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cdc60
  (:use :cl :core)
  ;; one's complement as this machine's adder does it, not core's of the same name (core/non2c.lisp)
  (:shadow #:oc-add #:oc-sub)
  (:export
    ;; models (model.lisp, model/*.lisp)
    #:cdc60-models #:cdc60-model-isa #:with-cdc60-model #:cdc60-model-prop #:cdc60-model-has
    #:cdc6600 #:cdc7600 #:cyber173 #:cyber175 #:cyber865
    ;; the state (state.lisp)
    #:cdc60 #:make-cdc60 #:copy-cdc60
    #:cdc60-x #:cdc60-a #:cdc60-b #:cdc60-pc #:cdc60-npc #:cdc60-word #:cdc60-ra #:cdc60-fl
    #:cdc60-rae #:cdc60-fle #:cdc60-em #:cdc60-ma #:cdc60-spare #:cdc60-mf #:cdc60-stop #:cdc60-exitc
    #:cdc60-exc #:cdc60-refused #:cdc60-cmwords #:cdc60-clock
    #:+stop-run+ #:+stop-ps+ #:+stop-error+
    ;; the encodings (ops.lisp)
    #:cdc60-encodings #:cdc60-encoding #:cdc60-parcels #:cdc60-cycles
    ;; the floating point (float.lisp), the step's helpers
    #:cdc60-fadd #:cdc60-fmul #:cdc60-fdiv #:cdc60-normalize #:cdc60-pack #:cdc60-unpack
    ;; a machine's devices (io.lisp, XSPE_CDC60_IO)
    #:cdc60-ecs-block #:cdc60-ecs-word
    ;; the exchange jump (exec.lisp)
    #:cdc60-exchange
    ;; the guest role, per model: cdc6600-step, cyber865-run ...
    #:cdc60-assemble #:cdc60-cm #:cdc60-set-cm
    ;; the host role (enc.lisp, cost.lisp)
    #:cdc60-encoder-name #:cdc60-insn-cost-units))

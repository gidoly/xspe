;;;; package.lisp - the ISA.DXBC package: DXBC SM 5.0/5.1 shader ISA, semantics, cost, emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.dxbc
  (:use :cl :core)
  (:export
    #:defdxbc #:dxbc-eval #:dxbc-sem-lambda #:define-dxbc-fn
    #:dxbc-type #:dxbc-type-bits #:dxbc-comp
    #:dxbc-find-inst #:dxbc-inst-list
    #:dxbc-either #:dxbc-ulp #:dxbc-inexact
    #:*dxbc-fenv* #:*dxbc-default-fenv* #:*dxbc-inst-list*
    #:dxbc-op-class #:dxbc-op-cost #:dxbc-op-cost-units
    #:dxbc-version-token #:dxbc-version-major #:dxbc-version-minor #:dxbc-version-type
    #:dxbc-opcode-token #:dxbc-opcode-of #:dxbc-insn-length-of
    #:dxbc-insn-sat-p #:dxbc-insn-nz-p #:dxbc-insn-ext-p
    #:dxbc-swizzle #:dxbc-swizzle-comp #:dxbc-operand-token #:dxbc-opmod-token
    #:dxbc-space-read #:dxbc-space-write #:dxbc-barrier))

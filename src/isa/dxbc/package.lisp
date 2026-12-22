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
    #:dxbc-decoded #:make-dxbc-decoded #:dxbcd-r #:dxbc-decode-stream #:dxbc-decode-container
    #:dxbc-module #:make-dxbc-module #:dxbc-finish #:dxbc-bytes
    #:dxbc-const-u32 #:dxbc-const-f32
    #:dxbc-emit-uav-load #:dxbc-emit-uav-store #:dxbc-emit-inst
    #:dxbc-emit-op1 #:dxbc-emit-op2 #:dxbc-emit-op3 #:dxbc-emit-op4
    #:dxbc-emit-dual1 #:dxbc-emit-dual2 #:dxbc-emit-ret
    #:dxbc-space-read #:dxbc-space-write #:dxbc-barrier
    #:dxbc-cf-reset #:dxbc-cf-active-p #:dxbc-cf-if #:dxbc-cf-else #:dxbc-cf-endif
    #:dxbc-cf-loop #:dxbc-cf-endloop #:dxbc-cf-break #:dxbc-cf-continue #:dxbc-cf-ret
    #:dxbc-decls-reset #:dxbc-decl-record #:dxbc-decl-get
    #:dxbc #:dxbc-decode #:dxbc-execute))

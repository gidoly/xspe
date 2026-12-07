;;;; package.lisp - the ISA.DXIL package: DXIL shader ISA, semantics, cost, bitcode emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.dxil
  (:use :cl :core)
  (:export
    #:defdxil #:dxil-eval #:dxil-sem-lambda #:define-dxil-fn
    #:dxil-type #:dxil-type-bits #:dxil-comp #:dxil-llvm-type
    #:dxil-find-inst #:dxil-inst-list
    #:dxil-either #:dxil-ulp #:dxil-inexact
    #:*dxil-fenv* #:*dxil-default-fenv* #:*dxil-inst-list*
    #:dxil-op-class #:dxil-op-cost #:dxil-op-cost-units
    #:dxil-module #:make-dxil-module #:dxil-finish #:dxil-bytes
    #:dxm-out #:dxm-out-len #:dxm-stage
    #:+dxil-stage-cs+ #:+dxil-stage-vs+ #:+dxil-stage-ps+
    #:+dxil-sem-texcoord+ #:+dxil-sem-sv-position+ #:+dxil-sem-color+ #:+dxil-sem-sv-target+
    #:dxil-init-stage #:dxil-add-sig-in #:dxil-add-sig-out #:dxil-set-viewid
    #:dxil-emit-load-input #:dxil-emit-store-output
    #:dxil-const-i32 #:dxil-const-f32 #:dxil-const-i1 #:dxil-const-i8 #:dxil-const-i64
    #:dxil-emit-uav-load #:dxil-emit-uav-store #:dxil-emit-inst
    #:dxil-emit-binop #:dxil-emit-cmp2 #:dxil-emit-select #:dxil-emit-cast
    #:dxil-space-read #:dxil-space-write #:dxil-barrier))

;;;; package.lisp - the ISA.CUDA package: compound CUDA/PTX ISA: grammar, semantics, ROPs, cost, emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cuda
  (:use :cl :core)
  (:export
    #:defcuda #:cuda-eval #:cuda-sem-lambda #:define-cuda-fn
    #:cuda-type #:cuda-type-bits #:cuda-comp #:cuda-ptx-type
    #:cuda-find-inst #:cuda-inst-list #:cuda-space-code #:cuda-cmp-code #:cuda-rnd-code
    #:cuda-either #:cuda-ulp #:cuda-inexact
    #:*cuda-fenv* #:*cuda-default-fenv* #:*cuda-inst-list*
    #:cuda-op-class #:cuda-op-cost #:cuda-op-cost-units
    #:cuda-module #:make-cuda-module #:cuda-emit-header #:cuda-emit-entry-begin #:cuda-emit-entry-end
    #:cuda-emit-reg #:cuda-emit-inst #:cuda-emit-op #:cuda-finish #:cuda-module-text
    #:*cuda-combinations* #:cuda-combination-valid-p #:cuda-combination-roles
    #:cuda-rop-depth-test #:cuda-rop-stencil-op #:cuda-rop-logic-op #:cuda-rop-color-mask
    #:cuda-rop-plan
    #:cuda-state #:make-cuda-state #:cuda-r #:cuda-p #:cuda-exc
    #:cuda-opcode #:cuda-encode-word #:cuda-decode #:cuda-execute))

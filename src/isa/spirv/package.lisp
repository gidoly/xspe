;;;; package.lisp - the ISA.SPIRV package: host target SPIR-V: encodings, semantics, module builder.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.spirv
  (:use :cl :core)
  (:export
    #:defspv #:spv-reference #:spv-eval #:spv-sem-lambda #:spv-module #:spv-op #:spv-op-in #:spv-open #:spv-close
    #:spv-finish #:spv-opt-values #:spv-ssbo-ptr-type #:spv-ssbo-var #:spv-clamped-load #:spv-priv-array-var #:spv-const-array-var
    #:spv-state #:make-spv-state #:spvst-r #:spvst-p #:spvst-width #:spvst-pc #:spvst-npc #:spvst-exc
    #:spv-decode #:spv-glsl450-decode #:spv-encode-header
    #:spv-decorate-slot #:spv-stage-exec-model #:spv-gs-in-prim-verts #:spv-emit-gs-modes
    #:spv-emit-entry-point #:spv-emit-stage-caps #:spv-emit-float-controls #:spv-emit-ballot-word
    #:spv-gs-emit-vertex #:spv-gs-end-primitive))

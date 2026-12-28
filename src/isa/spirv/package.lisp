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
    #:spv-emit-entry-point #:spv-emit-entry-point-14 #:spv-emit-stage-modes #:spv-emit-stage-caps
    #:spv-emit-float-controls #:spv-emit-ballot-word #:spv-gs-emit-vertex #:spv-gs-end-primitive
    #:spv-emit-bar-red #:spv-emit-tess-modes #:spv-emit-tess-barrier #:spv-tess-var #:spv-tess-load-f32 #:spv-tess-store-f32
    #:spv-pv-kind-p #:spv-pv-member #:spv-per-vertex-block #:spv-tess-slot-load #:spv-tess-slot-store #:spv-emit-tess-psize-cap #:spv-clip-var
    #:spv-emit-shfl #:spv-emit-raster-load #:spv-emit-raster-store #:spv-emit-srem #:spv-tcs-inv-var
    #:spv-mesh-out-var #:spv-mesh-indices-var #:spv-task-payload-var
    #:spv-mesh-emit-store #:spv-mesh-emit-prim #:spv-mesh-emit-set-counts #:spv-task-emit-mesh))

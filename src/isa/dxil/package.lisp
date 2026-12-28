;;;; package.lisp - the ISA.DXIL package: DXIL shader ISA, semantics, cost, bitcode emitter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.dxil
  (:use :cl :core)
  (:export
    #:defdxil #:dxil-eval #:dxil-sem-lambda #:define-dxil-fn
    #:dxil-type #:dxil-type-bits #:dxil-comp #:dxil-llvm-type
    #:dxil-find-inst #:dxil-inst-list #:dxil-decode #:dxil-encode-key #:dxil-inst-key
    #:dxil-either #:dxil-ulp #:dxil-inexact
    #:*dxil-fenv* #:*dxil-default-fenv* #:*dxil-inst-list*
    #:dxil-op-class #:dxil-op-cost #:dxil-op-cost-units
    #:dxil-module #:make-dxil-module #:dxil-finish #:dxil-finish-stage #:dxil-bytes
    #:dxm-out #:dxm-out-len #:dxm-stage #:dxm-overflow #:dxm-viewid-vals #:dxm-term-n
    #:+dxil-stage-cs+ #:+dxil-stage-vs+ #:+dxil-stage-ps+ #:+dxil-stage-gs+ #:+dxil-stage-as+ #:+dxil-stage-ms+ #:+dxil-stage-hs+ #:+dxil-stage-ds+
    #:dxil-stage-of-gfx
    #:+dxil-sem-texcoord+ #:+dxil-sem-sv-position+ #:+dxil-sem-color+ #:+dxil-sem-sv-target+
    #:+dxil-sem-sv-depth+ #:+dxil-sem-sv-isfrontface+ #:+dxil-sem-sv-clipdistance+
    #:+dxil-sem-psize+ #:+dxil-sem-sv-vertexid+ #:+dxil-sem-sv-instanceid+
    #:+dxil-sem-sv-rtarrayindex+ #:+dxil-sem-sv-viewportindex+ #:+dxil-sem-sv-primitiveid+ #:+dxil-sem-sv-cullprimitive+
    #:+dxil-sem-sv-tessfactor+ #:+dxil-sem-sv-insidetessfactor+
    #:+dxil-res-srv+ #:+dxil-res-uav+ #:+dxil-res-cbv+ #:+dxil-res-smp+
    #:+dxil-shape-tex1d+ #:+dxil-shape-tex2d+ #:+dxil-shape-tex3d+ #:+dxil-shape-texcube+
    #:+dxil-shape-tex2darray+ #:+dxil-shape-texcubearray+
    #:+ty-i1+ #:+ty-i8+ #:+ty-i32+ #:+ty-i64+ #:+ty-f32+ #:+ty-f64+ #:+ty-f32-ptr+ #:+ty-i32-ptr+
    #:+dxil-cty-default+ #:+dxil-cty-f32+ #:+dxil-cty-u32+ #:+dxil-cty-i32+
    #:+dxil-elem-f32+ #:+dxil-elem-i32+ #:+dxil-elem-u32+
    #:dxil-init-stage #:dxil-set-gs-props #:dxil-set-mesh-props #:dxil-set-tess-props #:dxil-begin-pcf
    #:dxil-add-sig-in #:dxil-add-sig-out #:dxil-add-sig-prim #:dxil-add-sig-pc
    #:dxil-set-uses-i64 #:dxil-set-uses-f64 #:dxil-set-uses-f64-ext #:dxil-set-uses-tex-uav-load
    #:dxil-set-sig-in-cty #:dxil-set-sig-out-cty #:dxil-set-viewid #:dxil-set-viewid-arr #:dxil-setup-viewid-full #:dxil-setup-viewid-mesh
    #:dxil-setup-gfx-sigs-iface #:dxil-setup-gfx-sigs #:dxil-setup-mesh-sigs
    #:dxil-tex-cty #:dxil-sig-interp #:dxil-sample-shape
    #:dxil-add-res #:dxil-emit-create-handle #:dxil-emit-cbuf-load
    #:dxil-emit-sample #:dxil-emit-sample-bias #:dxil-emit-sample-level
    #:dxil-emit-sample-grad #:dxil-emit-sample-cmp #:dxil-emit-sample-cmplz
    #:dxil-emit-texture-load #:dxil-emit-texture-load-i32 #:dxil-emit-texture-store #:dxil-emit-texture-store-i32 #:dxil-emit-get-dimensions #:dxil-emit-calculate-lod
    #:dxil-emit-texture-gather #:dxil-emit-texture-gather-i32 #:dxil-emit-texture-gather-cmp
    #:dxil-emit-discard #:dxil-emit-derivx #:dxil-emit-derivy
    #:dxil-emit-sample-index #:dxil-emit-wave-get-lane-index #:dxil-emit-quad-read-lane-at #:dxil-emit-quad-op
    #:dxil-emit-load-input #:dxil-emit-load-input-i32 #:dxil-emit-load-input-v #:dxil-emit-load-input-i32-v
    #:dxil-emit-store-output #:dxil-emit-store-output-i32
    #:dxil-emit-emit-stream #:dxil-emit-cut-stream #:dxil-emit-emit-then-cut-stream
    #:dxil-emit-gs-instance-id #:dxil-emit-primitive-id
    #:dxil-emit-set-mesh-counts #:dxil-emit-mesh-indices #:dxil-emit-store-vert-out
    #:dxil-emit-store-prim-out #:dxil-emit-store-prim-out-i32 #:dxil-emit-dispatch-mesh
    #:dxil-emit-load-ocp #:dxil-emit-load-patch-const #:dxil-emit-domain-loc
    #:dxil-emit-store-patch-const #:dxil-emit-out-cp-id
    #:dxil-emit-shfl-sub32 #:dxil-emit-cbank-dyn #:dxil-emit-tex-int-coord
    #:dxil-emit-res-handles #:dxil-emit-sample-tex
    #:dxil-emit-alloca #:dxil-emit-alloca-local #:dxil-emit-gep-local #:dxil-emit-gep-lds #:dxil-emit-load #:dxil-emit-store
    #:dxil-emit-wave-readlane #:dxil-emit-wave-active-ballot #:dxil-emit-wave-ballot-word
    #:dxil-emit-br #:dxil-emit-br-cond #:dxil-emit-ret-void #:dxil-begin-block
    #:dxil-patch-arg
    #:dxil-emit-extractval #:dxil-emit-dxop1
    #:dxil-const-i32 #:dxil-const-f32 #:dxil-const-f64 #:dxil-const-i1 #:dxil-const-i8 #:dxil-const-i64 #:dxil-const-undef
    #:dxil-emit-i64-to-f64 #:dxil-emit-f64-to-i64 #:dxil-emit-f64-fma #:dxil-emit-f64-minmax #:dxil-emit-f64-round #:dxil-emit-f64-sqrt
    #:dxil-emit-uav-load #:dxil-emit-uav-load-vref #:dxil-emit-uav-load-handle
    #:dxil-emit-uav-store #:dxil-emit-uav-store-vref #:dxil-emit-uav-store-handle
    #:dxil-emit-barrier #:dxil-emit-atomicrmw #:dxil-emit-bar-red
    #:dxil-reemit-pcf-allocas #:dxil-tess-pc-row-ok-p #:dxil-emit-tess-op #:dxil-emit-input-op
    #:dxil-emit-atomic-binop #:dxil-emit-tex-atomic-binop #:dxil-emit-atomic-cas #:dxil-emit-lds-atomic-binop #:dxil-emit-lds-atomic-cas
    #:dxil-emit-thread-id #:dxil-emit-group-id #:dxil-emit-thread-id-in-group
    #:dxil-emit-inst
    #:dxil-emit-binop #:dxil-emit-cmp2 #:dxil-emit-select #:dxil-emit-cast
    #:dxil-space-read #:dxil-space-write #:dxil-barrier
    #:*dxil-quad-lane* #:*dxil-quad-vals* #:dxil-quad-deriv
    #:*dxil-inputs* #:*dxil-outputs* #:*dxil-discarded*
    #:*dxil-thread-id* #:*dxil-group-id* #:*dxil-group-thread-id* #:*dxil-flat-thread-id*
    #:*dxil-tex-dims* #:*dxil-texels*
    #:dxil-pack-v4 #:dxil-lane32 #:dxil-tex-set-dims #:dxil-tex-set-texel))

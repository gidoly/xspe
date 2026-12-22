;;;; package.lisp - the ISA.AIR package: Apple Metal IR (AIR 2.9) and MTLB container.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.air
  (:use :cl :core)
  (:export
    ;; semantics (sem.lisp, int.lisp, flt.lisp, intr.lisp)
    #:defair #:air-eval #:air-sem-lambda #:air-type #:air-type-bits #:air-comp
    #:air-either #:air-ulp #:air-inexact #:*air-fenv* #:*air-strict-fenv* #:*air-ieee-fenv* #:*air-fast-fenv*
    #:*air-ops* #:air-find-op #:air-op-list
    ;; schema & constants (schema.lisp)
    #:+air-addr-thread+ #:+air-addr-device+ #:+air-addr-constant+ #:+air-addr-threadgroup+
    #:+air-fmf-none+ #:+air-fmf-fast+
    #:+mtlb-func-vertex+ #:+mtlb-func-fragment+ #:+mtlb-func-compute+
    ;; binary LLVM bitcode emitter (emit.lisp)
    #:air-bc #:make-air-bc #:air-bc-reset #:air-bc-bytes #:air-bc-length
    #:ab-emit-bits #:ab-emit-vbr #:ab-align32 #:ab-enter-subblock #:ab-exit-block
    #:ab-unabbrev #:ab-unabbrev-str #:ab-define-blob-abbrev #:ab-emit-blob
    ;; MTLB metallib container (mtlb.lisp)
    #:air-mtlb #:make-air-mtlb #:air-mtlb-reset #:air-mtlb-add-func #:air-mtlb-finish
    #:air-mtlb-bytes #:air-mtlb-length #:air-sha256-bytes
    ;; shade.lisp realisation (shade.lisp)
    #:air-shader #:make-air-shader #:ais-reset #:ais-begin-vertex #:ais-begin-fragment
    #:ais-begin-compute #:ais-begin-compute-harness #:ais-declare-banks
    #:ais-harness-load #:ais-harness-store #:ais-harness-kill #:ais-finish #:ais-failed
    #:ais-in #:ais-out #:ais-const #:ais-temp #:ais-set-temp #:ais-kill
    #:ais-binop #:ais-fop #:ais-unop #:ais-cast #:ais-icmp #:ais-fcmp #:ais-select
    #:ais-swizzle #:ais-merge #:ais-splat #:ais-sample #:ais-dfdx #:ais-dfdy #:ais-barrier
    #:ais-buffer-load #:ais-buffer-store
    #:+air-data-buffer-slot+
    ;; cost model (cost.lisp)
    #:air-op-class #:air-op-cost #:air-op-cost-units #:air-cost-coverage
    #:air-generic-gpu #:air-apple-m5
    ;; core:definsn ISA & decoder/executor (definsn.lisp)
    #:+air-ty-default+ #:+air-ty-f32+ #:+air-ty-i32+ #:+air-ty-i64+
    #:+air-ty-i8+ #:+air-ty-i1+ #:+air-ty-f16+ #:+air-ty-i16+
    #:air #:air-state #:make-air-state #:airst-r #:airst-p
    #:airst-last-op #:airst-last-fmf #:airst-last-ty #:airst-insn-count #:airst-exc
    #:air-op-word #:air-decode #:air-execute))

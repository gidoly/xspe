;;;; package.lisp - package ISA.CIL: .NET Common Intermediate Language (ECMA-335).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cil
  (:use :cl :core)
  (:export
    #:cil #:make-cil #:cil-state-p
    #:cil-slots #:cil-ap #:cil-lp #:cil-sp #:cil-fp #:cil-depth
    #:cil-pc #:cil-npc #:cil-cb #:cil-mth #:cil-heap #:cil-hend
    #:cil-exc #:cil-xarg #:cil-halt #:cil-steps
    #:+halt-run+ #:+halt-return+ #:+halt-uncaught+ #:+halt-break+
    #:+exc-none+ #:+exc-illegal+ #:+exc-null-ref+ #:+exc-bounds+ #:+exc-div-zero+
    #:+exc-overflow+ #:+exc-unresolved+ #:+exc-refused+
    #:+frame-link-words+ #:+frame-pc+ #:+frame-ap+ #:+frame-lp+ #:+frame-sp+
    #:+frame-fp+ #:+frame-cb+ #:+frame-mth+
    #:+mth-code+ #:+mth-nlocals+ #:+mth-nargs+ #:+mth-max-stack+ #:+mth-ret-kind+
    #:+ret-void+ #:+ret-val+
    #:+obj-type+ #:+obj-len+ #:+obj-header+
    #:+fld-off+ #:+fld-kind+
    #:cil-models #:cil-model-isa #:cil-model-prop #:cil-model-has #:with-cil-model
    #:cil-optab #:cil-op #:cil-op-opcode #:cil-op-prefix #:cil-op-mnemonic
    #:cil-op-name #:cil-op-operands #:cil-op-pops #:cil-op-pushes #:cil-op-length
    #:cil-stack-effect #:cil-reset
    #:cil-insn-length #:cil-step #:cil-run
    #:cil-assemble #:cil-seed-method))

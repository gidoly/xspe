;;;; cost.lisp - what each 680x0 instruction costs: core's generic CPU model, by what its semantics do.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A first step (docs/isa.md, "As a host", "No model of its own"): the
;;;; 680x0 models have no cost model of their own yet, so their instructions
;;;; are priced with core's GENERIC-CPU (src/core/cost/generic.lisp) through
;;;; the operations each DEFM68K body performs (COST-SEM-ENTRY): ADD an
;;;; :alu, ASL a :shift, MULU a :mul, DIVU a :div. An instruction gains a
;;;; price when it gains semantics. Gap: the user's manuals give each
;;;; model's own cycle counts ([MC68000UM] 8, [MC68020UM] 11, [MC68040UM]
;;;; 10, [MC68060UM] 10: per instruction and addressing mode); a model of
;;;; each from them is the next step.

(in-package :isa.m68k)

(defun m68k-insn-cost (m insn &optional (model 'generic-cpu))
  "-> the cost entry of instruction INSN (an insn-info or its name) of model
   M (a keyword) under MODEL, a model of kinds, and the kind it is priced
   as; nil when INSN has no semantics in M"
  (let ((i (if (symbolp insn)
               (find insn (isa-insn-list (m68k-model-isa m)) :key #'insn-name)
               insn)))
    ;; the model's ISA in scope: its body's MCALLs expand to its functions
    (when (and i (insn-body i))
      (let ((core::*isa-context* (insn-isa i)))
        (cost-sem-entry (insn-body i) model (insn-isa i) i)))))

(defun m68k-insn-cost-units (m insn &optional (model 'generic-cpu))
  "INSN's price in model M as the matcher sums it (COST-UNITS); nil without semantics"
  (let ((e (m68k-insn-cost m insn model)))
    (and e (cost-units e))))

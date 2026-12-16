;;;; cost.lisp - what each RV64 instruction costs: the generic CPU model, by what its semantics do.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; RV64 has no cost model of its own (no RISC-V core is measured in ucas,
;;;; whose models seed xspe's: docs/cost.md). It prices its instructions with
;;;; core's GENERIC-CPU (src/core/cost/generic.lisp), the median of ucas's
;;;; x86-64 cores per kind of operation, through the operations each DEFRV
;;;; body performs (COST-SEM-ENTRY, src/core/cost.lisp): ADD is an :alu, SLL
;;;; a :shift, LD a :load (its address add is the addressing), BNE a :branch
;;;; (its compare is the branch's). An instruction gains a price when it
;;;; gains semantics, with no table here; one without semantics has none.
;;;;
;;;; Not yet used by instruction selection: src/isel/rv64.lisp's tiles still
;;;; cost 1 (2 for one that can trap), so the isel_rv64 output does not move.

(in-package :isa.rv64)

(defun rv64-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of RV64 instruction INSN (an insn-info or its name) under
   MODEL, a model of kinds, and the kind it is priced as; nil when INSN has no
   semantics"
  (let ((i (if (symbolp insn) (find-insn 'rv64 insn) insn)))
    (when (insn-body i)
      (cost-sem-entry (insn-body i) model nil i))))

(defun rv64-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (cost-units (rv64-insn-cost insn model)))

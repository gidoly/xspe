;;;; cost.lisp - what each RV64 instruction costs: derived from DEFRV semantics under GENERIC-CPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; RV64 has no cost model of its own (no RISC-V core is measured in ucas,
;;;; whose models seed xspe's: docs/cost.md). It prices its instructions with
;;;; core's GENERIC-CPU (src/core/cost/generic.lisp), the median of ucas's
;;;; x86-64 cores per kind of operation, automatically derived from each DEFRV
;;;; body via DERIVE-INSN-COST (src/core/cost/derive.lisp): ADD is an :alu, SLL
;;;; a :shift, LD a :load, BNE a :branch. An instruction gains a price when it
;;;; gains semantics, with no table here; one without semantics has none.

(in-package :isa.rv64)

(defun rv64-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of RV64 instruction INSN (an insn-info or its name) under
   MODEL, a model of kinds, and the kind it is priced as; nil when INSN has no
   semantics"
  (derive-insn-cost insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))

(defun rv64-insn-cost-units (insn &optional (model 'generic-cpu))
  "INSN's price as the matcher sums it (COST-UNITS); nil without semantics"
  (derive-insn-cost-units insn model :isa 'rv64 :syscall-exc-keys '(:ecall)))

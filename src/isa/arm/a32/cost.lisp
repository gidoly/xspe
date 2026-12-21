;;;; cost.lisp - what an AArch32 form costs as a host's: its semantics under the generic CPU model, or its fetch.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AArch32 has no measured cost model yet (docs/cost.md). Its forms are
;;;; priced with core's GENERIC-CPU (src/core/cost/generic.lisp, the median
;;;; of ucas's x86-64 cores per kind of operation) through what each form
;;;; does (COST-SEM-ENTRY, as src/isa/a64/cost.lisp), and with the time its
;;;; bytes take to fetch: a form costs the dearer of the two. The fetch is
;;;; the model's :fetch-bytes a cycle (defmodel; 8 when it gives none), in
;;;; the matcher's units (COST-UNITS: 1000 a cycle of throughput). So on the
;;;; v7a a T16 form (2 bytes) costs a quarter cycle to fetch, an A32 or T32
;;;; form half a cycle; that is the whole of Thumb's gain in the price, and
;;;; A32's is that one of its forms does what takes Thumb two
;;;; (src/isel/a32.lisp, A32-PICK-SET).
;;;;
;;;; The fetch widths are facts of the cores *(unverified)*: the Cortex-A8
;;;; and A9 fetch 64 bits a cycle [ARMARM7 is silent; the cores' TRMs], the
;;;; ARM9E family 32 bits. Gap: a measured model of a Cortex-A core.

(in-package :isa.a32)

(defun a32-insn-cost (insn &optional (model 'generic-cpu))
  "-> the cost-entry of AArch32 instruction INSN (an insn-info) under MODEL, a model of kinds, and the kind
   it is priced as; nil when INSN has no semantics"
  (when (insn-body insn)
    (cost-sem-entry (insn-body insn) model 'a32 insn)))

(defun a32-fetch-units (bytes host-model)
  "the price of fetching BYTES of code on HOST-MODEL (a model name): BYTES / its :fetch-bytes a cycle"
  (let ((fb (or (getf (find-model host-model) :fetch-bytes) 8)))
    (round (* 1000 bytes) fb)))

(defun a32-form-units (body bytes host-model &optional (model 'generic-cpu))
  "the price of a host form of BYTES whose value is BODY (a tile's) on HOST-MODEL: its operations' under
   MODEL, or its fetch when that is dearer"
  (max (cost-units (cost-sem-entry body model 'a32)) (a32-fetch-units bytes host-model)))

(defun a32-const-units (host-model set)
  "the price of a 32-bit value loaded into a register on HOST-MODEL in SET (:arm or :thumb): MOVW and MOVT
   (two forms of 4 bytes) on a model with :thumb2, else a literal's LDR (a load and its 4 bytes of pool)
   *(WIP: not yet checked against a plan)*"
  (declare (ignore set))
  (if (member :thumb2 (model-features host-model))
      (* 2 (a32-fetch-units 4 host-model))
      (+ (cost-units (cost-class-entry 'generic-cpu :load)) (a32-fetch-units 8 host-model))))

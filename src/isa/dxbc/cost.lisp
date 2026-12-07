;;;; cost.lisp - what each DXBC operation costs under the selected GPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/cost.lisp and src/isa/dxil/cost.lisp: maps each
;;;; DXBC SM 5.0/5.1 instruction to core's GPU cost classes (*COST-GPU*,
;;;; docs/cost.md) so the BURS matcher prices DXBC tiles consistently with
;;;; SPIR-V tiles on the same GPU cost model.

(in-package :isa.dxbc)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *dxbc-unpriced-class* :idiv
    "Fallback cost class for unpriced DXBC operations.")

  (defun dxbc-starts (prefix s)
    (and (>= (length s) (length prefix)) (string= prefix (subseq s 0 (length prefix)))))

  (defun dxbc-op-class (op type &optional (model *cost-gpu*))
    "-> GPU cost class for DXBC instruction OP with result TYPE under MODEL, and factor."
    (let ((name (dxbci-name (dxbc-find-inst op))))
      (declare (ignore type))
      (flet ((listed (class fallback) (if (and model (cost-class-entry model class)) class fallback))
             (is (&rest names) (member name names :test #'string=)))
        (cond
          ((is "mov") (values :free 0))
          ((is "iadd" "ineg") (values :iadd 1))
          ((is "imin" "imax" "umin" "umax") (values :minmax 1))
          ((is "imul.lo" "imul.hi" "umul.lo" "umul.hi" "imad" "umad") (values :imul 1))
          ((is "udiv.q" "udiv.r") (values :idiv 1))
          ((is "add") (values :fadd 1))
          ((is "mul" "mad") (values :fmul 1))
          ((is "dp2" "dp3" "dp4") (values :fmul 3))
          ((is "div") (values :fdiv 1))
          ((is "min" "max") (values :minmax 1))
          ((is "sqrt") (values :fsqrt 1))
          ((is "rsq" "rcp" "exp" "log" "sincos.sin" "sincos.cos") (values :ftrans 1))
          ((is "frc" "round_ne" "round_ni" "round_pi" "round_z") (values :conv 1))
          ((is "ishl" "ushr" "ishr") (values :shift 1))
          ((is "and" "or" "xor" "not") (values :logic 1))
          ((is "countbits" "firstbit_lo" "firstbit_hi" "firstbit_shi") (values :bitcnt 1))
          ((is "bfrev") (values (listed :brev :bitcnt) 1))
          ((is "bfi") (values (listed :bfi :shift) 1))
          ((is "ibfe" "ubfe") (values (listed :bfe :shift) 1))
          ((is "ieq" "ine" "uge" "ult" "ige" "ilt" "eq" "ne" "lt" "ge") (values :cmp 1))
          ((is "movc") (values :select 1))
          ((is "ftoi" "ftou" "itof" "utof" "f32tof16" "f16tof32") (values :conv 1))
          ((is "ld_structured" "ld_raw") (values :load 1))
          ((is "store_structured" "store_raw") (values :store 1))
          ((dxbc-starts "imm_atomic_" name) (values :atomic-global 1))
          ((is "sync") (values :barrier 1))
          (t nil)))))

  (defun dxbc-op-cost (op type &optional (model *cost-gpu*))
    "-> (values units class) for DXBC instruction OP on TYPE under MODEL."
    (multiple-value-bind (class factor) (dxbc-op-class op type model)
      (cond
        ((eq class :free) (values 0 :free))
        ((null model) (values 1000 (or class :default)))
        (t
         (let* ((cls (or class *dxbc-unpriced-class*))
                (entry (cost-class-entry model cls)))
           (multiple-value-bind (comp width lanes) (dxbc-comp type)
             (let* ((n (or lanes 1))
                    (f64-mul (if (and (eq comp :float) (= width 64))
                                 (or (getf (costm-props model) :f64) 1)
                                 1))
                    (base (if entry (cost-units entry) 1000)))
               (values (* base (or factor 1) n f64-mul) cls))))))))

  (defun dxbc-op-cost-units (op type &optional (model *cost-gpu*))
    "Integer cost units of DXBC instruction OP on TYPE under MODEL."
    (nth-value 0 (dxbc-op-cost op type model))))

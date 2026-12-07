;;;; cost.lisp - what each CUDA/PTX operation costs under the selected GPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/cost.lisp: maps each PTX instruction to core's GPU
;;;; cost classes (*COST-GPU*, docs/cost.md) so the BURS matcher prices CUDA
;;;; tiles consistently with SPIR-V tiles on the same GPU cost model.

(in-package :isa.cuda)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *cuda-op-free*
    '("mov.b")
    "PTX operations emitted at zero issue cost (register rename / bitcast).")

  (defparameter *cuda-unpriced-class* :idiv
    "Fallback cost class for unpriced CUDA operations.")

  (defun cuda-starts (prefix s)
    (and (>= (length s) (length prefix)) (string= prefix (subseq s 0 (length prefix)))))

  (defun cuda-op-class (op type &optional (model *cost-gpu*))
    "-> GPU cost class for PTX instruction OP with result TYPE under MODEL, and factor."
    (let ((name (cudi-name (cuda-find-inst op))))
      (multiple-value-bind (comp width) (cuda-comp type)
        (flet ((listed (class fallback) (if (and model (cost-class-entry model class)) class fallback))
               (wide (class wide) (if (and (eq comp :int) (> width 32) model (cost-class-entry model wide))
                                      wide class))
               (is (&rest names) (member name names :test #'string=)))
          (cond
            ((member name *cuda-op-free* :test #'string=) (values :free 0))
            ((is "add" "sub" "neg") (values (wide :iadd :iadd64) 1))
            ((is "abs" "min.u" "min.s" "max.u" "max.s") (values :minmax 1))
            ((is "mul.lo" "mad.lo") (values (wide :imul :imul64) 1))
            ((is "mul.hi.u" "mul.hi.s") (values (listed :mulhi :imul) 1))
            ((is "div.u") (values :idiv 1))
            ((is "div.s") (values :sdiv 1))
            ((is "rem.u") (values :irem 1))
            ((is "rem.s") (values :srem 1))
            ((is "add.f" "sub.f" "neg.f" "abs.f") (values :fadd 1))
            ((is "mul.f" "fma.rn.f") (values :fmul 1))
            ((is "div.rn.f" "div.approx.f" "rcp.approx.f") (values :fdiv 1))
            ((is "min.f" "max.f" "min.nan.f" "max.nan.f") (values :minmax 1))
            ((is "sqrt.rn.f" "sqrt.approx.f") (values :fsqrt 1))
            ((is "rsqrt.approx.f" "ex2.approx.f" "lg2.approx.f" "sin.approx.f" "cos.approx.f")
             (values :ftrans 1))
            ((is "shl" "shr.u" "shr.s") (values (wide :shift :shift64) 1))
            ((is "and" "or" "xor" "not" "and.pred" "or.pred" "xor.pred" "not.pred") (values :logic 1))
            ((is "popc" "clz" "bfind.u" "bfind.s") (values :bitcnt 1))
            ((is "brev") (values (listed :brev :bitcnt) 1))
            ((is "bfi") (values (listed :bfi :shift) 1))
            ((is "bfe.u" "bfe.s") (values (listed :bfe :shift) 1))
            ((cuda-starts "setp." name) (values :cmp 1))
            ((is "selp") (values :select 1))
            ((cuda-starts "cvt." name) (values :conv 1))
            ((cuda-starts "ld." name) (values :load 1))
            ((cuda-starts "st." name) (values :store 1))
            ((cuda-starts "atom." name) (values :atomic-global 1))
            ((is "bar.sync" "membar.cta" "membar.gl") (values :barrier 1))
            (t nil))))))

  (defun cuda-op-cost (op type &optional (model *cost-gpu*))
    "-> (values units class) for PTX instruction OP on TYPE under MODEL."
    (multiple-value-bind (class factor) (cuda-op-class op type model)
      (cond
        ((eq class :free) (values 0 :free))
        ((null model) (values 1000 (or class :default)))
        (t
         (let* ((cls (or class *cuda-unpriced-class*))
                (entry (cost-class-entry model cls)))
           (multiple-value-bind (comp width lanes) (cuda-comp type)
             (let* ((n (or lanes 1))
                    (f64-mul (if (and (eq comp :float) (= width 64))
                                 (or (getf (costm-props model) :f64) 1)
                                 1))
                    (base (if entry (cost-units entry) 1000)))
               (values (* base (or factor 1) n f64-mul) cls))))))))

  (defun cuda-op-cost-units (op type &optional (model *cost-gpu*))
    "Integer cost units of PTX instruction OP on TYPE under MODEL."
    (nth-value 0 (cuda-op-cost op type model))))

;;;; cost.lisp - what each DXIL operation costs under the selected GPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/cost.lisp and src/isa/cuda/cost.lisp: maps each
;;;; DXIL operation to core's GPU cost classes (*COST-GPU*, docs/cost.md) so
;;;; the BURS matcher prices DXIL tiles consistently with SPIR-V tiles on the
;;;; same GPU cost model.

(in-package :isa.dxil)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *dxil-op-free*
    '("bitcast")
    "DXIL operations emitted at zero issue cost (register bitcast).")

  (defparameter *dxil-unpriced-class* :idiv
    "Fallback cost class for unpriced DXIL operations.")

  (defun dxil-starts (prefix s)
    (and (>= (length s) (length prefix)) (string= prefix (subseq s 0 (length prefix)))))

  (defun dxil-op-class (op type &optional (model *cost-gpu*))
    "-> GPU cost class for DXIL instruction OP with result TYPE under MODEL, and factor."
    (let ((name (dxili-name (dxil-find-inst op))))
      (multiple-value-bind (comp width) (dxil-comp type)
        (flet ((listed (class fallback) (if (and model (cost-class-entry model class)) class fallback))
               (wide (class wide) (if (and (eq comp :int) (> width 32) model (cost-class-entry model wide))
                                      wide class))
               (is (&rest names) (member name names :test #'string=)))
          (cond
            ((member name *dxil-op-free* :test #'string=) (values :free 0))
            ((is "add" "sub") (values (wide :iadd :iadd64) 1))
            ((is "imin" "imax" "umin" "umax") (values :minmax 1))
            ((is "mul" "imad" "umad") (values (wide :imul :imul64) 1))
            ((is "udiv") (values :idiv 1))
            ((is "sdiv") (values :sdiv 1))
            ((is "urem") (values :irem 1))
            ((is "srem") (values :srem 1))
            ((is "fadd" "fsub" "fabs") (values :fadd 1))
            ((is "fmul" "fmad" "fma") (values :fmul 1))
            ((is "dot2" "dot3" "dot4") (values :fmul 3))
            ((is "fdiv" "frem") (values :fdiv 1))
            ((is "fmin" "fmax") (values :minmax 1))
            ((is "sqrt") (values :fsqrt 1))
            ((is "rsqrt" "exp" "log" "sin" "cos") (values :ftrans 1))
            ((is "frc" "round_ne" "round_ni" "round_pi" "round_z") (values :conv 1))
            ((is "shl" "lshr" "ashr") (values (wide :shift :shift64) 1))
            ((is "and" "or" "xor") (values :logic 1))
            ((is "countbits" "firstbitlo" "firstbithi" "firstbitshi") (values :bitcnt 1))
            ((is "bfrev") (values (listed :brev :bitcnt) 1))
            ((is "bfi") (values (listed :bfi :shift) 1))
            ((is "ibfe" "ubfe") (values (listed :bfe :shift) 1))
            ((or (dxil-starts "icmp." name) (dxil-starts "fcmp." name) (is "isnan" "isinf"))
             (values :cmp 1))
            ((is "select") (values :select 1))
            ((is "trunc" "zext" "sext" "fptoui" "fptosi" "uitofp" "sitofp" "fptrunc" "fpext")
             (values :conv 1))
            ((is "bufferload") (values :load 1))
            ((is "bufferstore") (values :store 1))
            ((dxil-starts "atomic." name) (values :atomic-global 1))
            ((is "barrier") (values :barrier 1))
            (t nil))))))

  (defun dxil-op-cost (op type &optional (model *cost-gpu*))
    "-> (values units class) for DXIL instruction OP on TYPE under MODEL."
    (multiple-value-bind (class factor) (dxil-op-class op type model)
      (cond
        ((eq class :free) (values 0 :free))
        ((null model) (values 1000 (or class :default)))
        (t
         (let* ((cls (or class *dxil-unpriced-class*))
                (entry (cost-class-entry model cls)))
           (multiple-value-bind (comp width lanes) (dxil-comp type)
             (let* ((n (or lanes 1))
                    (f64-mul (if (and (eq comp :float) (= width 64))
                                 (or (getf (costm-props model) :f64) 1)
                                 1))
                    (base (if entry (cost-units entry) 1000)))
               (values (* base (or factor 1) n f64-mul) cls))))))))

  (defun dxil-op-cost-units (op type &optional (model *cost-gpu*))
    "Integer cost units of DXIL instruction OP on TYPE under MODEL."
    (nth-value 0 (dxil-op-cost op type model))))

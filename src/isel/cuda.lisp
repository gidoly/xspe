;;;; cuda.lisp - the CUDA/PTX host layer: PTX operations as tiles, for every guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/spv.lisp: builds host tiles directly from DEFCUDA
;;;; semantics (ISA.CUDA:CUDA-SEM-LAMBDA) on scalar (:u32, :f32, :bool) and
;;;; 4-lane vector types, priced by CUDA-OP-COST-UNITS on core's GPU cost model.
;;;; Defines the :cuda-scalar and :cuda-int host tables and CUDA-FLOAT-HOST.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(cuda-lane-type cuda-tile cuda-int-ops cuda-int-tiles cuda-scalar-int-tiles
            cuda-float-tiles cuda-scalar-float-tiles cuda-tile-cost cuda-scalar-tile-cost
            cuda-operand-value *cuda-float-rules* cuda-float-body cuda-float-leaf-p
            cuda-float-host cuda-scalar-float-host cuda-emit-plan)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (pushnew "CUDA-VMAP" *vocabulary-macros* :test #'string=)

  (defun cuda-lane-type (kind &optional (lanes 1))
    "The CUDA/PTX type of lane KIND: scalar (LANES 1) or 4-lane vector."
    (if (= lanes 1)
        (ecase kind (:u32 'isa.cuda::i32) (:f32 'isa.cuda::f32) (:bool 'isa.cuda::bool))
        (ecase kind (:u32 'isa.cuda::v4i32) (:f32 'isa.cuda::v4f32) (:bool 'isa.cuda::v4bool))))

  (defun cuda-lambda-body (l lanes)
    (let ((form (car (last (cddr l)))))
      (if (= lanes 1)
          (values (second l) form)
          (lane-lambda form))))

  (defparameter *cuda-float-rules*
    `((cuda-precision (w n x) (isa.cuda::cuda-ulp w n x) x)
      (cuda-inherited (w x) (isa.cuda::cuda-inexact w x) x)
      (cuda-same-result (c x) (if c x x) x)
      (cuda-nan-flushed (f x) (fnan-p f (fdaz f x)) (fnan-p f x))
      (cuda-inf-flushed (f x) (finf-p f (fdaz f x)) (finf-p f x)))
    "Normalization rules for CUDA/PTX float semantics, matching *SPV-FLOAT-RULES*.")

  (defun apply-cuda-float-rules (x)
    (let ((x (if (and (consp x) (not (eq (car x) 'quote))) (mapcar #'apply-cuda-float-rules x) x)))
      (dolist (r *cuda-float-rules* x)
        (destructuring-bind (name vars pattern replacement) r
          (declare (ignore name))
          (let ((b (unify pattern x vars nil)))
            (unless (eq b :fail)
              (return (apply-cuda-float-rules (sublis b replacement)))))))))

  (defun cuda-float-body (op rtype ops fenv &optional (lanes 1))
    (let* ((l (isa.cuda:cuda-sem-lambda op rtype :ops ops :fenv fenv))
           (l (canon (apply-cuda-float-rules (if (= lanes 1) (let-inline l) l)))))
      (multiple-value-bind (params body) (cuda-lambda-body l lanes)
        (and params (values params (float-literals body))))))

  (defun cuda-tile (op rkind okinds &key fenv (lanes 1) (ops (mapcar (lambda (k) (cuda-lane-type k lanes)) okinds)))
    "Build a matcher tile from DEFCUDA semantics of OP."
    (multiple-value-bind (params body)
        (if fenv
            (cuda-float-body op (cuda-lane-type rkind lanes) ops fenv lanes)
            (cuda-lambda-body (canon (let-inline (isa.cuda:cuda-sem-lambda op (cuda-lane-type rkind lanes) :ops ops))) lanes))
      (and params (not (and fenv (mentions-p body '(undefined undefined-behavior))))
           (append (list :op op :rkind rkind :params params
                         :okinds (or okinds (mapcar (constantly rkind) params)) :body body)
                   (and (= lanes 1) (list :lanes 1))))))

  (defparameter *cuda-int-tile-specs*
    '(("add"      :u32 (:u32 :u32))
      ("sub"      :u32 (:u32 :u32))
      ("mul.lo"   :u32 (:u32 :u32))
      ("mul.hi.u" :u32 (:u32 :u32))
      ("mul.hi.s" :u32 (:u32 :u32))
      ("mad.lo"   :u32 (:u32 :u32 :u32))
      ("neg"      :u32 (:u32))
      ("abs"      :u32 (:u32))
      ("div.u"    :u32 (:u32 :u32))
      ("div.s"    :u32 (:u32 :u32))
      ("rem.u"    :u32 (:u32 :u32))
      ("rem.s"    :u32 (:u32 :u32))
      ("min.u"    :u32 (:u32 :u32))
      ("max.u"    :u32 (:u32 :u32))
      ("min.s"    :u32 (:u32 :u32))
      ("max.s"    :u32 (:u32 :u32))
      ("and"      :u32 (:u32 :u32))
      ("or"       :u32 (:u32 :u32))
      ("xor"      :u32 (:u32 :u32))
      ("not"      :u32 (:u32))
      ("shl"      :u32 (:u32 :u32))
      ("shr.u"    :u32 (:u32 :u32))
      ("shr.s"    :u32 (:u32 :u32))
      ("bfi"      :u32 (:u32 :u32 :u32 :u32))
      ("bfe.u"    :u32 (:u32 :u32 :u32))
      ("bfe.s"    :u32 (:u32 :u32 :u32))
      ("brev"     :u32 (:u32))
      ("popc"     :u32 (:u32))
      ("clz"      :u32 (:u32))
      ("bfind.u"  :u32 (:u32))
      ("bfind.s"  :u32 (:u32))
      ("setp.eq"   :bool (:u32 :u32))
      ("setp.ne"   :bool (:u32 :u32))
      ("setp.lt.u" :bool (:u32 :u32))
      ("setp.le.u" :bool (:u32 :u32))
      ("setp.gt.u" :bool (:u32 :u32))
      ("setp.ge.u" :bool (:u32 :u32))
      ("setp.lt.s" :bool (:u32 :u32))
      ("setp.le.s" :bool (:u32 :u32))
      ("setp.gt.s" :bool (:u32 :u32))
      ("setp.ge.s" :bool (:u32 :u32))
      ("and.pred"     :bool (:bool :bool))
      ("or.pred"      :bool (:bool :bool))
      ("xor.pred"     :bool (:bool :bool))
      ("not.pred"     :bool (:bool))
      ("setp.eq.pred" :bool (:bool :bool))
      ("setp.ne.pred" :bool (:bool :bool))
      ("selp"         :u32  (:u32 :u32 :bool))))

  (defparameter *cuda-float-tile-specs*
    '(("add.f"          :f32  (:f32 :f32))
      ("sub.f"          :f32  (:f32 :f32))
      ("mul.f"          :f32  (:f32 :f32))
      ("div.rn.f"       :f32  (:f32 :f32))
      ("div.approx.f"   :f32  (:f32 :f32))
      ("neg.f"          :f32  (:f32))
      ("abs.f"          :f32  (:f32))
      ("fma.rn.f"       :f32  (:f32 :f32 :f32))
      ("min.f"          :f32  (:f32 :f32))
      ("max.f"          :f32  (:f32 :f32))
      ("min.nan.f"      :f32  (:f32 :f32))
      ("max.nan.f"      :f32  (:f32 :f32))
      ("sqrt.rn.f"      :f32  (:f32))
      ("sqrt.approx.f"  :f32  (:f32))
      ("rsqrt.approx.f" :f32  (:f32))
      ("rcp.approx.f"   :f32  (:f32))
      ("ex2.approx.f"   :f32  (:f32))
      ("lg2.approx.f"   :f32  (:f32))
      ("sin.approx.f"   :f32  (:f32))
      ("cos.approx.f"   :f32  (:f32))
      ("cvt.rni.f"      :f32  (:f32))
      ("cvt.rmi.f"      :f32  (:f32))
      ("cvt.rpi.f"      :f32  (:f32))
      ("cvt.rzi.f"      :f32  (:f32))
      ("setp.eq.f"      :bool (:f32 :f32))
      ("setp.ne.f"      :bool (:f32 :f32))
      ("setp.lt.f"      :bool (:f32 :f32))
      ("setp.le.f"      :bool (:f32 :f32))
      ("setp.gt.f"      :bool (:f32 :f32))
      ("setp.ge.f"      :bool (:f32 :f32))
      ("setp.equ.f"     :bool (:f32 :f32))
      ("setp.neu.f"     :bool (:f32 :f32))
      ("setp.ltu.f"     :bool (:f32 :f32))
      ("setp.leu.f"     :bool (:f32 :f32))
      ("setp.gtu.f"     :bool (:f32 :f32))
      ("setp.geu.f"     :bool (:f32 :f32))
      ("setp.num.f"     :bool (:f32 :f32))
      ("setp.nan.f"     :bool (:f32 :f32))
      ("selp"           :f32  (:f32 :f32 :bool))
      ("and.pred"       :bool (:bool :bool))
      ("or.pred"        :bool (:bool :bool))
      ("xor.pred"       :bool (:bool :bool))
      ("not.pred"       :bool (:bool))))

  (defvar *cuda-scalar-int-tiles* nil)
  (defvar *cuda-int-tiles* nil)
  (defvar *cuda-scalar-float-tiles* nil)
  (defvar *cuda-float-tiles* nil)

  (defun cuda-scalar-int-tiles ()
    (or *cuda-scalar-int-tiles*
        (setq *cuda-scalar-int-tiles*
              (remove nil (mapcar (lambda (s) (cuda-tile (first s) (second s) (third s) :lanes 1))
                                  *cuda-int-tile-specs*)))))

  (defun cuda-int-tiles ()
    (or *cuda-int-tiles*
        (setq *cuda-int-tiles*
              (remove nil (mapcar (lambda (s) (cuda-tile (first s) (second s) (third s) :lanes 4))
                                  *cuda-int-tile-specs*)))))

  (defun cuda-scalar-float-tiles (fenv)
    (or (cdr (assoc fenv *cuda-scalar-float-tiles* :test #'equal))
        (let ((tiles (remove nil
                             (mapcar (lambda (s)
                                       (let ((is-pred (member (first s) '("and.pred" "or.pred" "xor.pred" "not.pred")
                                                              :test #'string=)))
                                         (cuda-tile (first s) (second s) (third s)
                                                    :fenv (unless is-pred fenv) :lanes 1)))
                                     *cuda-float-tile-specs*))))
          (push (cons fenv tiles) *cuda-scalar-float-tiles*)
          tiles)))

  (defun cuda-float-tiles (fenv)
    (or (cdr (assoc fenv *cuda-float-tiles* :test #'equal))
        (let ((tiles (remove nil
                             (mapcar (lambda (s)
                                       (let ((is-pred (member (first s) '("and.pred" "or.pred" "xor.pred" "not.pred")
                                                              :test #'string=)))
                                         (cuda-tile (first s) (second s) (third s)
                                                    :fenv (unless is-pred fenv) :lanes 4)))
                                     *cuda-float-tile-specs*))))
          (push (cons fenv tiles) *cuda-float-tiles*)
          tiles)))

  (defun cuda-scalar-tile-cost (op kind)
    (let ((f (find-symbol "CUDA-OP-COST-UNITS" :isa.cuda)))
      (if (and f (fboundp f))
          (or (funcall f op (cuda-lane-type kind 1)) 1000000)
          1)))

  (defun cuda-tile-cost (op kind)
    (let ((f (find-symbol "CUDA-OP-COST-UNITS" :isa.cuda)))
      (if (and f (fboundp f))
          (or (funcall f op (cuda-lane-type kind 4)) 1000000)
          1)))

  (defun cuda-operand-value (kind x)
    (if (member kind '(:u32 :f32)) `(wrap 32 ,x) x))

  (defun cuda-float-leaf-p (expr kind leaves)
    (or (and (eq kind :f32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun cuda-scalar-leaf-p (expr kind leaves)
    (or (and (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))
        (and (eq kind :f32) (or (member expr leaves) (integerp expr)))))

  (define-isel-host :cuda-scalar
    :tiles cuda-scalar-int-tiles :leaf-p cuda-scalar-leaf-p
    :cost cuda-scalar-tile-cost :operand cuda-operand-value)

  (define-isel-host :cuda-int
    :tiles cuda-int-tiles :cost cuda-tile-cost :operand cuda-operand-value)

  (defun cuda-scalar-float-host (fenv)
    (list :tiles (lambda () (cuda-scalar-float-tiles fenv))
          :leaf-p #'cuda-float-leaf-p
          :cost #'cuda-scalar-tile-cost
          :operand #'cuda-operand-value))

  (defun cuda-float-host (fenv)
    (list :tiles (lambda () (cuda-float-tiles fenv))
          :leaf-p #'cuda-float-leaf-p
          :cost #'cuda-tile-cost
          :operand #'cuda-operand-value))

  ;; ---- PTX plan emitter ----

  (defun cuda-emit-plan (m plan leaf-map)
    "Emit PTX instructions for matcher PLAN into cuda-module M.
     LEAF-MAP is an alist ((leaf-sym . reg-string) ...).
     Returns the destination register string (e.g. \"%r3\" or \"%p1\")."
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v) (format nil "~D" v))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "CUDA-EMIT-PLAN: unbound leaf ~S" v))))
        (let* ((op (second plan))
               (rkind (third plan))
               (args (mapcar (lambda (sub) (cuda-emit-plan m sub leaf-map)) (cddddr plan)))
               (is-pred (eq rkind :bool))
               (dst (if is-pred
                        (format nil "%p~D" (isa.cuda::cuda-alloc-pred m))
                        (format nil "%r~D" (isa.cuda::cuda-alloc-reg m)))))
          (apply #'isa.cuda:cuda-emit-inst m op (cuda-lane-type rkind 1) dst args)
          dst))))

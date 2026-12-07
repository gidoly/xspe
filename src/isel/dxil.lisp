;;;; dxil.lisp - the DXIL host layer: DXIL operations as tiles, for every guest.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isel/spv.lisp and src/isel/cuda.lisp: builds host tiles
;;;; directly from DEFDXIL semantics (ISA.DXIL:DXIL-SEM-LAMBDA) on scalar
;;;; (:u32, :f32, :bool) and 4-lane vector types, priced by DXIL-OP-COST-UNITS
;;;; on core's GPU cost model. Defines the :dxil-scalar and :dxil-int host
;;;; tables, DXIL-FLOAT-HOST, and DXIL-EMIT-PLAN.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(dxil-lane-type dxil-tile dxil-int-ops dxil-int-tiles dxil-scalar-int-tiles
            dxil-float-tiles dxil-scalar-float-tiles dxil-tile-cost dxil-scalar-tile-cost
            dxil-operand-value *dxil-float-rules* dxil-float-body dxil-float-leaf-p
            dxil-float-host dxil-scalar-float-host dxil-emit-plan)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (pushnew "DXIL-VMAP" *vocabulary-macros* :test #'string=)

  (defun dxil-lane-type (kind &optional (lanes 1))
    "The DXIL type of lane KIND: scalar (LANES 1) or 4-lane vector."
    (if (= lanes 1)
        (ecase kind (:u32 'isa.dxil::i32) (:f32 'isa.dxil::f32) (:bool 'isa.dxil::bool))
        (ecase kind (:u32 'isa.dxil::v4i32) (:f32 'isa.dxil::v4f32) (:bool 'isa.dxil::v4bool))))

  (defun dxil-lambda-body (l lanes)
    (let ((form (car (last (cddr l)))))
      (if (= lanes 1)
          (values (second l) form)
          (lane-lambda form))))

  (defparameter *dxil-float-rules*
    `((dxil-precision (w n x) (isa.dxil::dxil-ulp w n x) x)
      (dxil-inherited (w x) (isa.dxil::dxil-inexact w x) x)
      (dxil-same-result (c x) (if c x x) x)
      (dxil-square-root (x) (if (and (= (fsign :f32 x) 1) (not (fzero-p :f32 x))) (fdefault-nan :f32) (fsqrt :f32 :rne x))
       (fsqrt :f32 :rne x))
      (dxil-nan-flushed (f x) (fnan-p f (fdaz f x)) (fnan-p f x))
      (dxil-inf-flushed (f x) (finf-p f (fdaz f x)) (finf-p f x))
      (dxil-log2-one (x) (if (= (feq :f32 x (fconst :f32 1.0)) 1) 0 (flog2 :f32 x)) (flog2 :f32 x)))
    "Normalization rules for DXIL float semantics, matching *SPV-FLOAT-RULES*.")

  (defun apply-dxil-float-rules (x)
    (let ((x (if (and (consp x) (not (eq (car x) 'quote))) (mapcar #'apply-dxil-float-rules x) x)))
      (dolist (r *dxil-float-rules* x)
        (destructuring-bind (name vars pattern replacement) r
          (declare (ignore name))
          (let ((b (unify pattern x vars nil)))
            (unless (eq b :fail)
              (return (apply-dxil-float-rules (sublis b replacement)))))))))

  (defun dxil-float-body (op rtype ops fenv &optional (lanes 1))
    (let* ((l (isa.dxil:dxil-sem-lambda op rtype :ops ops :fenv fenv))
           (l (canon (apply-dxil-float-rules (if (= lanes 1) (let-inline l) l)))))
      (multiple-value-bind (params body) (dxil-lambda-body l lanes)
        (and params (values params (float-literals body))))))

  (defun dxil-tile (op rkind okinds &key fenv (lanes 1) (ops (mapcar (lambda (k) (dxil-lane-type k lanes)) okinds)))
    "Build a matcher tile from DEFDXIL semantics of OP."
    (multiple-value-bind (params body)
        (if fenv
            (dxil-float-body op (dxil-lane-type rkind lanes) ops fenv lanes)
            (dxil-lambda-body (canon (let-inline (isa.dxil:dxil-sem-lambda op (dxil-lane-type rkind lanes) :ops ops))) lanes))
      (and params (not (and fenv (mentions-p body '(undefined undefined-behavior))))
           (append (list :op op :rkind rkind :params params
                         :okinds (or okinds (mapcar (constantly rkind) params)) :body body)
                   (and (= lanes 1) (list :lanes 1))))))

  (defparameter *dxil-int-tile-specs*
    '(("add"         :u32  (:u32 :u32))
      ("sub"         :u32  (:u32 :u32))
      ("mul"         :u32  (:u32 :u32))
      ("imad"        :u32  (:u32 :u32 :u32))
      ("umad"        :u32  (:u32 :u32 :u32))
      ("udiv"        :u32  (:u32 :u32))
      ("sdiv"        :u32  (:u32 :u32))
      ("urem"        :u32  (:u32 :u32))
      ("srem"        :u32  (:u32 :u32))
      ("umin"        :u32  (:u32 :u32))
      ("umax"        :u32  (:u32 :u32))
      ("imin"        :u32  (:u32 :u32))
      ("imax"        :u32  (:u32 :u32))
      ("and"         :u32  (:u32 :u32))
      ("or"          :u32  (:u32 :u32))
      ("xor"         :u32  (:u32 :u32))
      ("shl"         :u32  (:u32 :u32))
      ("lshr"        :u32  (:u32 :u32))
      ("ashr"        :u32  (:u32 :u32))
      ("bfi"         :u32  (:u32 :u32 :u32 :u32))
      ("ubfe"        :u32  (:u32 :u32 :u32))
      ("ibfe"        :u32  (:u32 :u32 :u32))
      ("bfrev"       :u32  (:u32))
      ("countbits"   :u32  (:u32))
      ("firstbitlo"  :u32  (:u32))
      ("firstbithi"  :u32  (:u32))
      ("firstbitshi" :u32  (:u32))
      ("icmp.eq"     :bool (:u32 :u32))
      ("icmp.ne"     :bool (:u32 :u32))
      ("icmp.ugt"    :bool (:u32 :u32))
      ("icmp.uge"    :bool (:u32 :u32))
      ("icmp.ult"    :bool (:u32 :u32))
      ("icmp.ule"    :bool (:u32 :u32))
      ("icmp.sgt"    :bool (:u32 :u32))
      ("icmp.sge"    :bool (:u32 :u32))
      ("icmp.slt"    :bool (:u32 :u32))
      ("icmp.sle"    :bool (:u32 :u32))
      ("and"         :bool (:bool :bool))
      ("or"          :bool (:bool :bool))
      ("xor"         :bool (:bool :bool))
      ("icmp.eq"     :bool (:bool :bool))
      ("icmp.ne"     :bool (:bool :bool))
      ("select"      :u32  (:bool :u32 :u32))))

  (defparameter *dxil-float-tile-specs*
    '(("fadd"     :f32  (:f32 :f32))
      ("fsub"     :f32  (:f32 :f32))
      ("fmul"     :f32  (:f32 :f32))
      ("fdiv"     :f32  (:f32 :f32))
      ("frem"     :f32  (:f32 :f32))
      ("fabs"     :f32  (:f32))
      ("fmad"     :f32  (:f32 :f32 :f32))
      ("fmin"     :f32  (:f32 :f32))
      ("fmax"     :f32  (:f32 :f32))
      ("sqrt"     :f32  (:f32))
      ("rsqrt"    :f32  (:f32))
      ("exp"      :f32  (:f32))
      ("log"      :f32  (:f32))
      ("sin"      :f32  (:f32))
      ("cos"      :f32  (:f32))
      ("frc"      :f32  (:f32))
      ("round_ne" :f32  (:f32))
      ("round_ni" :f32  (:f32))
      ("round_pi" :f32  (:f32))
      ("round_z"  :f32  (:f32))
      ("isnan"    :bool (:f32))
      ("isinf"    :bool (:f32))
      ("fcmp.oeq" :bool (:f32 :f32))
      ("fcmp.one" :bool (:f32 :f32))
      ("fcmp.olt" :bool (:f32 :f32))
      ("fcmp.ole" :bool (:f32 :f32))
      ("fcmp.ogt" :bool (:f32 :f32))
      ("fcmp.oge" :bool (:f32 :f32))
      ("fcmp.ueq" :bool (:f32 :f32))
      ("fcmp.une" :bool (:f32 :f32))
      ("fcmp.ult" :bool (:f32 :f32))
      ("fcmp.ule" :bool (:f32 :f32))
      ("fcmp.ugt" :bool (:f32 :f32))
      ("fcmp.uge" :bool (:f32 :f32))
      ("fcmp.ord" :bool (:f32 :f32))
      ("fcmp.uno" :bool (:f32 :f32))
      ("select"   :f32  (:bool :f32 :f32))
      ("and"      :bool (:bool :bool))
      ("or"       :bool (:bool :bool))
      ("xor"      :bool (:bool :bool))))

  (defvar *dxil-scalar-int-tiles* nil)
  (defvar *dxil-int-tiles* nil)
  (defvar *dxil-scalar-float-tiles* nil)
  (defvar *dxil-float-tiles* nil)

  (defun dxil-scalar-int-tiles ()
    (or *dxil-scalar-int-tiles*
        (setq *dxil-scalar-int-tiles*
              (remove nil (mapcar (lambda (s) (dxil-tile (first s) (second s) (third s) :lanes 1))
                                  *dxil-int-tile-specs*)))))

  (defun dxil-int-tiles ()
    (or *dxil-int-tiles*
        (setq *dxil-int-tiles*
              (remove nil (mapcar (lambda (s) (dxil-tile (first s) (second s) (third s) :lanes 4))
                                  *dxil-int-tile-specs*)))))

  (defun dxil-scalar-float-tiles (fenv)
    (or (cdr (assoc fenv *dxil-scalar-float-tiles* :test #'equal))
        (let ((tiles (remove nil
                             (mapcar (lambda (s)
                                       (let ((is-bool (equal (third s) '(:bool :bool))))
                                         (dxil-tile (first s) (second s) (third s)
                                                    :fenv (unless is-bool fenv) :lanes 1)))
                                     *dxil-float-tile-specs*))))
          (push (cons fenv tiles) *dxil-scalar-float-tiles*)
          tiles)))

  (defun dxil-float-tiles (fenv)
    (or (cdr (assoc fenv *dxil-float-tiles* :test #'equal))
        (let ((tiles (remove nil
                             (mapcar (lambda (s)
                                       (let ((is-bool (equal (third s) '(:bool :bool))))
                                         (dxil-tile (first s) (second s) (third s)
                                                    :fenv (unless is-bool fenv) :lanes 4)))
                                     *dxil-float-tile-specs*))))
          (push (cons fenv tiles) *dxil-float-tiles*)
          tiles)))

  (defun dxil-scalar-tile-cost (op kind)
    (let ((f (find-symbol "DXIL-OP-COST-UNITS" :isa.dxil)))
      (if (and f (fboundp f))
          (or (funcall f op (dxil-lane-type kind 1)) 1000000)
          1)))

  (defun dxil-tile-cost (op kind)
    (let ((f (find-symbol "DXIL-OP-COST-UNITS" :isa.dxil)))
      (if (and f (fboundp f))
          (or (funcall f op (dxil-lane-type kind 4)) 1000000)
          1)))

  (defun dxil-operand-value (kind x)
    (if (member kind '(:u32 :f32)) `(wrap 32 ,x) x))

  (defun dxil-float-leaf-p (expr kind leaves)
    (or (and (eq kind :f32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun dxil-scalar-leaf-p (expr kind leaves)
    (or (and (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))
        (and (eq kind :f32) (or (member expr leaves) (integerp expr)))))

  (define-isel-host :dxil-scalar
    :tiles dxil-scalar-int-tiles :leaf-p dxil-scalar-leaf-p
    :cost dxil-scalar-tile-cost :operand dxil-operand-value)

  (define-isel-host :dxil-int
    :tiles dxil-int-tiles :cost dxil-tile-cost :operand dxil-operand-value)

  (defun dxil-scalar-float-host (fenv)
    (list :tiles (lambda () (dxil-scalar-float-tiles fenv))
          :leaf-p #'dxil-float-leaf-p
          :cost #'dxil-scalar-tile-cost
          :operand #'dxil-operand-value))

  (defun dxil-float-host (fenv)
    (list :tiles (lambda () (dxil-float-tiles fenv))
          :leaf-p #'dxil-float-leaf-p
          :cost #'dxil-tile-cost
          :operand #'dxil-operand-value))

  ;; ---- DXIL bitcode plan emitter ----

  (defun dxil-emit-plan (m plan leaf-map)
    "Emit LLVM 3.7 / DXIL instructions for matcher PLAN into dxil-module M.
     LEAF-MAP is an alist ((leaf-sym . (kind . vref)) ...).
     Returns the resulting SSA value reference."
    (if (eq (car plan) :leaf)
        (let ((v (second plan)))
          (cond
            ((integerp v) (isa.dxil::dxil-const-i32 m (ldb (byte 32 0) v)))
            ((cdr (assoc v leaf-map :test #'equal)))
            (t (error "DXIL-EMIT-PLAN: unbound leaf ~S" v))))
        (let* ((op (second plan))
               (rkind (third plan))
               (okinds (fourth plan))
               (sub-plans (cddddr plan))
               (args (mapcar (lambda (sub ok)
                               (if (and (eq (car sub) :leaf) (integerp (second sub)))
                                   (let ((imm (second sub)))
                                     (ecase ok
                                       (:u32 (isa.dxil::dxil-const-i32 m (ldb (byte 32 0) imm)))
                                       (:f32 (isa.dxil::dxil-const-f32 m (ldb (byte 32 0) imm)))
                                       (:bool (isa.dxil::dxil-const-i1 m (if (= imm 0) 0 1)))))
                                   (dxil-emit-plan m sub leaf-map)))
                             sub-plans okinds)))
          (apply #'isa.dxil::dxil-emit-inst m op (dxil-lane-type rkind 1) args)))))

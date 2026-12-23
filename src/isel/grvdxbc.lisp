;;;; grvdxbc.lisp - grv's minimal DXBC back end: a straight-line compute graph lowered to a cs_5_0 container.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; grvdxil.lisp's sibling for Direct3D 11's bytecode, as much of it as the guest IRs' graphs ask (grvop.lisp's
;;;; GRV-OPS: loads, operations, one store), so that DXBC stays a host while no machine draws with it:
;;;;
;;;;   1. build time: cmake/grvdxbc.lisp proves each grv kind's plan on DXBC's forms (dxbc.lisp's tiles, the host
;;;;      table :dxbc-grv below: a float is its bits, a bool a mask of 0 or all ones, as DXBC's compares give and
;;;;      movc reads it), and DEFINE-GRVDXBC-PLANS turns them into GRVDXBC-EMIT-KIND. Floats, the exact model: a
;;;;      DXBC form whose meaning is only bounded (:ulp, :inexact: div, mad, sqrt, rsq, exp, log, sin, cos) is no
;;;;      plan, so its kind is expanded (grvexp.lisp: fdiv, fsqrt, fmad ...) or refused; a kind whose meaning makes
;;;;      a NaN gets the kit's quiet NaN where its form gives one (as grvdxil.lisp does);
;;;;   2. run time: GRVDXBC-COMPILE expands the graph, drops its dead nodes, and writes each live node in node
;;;;      order (isa.dxbc's emitter: each value a temporary's x): a constant, a load or a store of binding 0 (UAV
;;;;      u0) at a constant address, or its kind's plan.
;;;;
;;;; Refused (*GRVDXBC-WHY*, the kind in *GRVDXBC-WHY-KIND*): 1 a kind of no plan; 2 a kind this back end does not
;;;; lower: γ and θ, parameters, ids, atomics, barriers, images, the graphics stages, 64-bit values; 3 a binding
;;;; other than 0, or an address that is not a constant; 4 a capacity. Control flow, dynamic addresses and
;;;; constant buffers wait for a machine that draws with DXBC.

(in-package :isel)

;;; ---- build time: the host table and the plans' forms

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *grvdxbc-fenv* '(:denorm :preserve :nan :preserve) "the float environment: IEEE's")

  (defun grvdxbc-bits (k) (if (eq k :f32) :u32 k))

  (defun grvdxbc-approx-p (op rk oks)
    "is DXBC's OP only bounded (its meaning DXBC-ULP or DXBC-INEXACT)? (fsub, fneg, fabs: add's or mov's modifier)"
    (and (not (member op '("fsub" "fneg" "fabs" "isub") :test #'equal))
         (mentions-p (isa.dxbc:dxbc-sem-lambda op (dxbc-lane-type rk 1)
                                               :ops (mapcar (lambda (k) (dxbc-lane-type k 1)) oks) :fenv *grvdxbc-fenv*)
                     '(isa.dxbc::dxbc-ulp isa.dxbc::dxbc-inexact))))

  (defvar *grvdxbc-tiles* nil)

  (defun grvdxbc-tiles ()
    "dxbc.lisp's scalar tiles, a float operand or result a u32 of its bits (:dxbc-rkind keeps the result's kind),
     and isub: iadd with its second source negated (DXBC has no integer subtraction)"
    (or *grvdxbc-tiles*
        (setq *grvdxbc-tiles*
              (loop for tl in (append (dxbc-scalar-int-tiles) (dxbc-scalar-float-tiles *grvdxbc-fenv*)
                                      (list (list :op "isub" :rkind :u32 :params '(a b) :okinds '(:u32 :u32)
                                                  :body '(wrap 32 (- a b)) :lanes 1)))
                    for op = (getf tl :op) for rk = (getf tl :rkind) for oks = (getf tl :okinds)
                    collect (append (list :op op :rkind (grvdxbc-bits rk) :okinds (mapcar #'grvdxbc-bits oks)
                                          :dxbc-rkind rk)
                                    (and (grvdxbc-approx-p op rk oks) (list :approx t))
                                    (loop for (k v) on tl by #'cddr unless (member k '(:op :rkind :okinds))
                                          append (list k v)))))))

  (defun grvdxbc-leaf-p (expr kind leaves)
    (declare (ignore kind))
    (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFF))))

  (defun grvdxbc-cost (op kind) (dxbc-scalar-tile-cost (if (equal op "isub") "iadd" op) kind))

  (define-isel-host :dxbc-grv
    :tiles grvdxbc-tiles :leaf-p grvdxbc-leaf-p :cost grvdxbc-cost :operand dxbc-operand-value
    :bool-mask t :partial t :expand t :floats t :trees t)

  (defun gx-code-of (name) (isa.dxbc::dxbci-opcode (isa.dxbc:dxbc-find-inst name)))

  (defun grvdxbc-call (op args)
    "the emitter's call writing DXBC's OP (dxbc.lisp's modifier forms fsub, fneg, fabs: add or mov) on ARGS"
    (let ((tl (or (find op (grvdxbc-tiles) :key (lambda (tl) (getf tl :op)) :test #'equal)
                  (error "grvdxbc: no tile ~S" op))))
      (cond ((member op '("fsub" "isub") :test #'equal)
             `(isa.dxbc::dxbc-emit-op2 *gx-m* ,(if (equal op "fsub") 'isa.dxbc::+dxbc-op-add+ (gx-code-of "iadd"))
                                       ,@args ,(if (equal op "fsub") 1 0) 0 isa.dxbc::+dxbc-opmod-neg+))
            ((member op '("fneg" "fabs") :test #'equal)
             `(isa.dxbc::dxbc-emit-op1 *gx-m* isa.dxbc::+dxbc-op-mov+ ,@args 1
                                       ,(if (equal op "fneg") 'isa.dxbc::+dxbc-opmod-neg+ 'isa.dxbc::+dxbc-opmod-abs+)))
            (t (let* ((inst (isa.dxbc:dxbc-find-inst op)) (code (isa.dxbc::dxbci-opcode inst))
                      (flt (if (eq (getf tl :dxbc-rkind) :f32) 1 0)))
                 (if (= (isa.dxbc::dxbci-dst-count inst) 2)
                     `(,(if (= (length args) 1) 'isa.dxbc::dxbc-emit-dual1 'isa.dxbc::dxbc-emit-dual2)
                       *gx-m* ,code ,(isa.dxbc::dxbci-dst-slot inst) ,@args ,flt)
                     `(,(nth (length args) '(nil isa.dxbc::dxbc-emit-op1 isa.dxbc::dxbc-emit-op2
                                              isa.dxbc::dxbc-emit-op3 isa.dxbc::dxbc-emit-op4))
                       *gx-m* ,code ,@args ,flt)))))))

  (defun grvdxbc-gen (plan)
    "the form of PLAN's value: an operand's number, (:const n), or (form operand ...)"
    (cond ((integerp plan) `(gx-val (grv-arg-of x ,plan)))
          ((eq (car plan) :const) `(isa.dxbc::dxbc-const-u32 *gx-m* ,(ldb (byte 32 0) (second plan))))
          (t (grvdxbc-call (first plan) (mapcar #'grvdxbc-gen (rest plan))))))

  (defun grvdxbc-nan-p (name)
    "does kind NAME's meaning make an f32 NaN of its own (its outer IEEE primitive's)?"
    (let ((body (grv-kind-prop name :body)))
      (and (consp body) (eq (second body) :f32)
           (member (car body) '(fadd fsub fmul ffma fdiv fsqrt fminnum fmaxnum fexp2 flog2 fsin fcos fround-int fpow)))))

  (defmacro gx-code (name) "DXBC's opcode of NAME" (gx-code-of name))

  (defun grvdxbc-kind-form (name plan)
    `(setf (aref *gx-id* x)
           ,(if (and (not (eq *grv-float-model* :unsafe)) (grvdxbc-nan-p name))
                `(gx-canon-nan ,(grvdxbc-gen plan))
                (grvdxbc-gen plan))))

  (defparameter *grvdxbc-not-lowered*
    '("gamma" "theta" "out" "arg" "param" "group-id" "local-id" "barrier" "atomic-add" "atomic-and" "atomic-or"
      "image-load" "image-store" "input" "output" "cbank" "kill" "sample" "ddx" "ddy")
    "the kinds of a region, a dispatch or a graphics stage: refused (2)"))

(defmacro gx-not-lowered-p (k) `(or ,@(mapcar (lambda (n) `(= ,k ,(grv-kind-number n))) *grvdxbc-not-lowered*)))

(define-grv-expand-table grvdxbc :dxbc)

(defmacro define-grvdxbc-plans (host kinds fusions &optional expand)
  (declare (ignore host fusions))
  `(define-grv-plans grvdxbc :dxbc ,kinds nil ,expand :kind-fn grvdxbc-kind-form))

;;; ---- run time

(declaim (type (simple-array u32 (65536)) *gx-id*) (type u32 *grvdxbc-why* *grvdxbc-why-kind* *gx-bytes*))
(defvar *gx-m* (isa.dxbc:make-dxbc-module) "the container written last")
(defvar *gx-id* (make-array 65536 :element-type 'u32 :initial-element 0) "a node's value: its vref")
(defparameter *grvdxbc-why* 0 "0, or why the last graph was refused")
(defparameter *grvdxbc-why-kind* 0 "the kind refused")
(defparameter *gx-bytes* 0 "the bytes of the container written last")

(defun gx-refuse (why kind)
  (declare (type u32 why kind))
  (when (= *grvdxbc-why* 0) (setq *grvdxbc-why* why *grvdxbc-why-kind* kind))
  nil)

(defun gx-val (x) (declare (type u32 x)) (aref *gx-id* x))

(defun gx-canon-nan (v)
  "V, or the quiet NaN #x7FC00000 where V is a NaN (its magnitude past the infinity's)"
  (declare (type u32 v))
  (let* ((m *gx-m*)
         (mag (isa.dxbc::dxbc-emit-op2 m (gx-code "and") v (isa.dxbc::dxbc-const-u32 m #x7FFFFFFF) 0))
         (nan (isa.dxbc::dxbc-emit-op2 m (gx-code "ult") (isa.dxbc::dxbc-const-u32 m #x7F800000) mag 0)))
    (declare (type u32 mag nan))
    (isa.dxbc::dxbc-emit-op3 m (gx-code "movc") nan (isa.dxbc::dxbc-const-u32 m #x7FC00000) v 0)))

(defun gx-word (x)
  "the word index of a load's or store X's address, when it is a constant of binding 0; else refused"
  (declare (type u32 x))
  (let ((a (grv-arg-of x 1)))
    (declare (type u32 a))
    (if (and (= (grv-imm-of x) 0) (grv-const-p a))
        (ash (grv-imm-of a) -2)
        (progn (gx-refuse 3 (aref *grv-kind* x)) 0))))

(defun gx-node (x)
  (declare (type u32 x))
  (let ((k (aref *grv-kind* x)) (m *gx-m*))
    (declare (type u32 k))
    (cond ((or (= k (grv-kind "state0")) (= k (grv-kind "join"))) nil)
          ((or (= (aref *grv-type* x) +grv-u64+) (= (aref *grv-kind-wide* k) 1)) (gx-refuse 2 k))
          ((= k (grv-kind "const"))
           (setf (aref *gx-id* x)
                 (isa.dxbc::dxbc-const-u32 m (if (= (aref *grv-type* x) +grv-bool+)
                                                 (if (= (grv-imm-of x) 0) 0 #xFFFFFFFF)
                                                 (grv-imm-of x)))))
          ((= k (grv-kind "load")) (setf (aref *gx-id* x) (isa.dxbc::dxbc-emit-uav-load m (gx-word x))))
          ((= k (grv-kind "store")) (isa.dxbc::dxbc-emit-uav-store m (gx-word x) (gx-val (grv-arg-of x 2))))
          ((gx-not-lowered-p k) (gx-refuse 2 k))
          ((= (grvdxbc-emit-kind x) 0) (gx-refuse 1 k))))
  nil)

(defun grvdxbc-compile ()
  "the graph (its roots given) as a cs_5_0 container in (isa.dxbc::dxbcm-out *gx-m*) -> its bytes, or 0
   (*GRVDXBC-WHY*)"
  (setq *grvdxbc-why* 0 *grvdxbc-why-kind* 0 *gx-bytes* 0)
  (grv-expand-graph *grvdxbc-expanded* +grvdxbc-expand-slot+)
  (when (/= *grv-full* 0) (gx-refuse 4 0) (return-from grvdxbc-compile 0))
  (grv-dead)
  (setq *gx-m* (isa.dxbc:make-dxbc-module))
  (setf (isa.dxbc::dxbcm-num-threads-x *gx-m*) (ash 1 *grv-group-log2*))
  (dotimes (x *grv-n*)
    (when (and (= *grvdxbc-why* 0) (grv-live-p x))
      (gx-node x)))
  (when (/= *grvdxbc-why* 0) (return-from grvdxbc-compile 0))
  (let ((n (isa.dxbc::dxbc-finish *gx-m*)))
    (declare (type u32 n))
    (when (or (= n 0) (/= (isa.dxbc::dxbcm-overflow *gx-m*) 0))
      (gx-refuse 4 0)
      (return-from grvdxbc-compile 0))
    (setq *gx-bytes* n)
    n))

;;;; grvcuda.lisp - grv's minimal CUDA/PTX back end: a straight-line compute graph lowered to a PTX module.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; grvdxbc.lisp's sibling for NVIDIA's PTX ISA, as much of it as the guest IRs' graphs ask (grvop.lisp's
;;;; GRV-OPS: loads, operations, one store), so that CUDA/PTX stays a host while no machine draws with it:
;;;;
;;;;   1. build time: cmake/grvcuda.lisp proves each grv kind's plan on PTX's forms (cuda.lisp's scalar tiles,
;;;;      the host table :cuda-grv below: a float is its 32-bit pattern in %r, a bool a native predicate %p),
;;;;      and DEFINE-GRVCUDA-PLANS turns them into GRVCUDA-EMIT-KIND. Floats follow the exact model: a PTX
;;;;      form whose meaning is only bounded (:ulp, :inexact: *.approx.f, fma.rn.f) is no plan, so its kind is
;;;;      expanded (grvexp.lisp) or refused; a kind whose meaning makes a NaN gets the kit's quiet NaN where
;;;;      its form gives one (via setp.nan.f32 + selp.b32);
;;;;   2. run time: GRVCUDA-COMPILE expands the graph, drops its dead nodes, and writes each live node in node
;;;;      order (isa.cuda's static-Lisp PTX emitter): a constant, a load or a store of binding 0 (.param .u64
;;;;      buf0) at a constant address, or its kind's plan.
;;;;
;;;; Refused (*GRVCUDA-WHY*, the kind in *GRVCUDA-WHY-KIND*): 1 a kind of no plan; 2 a kind this back end does
;;;; not lower: γ and θ, parameters, ids, atomics, barriers, images, the graphics stages, 64-bit values; 3 a
;;;; binding other than 0, or an address that is not a constant; 4 a capacity.

(in-package :isel)

;;; ---- build time: the host table and the plans' forms

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *grvcuda-fenv* '(:denorm :preserve :nan :preserve) "the float environment: IEEE's")
  (defun grvcuda-bits (k) (if (eq k :f32) :u32 k))

  (defun grvcuda-approx-p (op rk oks)
    "is PTX's OP only bounded (its meaning CUDA-ULP or CUDA-INEXACT)?"
    (mentions-p (isa.cuda:cuda-sem-lambda op (cuda-lane-type rk 1)
                                          :ops (mapcar (lambda (k) (cuda-lane-type k 1)) oks)
                                          :fenv *grvcuda-fenv*)
                '(isa.cuda::cuda-ulp isa.cuda::cuda-inexact)))

  (defvar *grvcuda-tiles* nil)

  (defun grvcuda-tiles ()
    "cuda.lisp's scalar int and float tiles (plus int->float cvts), deduplicated on :op with :f32 mapped to :u32"
    (or *grvcuda-tiles*
        (let ((seen nil)
              (raw (append (cuda-scalar-int-tiles) (cuda-scalar-float-tiles *grvcuda-fenv*)
                           (remove nil (list (cuda-tile "cvt.rn.f.u" :f32 '(:u32) :fenv *grvcuda-fenv* :lanes 1)
                                             (cuda-tile "cvt.rn.f.s" :f32 '(:u32) :fenv *grvcuda-fenv* :lanes 1))))))
          (setq *grvcuda-tiles*
                (loop for tl in raw for op = (getf tl :op)
                      unless (member op seen :test #'equal)
                        collect (let ((rk (getf tl :rkind)) (oks (getf tl :okinds)))
                                  (push op seen)
                                  (append (list :op op :rkind (grvcuda-bits rk)
                                                :okinds (mapcar #'grvcuda-bits oks) :cuda-rkind rk)
                                          (and (grvcuda-approx-p op rk oks) (list :approx t))
                                          (loop for (k v) on tl by #'cddr
                                                unless (member k '(:op :rkind :okinds)) append (list k v)))))))))

  (defun grvcuda-leaf-p (expr kind leaves)
    (or (and (eq kind :u32) (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFF))))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (define-isel-host :cuda-grv
    :tiles grvcuda-tiles :leaf-p grvcuda-leaf-p :cost cuda-scalar-tile-cost :operand cuda-operand-value
    :partial t :expand t :floats t :trees t)

  (defun grvcuda-call (op arg-plans)
    "the static-Lisp emitter call writing PTX's OP on ARG-PLANS into *GC-BODY*"
    (let* ((tl (or (find op (grvcuda-tiles) :key (lambda (tl) (getf tl :op)) :test #'equal)
                   (error "grvcuda: no tile ~S" op)))
           (rk (getf tl :cuda-rkind)) (oks (getf tl :okinds))
           (mnem (isa.cuda::cuda-emit-op-ptx op (cuda-lane-type rk 1)))
           (vars (loop for i below (length arg-plans) collect (gensym "A"))))
      `(let* ,(loop for v in vars for ap in arg-plans for ok in oks collect `(,v ,(grvcuda-gen ap ok)))
         (declare (type u32 ,@vars))
         (isa.cuda::cuda-put-lit *gc-body* ,(concatenate 'string "    " mnem " "))
         (let ((d (gc-dst ,(if (eq rk :bool) 1 0))))
           (declare (type u32 d))
           ,@(loop for ok in oks for v in vars collect `(gc-arg ,(if (eq ok :bool) 1 0) ,v))
           (gc-end) d))))

  (defun grvcuda-gen (plan &optional (ekind :u32))
    "the form of PLAN's value: an operand's number, (:const n), or (form operand ...)"
    (cond ((integerp plan) `(gc-val (grv-arg-of x ,plan)))
          ((eq (car plan) :const)
           (if (eq ekind :bool) `(gc-const-bool ,(logand (second plan) 1))
               `(gc-const-u32 ,(ldb (byte 32 0) (second plan)))))
          (t (grvcuda-call (first plan) (rest plan)))))

  (defun grvcuda-nan-p (name)
    "does kind NAME's meaning make an f32 NaN of its own (its outer IEEE primitive's)?"
    (let ((body (grv-kind-prop name :body)))
      (and (consp body) (eq (second body) :f32)
           (member (car body) '(fadd fsub fmul ffma fdiv fsqrt fminnum fmaxnum fexp2 flog2 fsin fcos fround-int fpow)))))

  (defun grvcuda-kind-form (name plan)
    `(setf (aref *gc-id* x)
           ,(if (and (not (eq *grv-float-model* :unsafe)) (grvcuda-nan-p name))
                `(gc-canon-nan ,(grvcuda-gen plan (grv-kind-prop name :type)))
                (grvcuda-gen plan (grv-kind-prop name :type)))))

  (defparameter *grvcuda-not-lowered*
    '("gamma" "theta" "out" "arg" "param" "group-id" "local-id" "barrier" "atomic-add" "atomic-and" "atomic-or"
      "image-load" "image-store" "input" "output" "cbank" "kill" "sample" "ddx" "ddy")
    "the kinds of a region, a dispatch or a graphics stage: refused (2)"))

(defmacro gc-not-lowered-p (k) `(or ,@(mapcar (lambda (n) `(= ,k ,(grv-kind-number n))) *grvcuda-not-lowered*)))

(define-grv-expand-table grvcuda :cuda)

(defmacro define-grvcuda-plans (host kinds fusions &optional expand)
  (declare (ignore host fusions))
  `(define-grv-plans grvcuda :cuda ,kinds nil ,expand :kind-fn grvcuda-kind-form))

;;; ---- run time

(declaim (type (simple-array u32 (65536)) *gc-id*) (type u32 *grvcuda-why* *grvcuda-why-kind* *gc-bytes* *gc-insns*))
(defvar *gc-m* (isa.cuda:make-cuda-module) "the PTX module written last")
(defvar *gc-body* (isa.cuda:make-cuda-module) "instruction body scratch buffer (assembled after .reg counts)")
(defvar *gc-id* (make-array 65536 :element-type 'u32 :initial-element 0) "a node's value: its %r or %p index")
(defparameter *grvcuda-why* 0 "0, or why the last graph was refused")
(defparameter *grvcuda-why-kind* 0 "the kind refused")
(defparameter *gc-bytes* 0 "the byte length of the PTX module written last")
(defparameter *gc-insns* 0 "the PTX instruction count of the module written last")

(defun gc-refuse (why kind)
  (declare (type u32 why kind))
  (when (= *grvcuda-why* 0) (setq *grvcuda-why* why *grvcuda-why-kind* kind))
  nil)

(defun gc-val (x) (declare (type u32 x)) (aref *gc-id* x))
(defun gc-end () (isa.cuda::cuda-put-lit *gc-body* ";
"))
(defun gc-inc () (setq *gc-insns* (wrap 32 (+ *gc-insns* 1))))

(defun gc-dst (is-pred)
  (declare (type u8 is-pred))
  (gc-inc)
  (let ((d (if (= is-pred 1) (isa.cuda::cuda-alloc-pred *gc-body*) (isa.cuda::cuda-alloc-reg *gc-body*))))
    (declare (type u32 d))
    (isa.cuda::cuda-put-reg-ref *gc-body* is-pred d) d))

(defun gc-arg (is-pred reg)
  (declare (type u8 is-pred) (type u32 reg))
  (isa.cuda::cuda-put-lit *gc-body* ", ") (isa.cuda::cuda-put-reg-ref *gc-body* is-pred reg))

(defun gc-const-u32 (v) (declare (type u32 v)) (gc-inc) (isa.cuda::cuda-emit-const-u32 *gc-body* v))
(defun gc-const-bool (v) (declare (type u32 v)) (gc-inc) (isa.cuda::cuda-emit-const-pred *gc-body* v))

(defun gc-canon-nan (v)
  "V, or the quiet NaN #x7FC00000 where V is a NaN (via setp.nan.f32 + selp.b32)"
  (declare (type u32 v))
  (let ((q (gc-const-u32 #x7FC00000)))
    (declare (type u32 q))
    (isa.cuda::cuda-put-lit *gc-body* "    setp.nan.f32 ")
    (let ((nan (gc-dst 1)))
      (declare (type u32 nan))
      (gc-arg 0 v) (gc-arg 0 v) (gc-end)
      (isa.cuda::cuda-put-lit *gc-body* "    selp.b32 ")
      (let ((out (gc-dst 0)))
        (declare (type u32 out))
        (gc-arg 0 q) (gc-arg 0 v) (gc-arg 1 nan) (gc-end) out))))

(defun gc-addr (x)
  "the byte offset of load or store X's address when it is a constant of binding 0; else refused"
  (declare (type u32 x))
  (let ((a (grv-arg-of x 1)))
    (declare (type u32 a))
    (if (and (= (grv-imm-of x) 0) (grv-const-p a)) (grv-imm-of a) (progn (gc-refuse 3 (aref *grv-kind* x)) 0))))

(defun gc-node (x)
  (declare (type u32 x))
  (let ((k (aref *grv-kind* x)))
    (declare (type u32 k))
    (cond ((or (= k (grv-kind "state0")) (= k (grv-kind "join"))) nil)
          ((or (= (aref *grv-type* x) +grv-u64+) (= (aref *grv-kind-wide* k) 1)) (gc-refuse 2 k))
          ((= k (grv-kind "const"))
           (setf (aref *gc-id* x)
                 (if (= (aref *grv-type* x) +grv-bool+) (gc-const-bool (grv-imm-of x)) (gc-const-u32 (grv-imm-of x)))))
          ((= k (grv-kind "load")) (gc-inc) (setf (aref *gc-id* x) (isa.cuda::cuda-emit-global-load *gc-body* (gc-addr x))))
          ((= k (grv-kind "store")) (gc-inc) (isa.cuda::cuda-emit-global-store *gc-body* (gc-addr x) (gc-val (grv-arg-of x 2))))
          ((gc-not-lowered-p k) (gc-refuse 2 k))
          ((= (grvcuda-emit-kind x) 0) (gc-refuse 1 k))))
  nil)

(defun grvcuda-compile ()
  "the graph (its roots given) as a PTX module in *GC-M* -> its byte length, or 0 (*GRVCUDA-WHY*)"
  (setq *grvcuda-why* 0 *grvcuda-why-kind* 0 *gc-bytes* 0 *gc-insns* 0)
  (grv-expand-graph *grvcuda-expanded* +grvcuda-expand-slot+)
  (when (/= *grv-full* 0) (gc-refuse 4 0) (return-from grvcuda-compile 0))
  (grv-dead)
  (setq *gc-body* (isa.cuda:make-cuda-module) *gc-m* (isa.cuda:make-cuda-module))
  (dotimes (x *grv-n*) (when (and (= *grvcuda-why* 0) (grv-live-p x)) (gc-node x)))
  (when (/= *grvcuda-why* 0) (return-from grvcuda-compile 0))
  (when (/= (isa.cuda::cudm-overflow *gc-body*) 0) (gc-refuse 4 0) (return-from grvcuda-compile 0))
  (let ((n (isa.cuda::cuda-emit-buf-kernel *gc-m* *gc-body*)))
    (declare (type u32 n))
    (when (= n 0) (gc-refuse 4 0) (return-from grvcuda-compile 0))
    (setq *gc-bytes* n) n))

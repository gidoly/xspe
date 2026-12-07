;;;; sm89cuda.lisp - SM89 -> CUDA/PTX: BURS + SAT-proved instruction selection and PTX emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Reads SM89 scalar operations derived from DEFSM89 (src/isel/sm89.lisp)
;;;; and matches them onto :cuda-scalar via SM89-MATCH-SCALAR (BURS COVER +
;;;; generic shape-blind CEGIS + CDCL SAT PROVE-SAME). SM89->CUDA-TRANSLATE
;;;; emits a PTX module via CUDA-EMIT-PLAN.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(sm89cuda-ops sm89cuda-match-int sm89cuda-tilings
            sm89cuda-prove-all sm89->cuda-translate print-sm89cuda-tilings)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun sm89cuda-ops ()
    "Return (op rkind okinds) specs for every SM89 scalar tile derived from DEFSM89."
    (mapcar (lambda (tl) (list (getf tl :op) (getf tl :rkind) (getf tl :okinds)))
            (sm89-scalar-tiles)))

  (defvar *sm89cuda-match-cache* (make-hash-table :test 'equal))

  (defun sm89cuda-match-int (op)
    "Match an SM89 scalar tile OP onto :cuda-scalar; returns (values cost plan status)."
    (let ((hit (gethash op *sm89cuda-match-cache*)))
      (when hit (return-from sm89cuda-match-int (values (first hit) (second hit) (third hit)))))
    (let ((tl (or (find op (sm89-scalar-tiles) :key (lambda (x) (getf x :op)) :test #'equal)
                  (error "SM89CUDA-MATCH-INT: unknown SM89 scalar op ~S" op))))
      (multiple-value-bind (cost plan status)
          (sm89-match-scalar (getf tl :body) (getf tl :rkind)
                             (getf tl :params) (getf tl :okinds) nil
                             (isel-host :cuda-scalar))
        (setf (gethash op *sm89cuda-match-cache*) (list cost plan status))
        (values cost plan status))))

  (defun sm89cuda-tilings ()
    "Cover every SM89 scalar op onto CUDA/PTX."
    (mapcar (lambda (spec)
              (destructuring-bind (op rkind okinds) spec
                (multiple-value-bind (cost plan status) (sm89cuda-match-int op)
                  (list op :int rkind okinds cost plan status))))
            (sm89cuda-ops)))

  (defun sm89cuda-prove-all ()
    "Return (values proved total results) for all SM89 -> CUDA/PTX ops."
    (let* ((results (sm89cuda-tilings))
           (proved (count :proved results :key #'seventh)))
      (values proved (length results) results)))

  (defun sm89->cuda-translate (kernel-name ops)
    "Translate SM89 scalar SSA operations OPS ((dst sm89-op (arg ...)) ...) into PTX."
    (let ((m (isa.cuda:make-cuda-module))
          (env nil))
      (isa.cuda:cuda-emit-header m 8 0 80)
      (isa.cuda::cuda-put-str m (format nil ".visible .entry ~A () {~%" kernel-name))
      (isa.cuda:cuda-emit-reg m ".b32" "r" 64)
      (isa.cuda:cuda-emit-reg m ".pred" "p" 16)
      (dolist (entry ops)
        (destructuring-bind (dst op args) entry
          (let ((plan (nth-value 1 (sm89cuda-match-int op))))
            (unless plan
              (error "SM89->CUDA-TRANSLATE: no CUDA plan for SM89 op ~S" op))
            (let* ((tl (find op (sm89-scalar-tiles) :key (lambda (x) (getf x :op)) :test #'equal))
                   (leaf-map (mapcar (lambda (p a) (cons p (or (cdr (assoc a env :test #'equal)) a)))
                                     (getf tl :params) args)))
              (push (cons dst (cuda-emit-plan m plan leaf-map)) env)))))
      (isa.cuda:cuda-emit-entry-end m)
      (isa.cuda:cuda-module-text m)))

  (defun print-sm89cuda-tilings ()
    (let ((tilings (sm89cuda-tilings)) (*print-pretty* nil))
      (dolist (x tilings)
        (destructuring-bind (op kind rkind okinds cost plan status) x
          (declare (ignore kind rkind okinds))
          (format t "~S -> ~S (cost ~S, ~A)~%" op (and plan (plan-ssa plan)) cost status)))
      (format t "sm89->cuda: ~D/~D int/pred proved by SAT~%"
              (count :proved tilings :key #'seventh) (length tilings)))))

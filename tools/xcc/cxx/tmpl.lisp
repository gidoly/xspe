;;;; tmpl.lisp - the C++ checker's function templates and their instances [N4950] 13
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A function template of type parameters. Its declaration and the argument-independent parts of its
;;;; body are checked at its definition, with each parameter standing for a type of its own; each
;;;; instance is checked whole, its parameters standing for the deduced or given types, with the names
;;;; that the template's place sees. Class templates, specializations, packs, non-type parameters and
;;;; default template arguments are refused.

(in-package :xcc.cxx)

(defconstant +tp-cap+ 8 "the parameters of one template")
(defconstant +sp-cap+ 512)
(defarray *deduced* 16)
(defarray *sp-tmpl* +sp-cap+)
(defarray *sp-args* +sp-cap+)
(defarray *sp-ent* +sp-cap+)
(defarray *sp-params* +sp-cap+)
(defarray *sp-scope* +sp-cap+)
(defarray *sp-queued* +sp-cap+)
(defvar *nsp* 0)
(declaim (type (unsigned-byte 32) *nsp*))

(defun templates-reset () (setq *nsp* 0 *tscope* 0 *in-template* 0))

(defun dependent-p (ty)
  "does the type TY depend on a template parameter"
  (declare (type (unsigned-byte 32) ty))
  (let ((k (tkind ty)))
    (declare (type (unsigned-byte 32) k))
    (cond ((or (= k +tk-tparam+) (= k +tk-dep+)) t)
          ((= k +tk-array+) (or (= (ta ty) +dep-bound+) (dependent-p (elem ty))))
          ((or (= k +tk-ptr+) (= k +tk-lref+) (= k +tk-rref+)) (dependent-p (elem ty)))
          ((= k +tk-func+)
           (dotimes (i (tn ty))
             (when (dependent-p (targ ty i)) (return-from dependent-p t)))
           nil)
          (t nil))))

(defun dep-x ()
  "a type-dependent expression in a template body"
  (x0 +x-depval+ +t-dep+ +lvalue+ 0))

(defun dep-typed-x (ty)
  "a value-dependent expression of type TY"
  (declare (type (unsigned-byte 32) ty))
  (x0 +x-depval+ (deref-type ty)
      (cond ((= (tkind ty) +tk-lref+) +lvalue+)
            ((= (tkind ty) +tk-rref+) +xvalue+)
            (t +prvalue+))
      0))

(defun class-specialization (e targs n)
  (declare (type (unsigned-byte 32) e targs n))
  (fail +r-template-form+ n)
  (and (= e targs) 0)
  0)

;;; ---- declarations -------------------------------------------------------------------------------

(defun template-parameters (n count)
  "a scope with the COUNT type parameters of the template N, each a type of its own"
  (declare (type (unsigned-byte 32) n count))
  (let ((s (new-scope +s-param+ *scope* 0)))
    (declare (type (unsigned-byte 32) s))
    (dotimes (i count)
      (let ((p (kid n i)))
        (declare (type (unsigned-byte 32) p))
        (cond
          ((or (/= (nk p) +n-tparam+) (/= (nn p) 1)
               (tok-between 0 (t0 p) (t1 p) +k-ellipsis+)
               (and (/= (first-tk p) +k-class+) (/= (first-tk p) +k-typename+))
               (/= (leaf-tk (kid p 0)) +k-ident+))
           (fail +r-template-form+ p))
          (t (let ((sym (leaf-sym (kid p 0))))
               (declare (type (unsigned-byte 32) sym))
               (if (/= (scope-first s sym 0) 0)
                   (fail-name +r-redefinition+ p sym)
                   (scope-add s (new-entity +e-alias+ sym (mk0 +tk-tparam+ i) p) 0)))))))
    s))

(defun check-template (n)
  "a template declaration: the definition of a function template"
  (declare (type (unsigned-byte 32) n))
  (let ((count (- (nn n) 1)))
    (declare (type (unsigned-byte 32) count))
    (let ((decl (kid n count)) (save *scope*))
      (declare (type (unsigned-byte 32) decl save))
      (cond
        ((or (/= (sk save) +s-namespace+) (= count 0) (> count +tp-cap+) (/= (nk decl) +n-function+))
         (fail +r-template-form+ n))
        (t (setq *scope* (template-parameters n count))
           (when (= *bad* 0) (declare-template n count decl save))
           (setq *scope* save))))))

(defun declare-template (n count decl ns)
  "the template N of COUNT parameters and the function DECL, declared in the namespace scope NS"
  (declare (type (unsigned-byte 32) n count decl ns))
  (let ((specs (parse-specs decl 0)))
    (declare (type (unsigned-byte 32) specs))
    (let ((type *ds-type*) (flags *ds-flags*) (d (kid decl specs)) (body (kid decl (+ specs 1))))
      (declare (type (unsigned-byte 32) type flags d body))
      (cond
        ((/= *bad* 0))
        ((or (/= (nn decl) (+ specs 2)) (= type 0) (/= (nk d) +n-declarator+) (/= (nk body) +n-body+)
             (/= (logandc2 flags (logior +ds-constexpr+ +ds-inline+ +ds-static+)) 0)
             (= (leaf-tk (kid body 0)) +k-delete+) (= (leaf-tk (kid body 0)) +k-default+))
         (fail +r-template-form+ n))
        (t (let ((ty (declarator-type d type)))
             (declare (type (unsigned-byte 32) ty))
             (let ((sym (declared-name d)) (name *dn-name*) (params *dn-params*))
               (declare (type (unsigned-byte 32) sym name params))
               (cond
                 ((/= *bad* 0))
                 ((or (= params 0) (not (func-p ty)) (>= sym +sym-op+) (= sym (main-sym))
                      (> (nn name) 1) (has-auto (fn-ret ty)))
                  (fail +r-template-form+ d))
                 (t (dotimes (i (nn params))
                      (let ((p (kid params i)))
                        (declare (type (unsigned-byte 32) p))
                        (when (and (= (nk p) +n-param+) (/= (param-default p) 0))
                          (fail +r-template-form+ p))))
                    (let ((f (add-template ns sym ty count n)))
                      (declare (type (unsigned-byte 32) f))
                      (when (and (/= f 0) (= *bad* 0))
                        (check-template-def f params body *scope*))))))))))))

(defun add-template (ns sym ty count n)
  (declare (type (unsigned-byte 32) ns sym ty count n))
  (let ((e (scope-first ns sym 0)))
    (declare (type (unsigned-byte 32) e))
    (loop while (/= e 0)
          do (cond ((= (ek e) +e-ftmpl+)
                    (when (and (= (etype e) ty) (= (aref *en-size* e) count))
                      (fail-name +r-redefinition+ n sym)))
                   ((/= (ek e) +e-func+) (fail-name +r-conflict+ n sym)))
             (setq e (aref *en-next* e))))
  (if (/= *bad* 0)
      0
      (let ((f (new-entity +e-ftmpl+ sym ty n)))
        (declare (type (unsigned-byte 32) f))
        (scope-add ns f 0)
        (set-eflag f +ef-defined+)
        (setf (aref *en-size* f) count)
        f)))

(defun check-template-def (f params body tscope)
  "check the argument-independent parts of the function template F at its definition"
  (declare (type (unsigned-byte 32) f params body tscope))
  (let ((scope *scope*) (tscope0 *tscope*) (in *in-template*) (this *this*) (class *cur-class*)
        (fn *cur-fn*) (ret *ret*) (pat *ret-pattern*) (loops *loops*) (switches *switches*)
        (inits *inits*) (depth *depth*) (from *ntmp*) (ty (etype f)))
    (declare (type (unsigned-byte 32) scope tscope0 in this class fn ret pat loops switches
                   inits depth from ty))
    (setq *in-template* 1 *tscope* tscope *this* 0 *cur-class* 0 *cur-fn* f
          *ret* (fn-ret ty) *ret-pattern* (fn-ret ty) *loops* 0 *switches* 0 *inits* 0 *depth* 0
          *scope* (new-scope +s-block+ tscope 0))
    (declare-params f params)
    (let ((compound 0))
      (declare (type (unsigned-byte 32) compound))
      (dotimes (i (nn body))
        (let ((c (kid body i)))
          (declare (type (unsigned-byte 32) c))
          (cond ((= (nk c) +n-compound+) (setq compound c))
                ((= (nk c) +n-try+) (fail +r-exception+ c))
                (t (fail +r-construct+ c)))))
      (when (= compound 0) (fail +r-construct+ body))
      (when (= *bad* 0) (check-block compound)))
    (setf (aref *en-params* f) 0 (aref *en-init* f) 0)
    (setq *ntmp* from *scope* scope *tscope* tscope0 *in-template* in *this* this
          *cur-class* class *cur-fn* fn *ret* ret *ret-pattern* pat *loops* loops
          *switches* switches *inits* inits *depth* depth)))

;;; ---- instances ----------------------------------------------------------------------------------

(defun specialization (f n)
  "the instance of the template F for the types in *DEDUCED* -> its place + 1, 0 after a reason"
  (declare (type (unsigned-byte 32) f n))
  (let ((count (aref *en-size* f)))
    (declare (type (unsigned-byte 32) count))
    (dotimes (i *nsp*)
      (when (= (aref *sp-tmpl* i) f)
        (let ((same 1) (args (aref *sp-args* i)))
          (declare (type (unsigned-byte 32) same args))
          (dotimes (j count) (unless (= (pl args j) (aref *deduced* j)) (setq same 0)))
          (when (= same 1) (return-from specialization (+ i 1))))))
    (if (>= *nsp* +sp-cap+)
        (progn (fail +r-deep+ n) 0)
        (declare-instance f count n))))

(defun declare-instance (f count n)
  "the signature of a new instance, its parameters aliases of the types in *DEDUCED*"
  (declare (type (unsigned-byte 32) f count n))
  (let ((tn (aref *en-node* f)) (from *ntmp*) (i *nsp*))
    (declare (type (unsigned-byte 32) tn from i))
    (dotimes (j count) (tmp-push (aref *deduced* j)))
    (let ((args (lp-take from))
          (scope *scope*) (vis *vis*) (this *this*) (class *cur-class*) (fn *cur-fn*) (node *cur-node*)
          (naming *found-naming*) (tag *ds-tag*) (flags *ds-flags*) (type *ds-type*) (name *dn-name*)
          (params *dn-params*) (tscope *tscope*) (in *in-template*))
      (declare (type (unsigned-byte 32) args scope vis this class fn node naming tag flags type name
                     params tscope in))
      ;; its place is taken before its signature, which may name another instance
      (setf (aref *sp-tmpl* i) f (aref *sp-args* i) args (aref *sp-ent* i) 0 (aref *sp-queued* i) 0)
      (setq *nsp* (+ *nsp* 1))
      (setq *scope* (aref *en-scope* f) *vis* f *this* 0 *cur-fn* 0 *cur-class* 0 *tscope* 0
            *in-template* 0)
      (let ((s (new-scope +s-param+ *scope* 0)))
        (declare (type (unsigned-byte 32) s))
        (dotimes (j count)
          (let ((p (kid tn j)))
            (declare (type (unsigned-byte 32) p))
            (scope-add s (new-entity +e-alias+ (leaf-sym (kid p 0)) (pl args j) p) 0)))
        (setq *scope* s)
        (let* ((decl (kid tn count)) (specs (parse-specs decl 0))
               (d (kid decl specs)) (ty (declarator-type d *ds-type*)))
          (declare (type (unsigned-byte 32) decl specs d ty))
          (when (= *bad* 0)
            (let ((g (new-entity +e-func+ (esym f) ty tn)))
              (declare (type (unsigned-byte 32) g))
              (setf (aref *en-scope* g) s)
              (set-eflag g (logior +ef-defined+ +ef-instance+ +ef-internal+))
              (setf (aref *sp-ent* i) g (aref *sp-params* i) *dn-params* (aref *sp-scope* i) s)))))
      ;; a type that cannot be formed removes the candidate in C++: not done here, so no verdict
      (when (/= *bad* 0) (setq *bad* +r-substitution+))
      (setq *scope* scope *vis* vis *this* this *cur-class* class *cur-fn* fn *cur-node* node
            *found-naming* naming *ds-tag* tag *ds-flags* flags *ds-type* type *dn-name* name
            *dn-params* params *tscope* tscope *in-template* in)
      (if (= *bad* 0) (+ i 1) 0))))

(defun instance-type (spec)
  (declare (type (unsigned-byte 32) spec))
  (etype (aref *sp-ent* (- spec 1))))

(defun instantiate-function (f spec n)
  "the function that the instance SPEC of the template F is; its body waits to be checked"
  (declare (type (unsigned-byte 32) f spec n))
  (let* ((i (- spec 1)) (g (aref *sp-ent* i)))
    (declare (type (unsigned-byte 32) i g))
    (when (= (aref *sp-queued* i) 0)
      (setf (aref *sp-queued* i) 1)
      (let* ((tn (aref *en-node* f)) (decl (kid tn (aref *en-size* f))))
        (declare (type (unsigned-byte 32) tn decl))
        (queue-instance g (aref *sp-params* i) (last-kid decl) spec f n)))
    g))

;;; ---- deduction ----------------------------------------------------------------------------------

(defun tparams-in (ty depth)
  "the template parameters that TY names, a bit each"
  (declare (type (unsigned-byte 32) ty depth))
  (let ((k (tkind ty)) (m 0))
    (declare (type (unsigned-byte 32) k m))
    (cond ((= k +tk-tparam+) (setq m (ash 1 (ta ty))))
          ((> depth 32) (fail +r-deep+ 0))
          ((or (= k +tk-ptr+) (= k +tk-lref+) (= k +tk-rref+) (= k +tk-array+))
           (setq m (tparams-in (elem ty) (+ depth 1))))
          ((= k +tk-func+)
           (dotimes (i (tn ty)) (setq m (logior m (tparams-in (targ ty i) (+ depth 1)))))))
    m))

(defun deduce (f args nargs targs n)
  "deduce the arguments of the template F for a call -> its specialization, 0 when F is no candidate
   or after a reason"
  (declare (type (unsigned-byte 32) f args nargs targs n))
  (let* ((pattern (etype f)) (count (aref *en-size* f)) (np (fn-nparams pattern)) (given 0))
    (declare (type (unsigned-byte 32) pattern count np given))
    (when (or (< nargs np) (and (> nargs np) (not (fn-flag pattern +fn-variadic+))))
      (return-from deduce 0))
    (when (/= targs 0)
      (setq given (nn targs))
      (when (> given count) (return-from deduce 0)))
    (dotimes (i 16) (setf (aref *deduced* i) 0))
    (dotimes (i given)
      (let ((a (kid targs i)))
        (declare (type (unsigned-byte 32) a))
        (if (/= (nk a) +n-type-id+)
            (fail +r-template-form+ a)
            (let ((ty (type-of-type-id a)))
              (declare (type (unsigned-byte 32) ty))
              (setf (aref *deduced* i) ty)))))
    (let ((explicit (- (ash 1 given) 1)))
      (declare (type (unsigned-byte 32) explicit))
      (dotimes (i np)
        (let* ((p (fn-param pattern i)) (m (tparams-in p 0)) (x (pl args i)))
          (declare (type (unsigned-byte 32) p m x))
          (cond
            ((or (/= *bad* 0) (= (logandc2 m explicit) 0)))
            ((/= (logand m explicit) 0) (fail +r-template-form+ n))
            (t (let ((a (deduction-argument p x)))
                 (declare (type (unsigned-byte 32) a))
                 (unless (deduce-match (if (ref-p p) (elem p) (unqual p)) a 0)
                   (return-from deduce 0))))))))
    (dotimes (i count) (when (= (aref *deduced* i) 0) (return-from deduce 0)))
    (if (= *bad* 0) (specialization f n) 0)))

(defun deduction-argument (p x)
  "the type that P is deduced from for the argument X ([temp.deduct.call])"
  (declare (type (unsigned-byte 32) p x))
  (cond ((not (ref-p p)) (strip-top (value-type x)))
        ((and (= (tkind p) +tk-rref+)
              (or (= (tkind (elem p)) +tk-auto+) (= (tkind (elem p)) +tk-tparam+))
              (= (cv (elem p)) 0) (= (xcat x) +lvalue+))
         (lref-to (xty x)))
        (t (xty x))))

(defun deduce-match (p a depth)
  "match the type P, which holds auto or template parameters, against A: *DEDUCED*"
  (declare (type (unsigned-byte 32) p a depth))
  (let ((k (tkind p)))
    (declare (type (unsigned-byte 32) k))
    (cond
      ((> depth 32) nil)
      ((or (= k +tk-auto+) (= k +tk-tparam+))
       (let ((d (add-cv (strip-cv a) (logandc2 (cv-of a) (cv p))))
             (i (if (= k +tk-auto+) 0 (ta p))))
         (declare (type (unsigned-byte 32) d i))
         (cond ((= (aref *deduced* i) 0) (setf (aref *deduced* i) d) t)
               (t (= (aref *deduced* i) d)))))
      ((= k +tk-ptr+) (and (ptr-p a) (deduce-match (elem p) (elem a) (+ depth 1))))
      ((and (= k +tk-array+) (= (tkind a) +tk-array+) (= (ta p) (ta a)))
       (deduce-match (elem p) (elem a) (+ depth 1)))
      ;; a part that names no parameter is left to the conversions
      ((or (= k +tk-arith+) (= k +tk-void+) (= k +tk-class+) (= k +tk-enum+)) t)
      (t (fail +r-template-form+ 0) nil))))

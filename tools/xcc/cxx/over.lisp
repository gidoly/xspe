;;;; over.lisp - overload resolution, argument-dependent lookup, access and constructors [N4950] 12.2
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Candidates are on a stack, since the conversion of an argument can resolve a constructor. A
;;;; candidate is a function or an instance of a function template; its sequences are consecutive in
;;;; conv.lisp's store. Where two candidates would need partial ordering of templates, the call is
;;;; refused.

(in-package :xcc.cxx)

(defconstant +cand-cap+ 4096)
(defarray *cd-fn* +cand-cap+)        ; the function, or the template
(defarray *cd-type* +cand-cap+)      ; its function type, of an instance
(defarray *cd-targs* +cand-cap+)     ; of a template: the arguments, a list in *LP*
(defarray *cd-ics* +cand-cap+)
(defarray *cd-n* +cand-cap+)
(defarray *cd-ok* +cand-cap+)
(defvar *ncand* 0)
(declaim (type (unsigned-byte 32) *ncand*))

(defvar *cur-class* 0 "the class whose member is being checked, or 0")
(defvar *cur-fn* 0 "the function whose body is being checked, or 0")
(declaim (type (unsigned-byte 32) *cur-class* *cur-fn*))

(defconstant +rank-ignore+ 99 "the implicit object parameter of a static member function")

;;; ---- access -------------------------------------------------------------------------------------

(defun context-in-class (c)
  "is the current context inside a member of the class entity C, or of a class nested in it"
  (declare (type (unsigned-byte 32) c))
  (let ((k *cur-class*))
    (declare (type (unsigned-byte 32) k))
    (loop while (/= k 0)
          do (when (= k c) (return-from context-in-class t))
             (let ((s (aref *en-scope* k)))
               (declare (type (unsigned-byte 32) s))
               (setq k (if (= (sk s) +s-class+) (aref *s2-entity* s) 0)))))
  nil)

(defun check-access (e naming n)
  "the member E, named in the class NAMING (0: its own), from here ([class.access])"
  (declare (type (unsigned-byte 32) e naming n))
  (when (eflag e +ef-member+)
    (let* ((s (aref *en-scope* e))
           (c (if (= (sk s) +s-class+) (aref *s2-entity* s) 0))
           (acc (aref *en-access* e)))
      (declare (type (unsigned-byte 32) s c acc))
      (when (/= c 0)
        ;; each base on the way to the member's class
        (let ((k (if (= naming 0) c naming)))
          (declare (type (unsigned-byte 32) k))
          (loop while (and (/= k c) (/= k 0))
                do (unless (or (= (aref *en-baseacc* k) +acc-public+) (context-in-class k))
                     (fail-name +r-access+ n (esym e)))
                   (setq k (class-base k))))
        (cond ((= acc +acc-public+))
              ((context-in-class c))
              ((and (= acc +acc-protected+) (/= *cur-class* 0) (< (base-depth *cur-class* c) 100))
               ;; [class.protected]: through an object of the accessing class
               (unless (or (eflag e +ef-static+) (< (base-depth (if (= naming 0) c naming) *cur-class*) 100))
                 (fail-name +r-access+ n (esym e))))
              (t (fail-name +r-access+ n (esym e))))))))

;;; ---- argument-dependent lookup -------------------------------------------------------------------

(defun adl-namespace (ns sym)
  "the functions SYM of the namespace scope NS, added to what was found"
  (declare (type (unsigned-byte 32) ns sym))
  (let ((e (scope-first ns sym 0)))
    (declare (type (unsigned-byte 32) e))
    (loop while (/= e 0)
          do (let ((k (ek (resolve-using e))))
               (declare (type (unsigned-byte 32) k))
               (when (and (= k +e-ftmpl+) (> e *vis*)) (setq e 0))
               (when (/= e 0)
                 (when (or (= k +e-func+) (= k +e-ftmpl+)) (found-add e))
                 (setq e (aref *en-next* e)))))))

(defun adl-type (ty sym depth)
  "the associated namespaces of the type TY ([basic.lookup.argdep])"
  (declare (type (unsigned-byte 32) ty sym depth))
  (when (< depth 8)
    (let ((k (tkind ty)))
      (declare (type (unsigned-byte 32) k))
      (cond ((or (= k +tk-ptr+) (= k +tk-array+) (= k +tk-lref+) (= k +tk-rref+))
             (adl-type (elem ty) sym (+ depth 1)))
            ((= k +tk-func+) (dotimes (i (tn ty)) (adl-type (targ ty i) sym (+ depth 1))))
            ((or (= k +tk-class+) (= k +tk-enum+))
             (let* ((e (ta ty)) (s (aref *en-scope* e)))
               (declare (type (unsigned-byte 32) e s))
               (loop while (= (sk s) +s-class+) do (setq s (sparent s)))
               (when (= (sk s) +s-namespace+) (adl-namespace s sym))
               (when (= k +tk-class+)
                 (when (eflag e +ef-instance+) (fail +r-adl-template+ 0))
                 (let ((b (class-base e)))
                   (declare (type (unsigned-byte 32) b))
                   (when (/= b 0) (adl-type (etype b) sym (+ depth 1)))))))))))

(defun adl (sym args nargs)
  (declare (type (unsigned-byte 32) sym args nargs))
  (dotimes (i nargs) (adl-type (xty (pl args i)) sym 0)))

;;; ---- candidates ---------------------------------------------------------------------------------

(defun fn-nparams (ty) (declare (type (unsigned-byte 32) ty)) (- (tn ty) 1))
(defun fn-param (ty i) (declare (type (unsigned-byte 32) ty i)) (targ ty (+ i 1)))
(defun fn-ret (ty) (declare (type (unsigned-byte 32) ty)) (targ ty 0))
(defun fn-flag (ty f) (declare (type (unsigned-byte 32) ty f)) (/= (logand (ta ty) f) 0))

(defun fn-has-default (f i)
  (declare (type (unsigned-byte 32) f i))
  (let ((d (aref *en-defargs* f)))
    (declare (type (unsigned-byte 32) d))
    (and (/= d 0) (/= (pl d i) 0))))

(defun fn-is-member (f)
  "has F an implicit object parameter, or the place of one"
  (declare (type (unsigned-byte 32) f))
  (and (eflag f +ef-member+) (not (eflag f +ef-ctor+))))

(defun object-ics (f ty obj)
  "the sequence that binds the implicit object parameter of the member function F of type TY to OBJ"
  (declare (type (unsigned-byte 32) f ty obj))
  (setq *r-flags* 0 *r-depth* 0 *r-to* 0)
  (cond
    ((eflag f +ef-static+) +rank-ignore+)
    ((= obj 0) +rk-none+)
    (t (let* ((c (aref *s2-entity* (aref *en-scope* f)))
              (fcv (if (fn-flag ty +fn-const+) +const+ 0))
              (ot (xty obj)))
         (declare (type (unsigned-byte 32) c fcv ot))
         (setq *r-to* (add-cv (etype c) fcv)
               *r-flags* (logior +i-ref+ +i-nq+ (if (= (xcat obj) +lvalue+) 0 +i-rvalue+)))
         (cond ((/= (logandc2 (cv ot) fcv) 0) +rk-none+)
               ((= (ta ot) c) +rk-exact+)
               ((< (base-depth (ta ot) c) 100)
                (setq *r-depth* (base-depth (ta ot) c))
                +rk-conversion+)
               (t +rk-none+))))))

(defun add-candidate (f ty targs obj args nargs)
  "the candidate F of the function type TY; OBJ the object of a member call or 0"
  (declare (type (unsigned-byte 32) f ty targs obj args nargs))
  (let ((np (fn-nparams ty)) (variadic (fn-flag ty +fn-variadic+)) (ok 1))
    (declare (type (unsigned-byte 32) np ok))
    (when (and (> nargs np) (not variadic)) (setq ok 0))
    (when (< nargs np)
      (loop for i from nargs below np
            do (unless (fn-has-default f i) (setq ok 0))))
    (when (= ok 1)
      (if (>= *ncand* +cand-cap+)
          (fail +r-full+ 0)
          (let ((c *ncand*) (at *nics*))
            (declare (type (unsigned-byte 32) c at))
            (setq *ncand* (+ c 1))
            ;; sequences of constructors that a conversion resolves come after the ones of this
            ;; candidate: keep room for them first
            (let ((total (+ nargs 1)))
              (declare (type (unsigned-byte 32) total))
              (if (>= (+ *nics* total) +ics-cap+)
                  (fail +r-full+ 0)
                  (setq *nics* (+ *nics* total))))
            (setf (aref *cd-fn* c) f (aref *cd-type* c) ty (aref *cd-targs* c) targs (aref *cd-ics* c) at
                  (aref *cd-n* c) (+ nargs 1) (aref *cd-ok* c) 1)
            (let ((r (if (fn-is-member f) (object-ics f ty obj) +rank-ignore+)))
              (declare (type (unsigned-byte 32) r))
              (set-ics at r)
              (when (= r +rk-none+) (setf (aref *cd-ok* c) 0)))
            (dotimes (i nargs)
              (let ((r +rk-ellipsis+))
                (declare (type (unsigned-byte 32) r))
                (if (< i np)
                    (setq r (ics (pl args i) (fn-param ty i)))
                    (setq *r-flags* 0 *r-depth* 0 *r-to* 0))
                (set-ics (+ at i 1) r)
                (when (= r +rk-none+) (setf (aref *cd-ok* c) 0)))))))))

(defun set-ics (i rank)
  (declare (type (unsigned-byte 32) i rank))
  (when (< i +ics-cap+)
    (setf (aref *ic-rank* i) rank (aref *ic-flags* i) *r-flags* (aref *ic-to* i) *r-to*
          (aref *ic-depth* i) *r-depth*)))

(defun cand-better (a b)
  "is the candidate A a better function than B ([over.match.best])"
  (declare (type (unsigned-byte 32) a b))
  (let ((ia (aref *cd-ics* a)) (ib (aref *cd-ics* b)) (some 0))
    (declare (type (unsigned-byte 32) ia ib some))
    (dotimes (i (aref *cd-n* a))
      (unless (or (= (aref *ic-rank* (+ ia i)) +rank-ignore+) (= (aref *ic-rank* (+ ib i)) +rank-ignore+))
        (when (ics-better (+ ib i) (+ ia i)) (return-from cand-better nil))
        (when (ics-better (+ ia i) (+ ib i)) (setq some 1))))
    (cond ((= some 1) t)
          ((and (= (aref *cd-targs* a) 0) (/= (aref *cd-targs* b) 0)) t)
          (t nil))))

(defun best-candidate (from n sym)
  "the best viable candidate of those from FROM, or +CAND-CAP+ after a reason"
  (declare (type (unsigned-byte 32) from n sym))
  (let ((best +cand-cap+) (viable 0) (templates 0))
    (declare (type (unsigned-byte 32) best viable templates))
    (loop for c from from below *ncand*
          do (when (= (aref *cd-ok* c) 1)
               (setq viable (+ viable 1))
               (when (/= (aref *cd-targs* c) 0) (setq templates (+ templates 1)))
               (when (or (= best +cand-cap+) (cand-better c best)) (setq best c))))
    (cond ((= viable 0) (fail-name +r-no-viable+ n sym))
          (t (loop for c from from below *ncand*
                   do (when (and (= (aref *cd-ok* c) 1) (/= c best) (not (cand-better best c)))
                        (fail-name (if (>= templates 2) +r-partial-order+ +r-ambiguous+) n sym)
                        (return)))))
    (if (= *bad* 0) best +cand-cap+)))

;;; ---- constructors -------------------------------------------------------------------------------

(defvar *no-user* 0 "not 0: a conversion may not call a constructor ([over.best.ics])")
(declaim (type (unsigned-byte 32) *no-user*))

(defun same-class-arg (args nargs c)
  (declare (type (unsigned-byte 32) args nargs c))
  (and (= nargs 1)
       (let ((ty (xty (pl args 0))))
         (declare (type (unsigned-byte 32) ty))
         (and (class-p ty) (< (base-depth (ta ty) c) 100)))))

(defun add-ctor-candidates (c args nargs copy)
  "the constructors of the class entity C; COPY not 0 leaves the explicit ones out"
  (declare (type (unsigned-byte 32) c args nargs copy))
  (let ((e (scope-first (aref *en-members* c) +sym-ctor+ 0)))
    (declare (type (unsigned-byte 32) e))
    (loop while (/= e 0)
          do (unless (and (= copy 1) (eflag e +ef-explicit+))
               (add-candidate e (etype e) 0 0 args nargs))
             (setq e (aref *en-next* e)))))

(defun converting-ctor (x to)
  "the non-explicit constructor of the class type TO that converts X, or 0"
  (declare (type (unsigned-byte 32) x to))
  (let ((c (ta to)))
    (declare (type (unsigned-byte 32) c))
    (if (or (/= *no-user* 0) (/= (aref *en-state* c) 2) (not (cflag c +cf-user-ctor+)))
        0
        (let ((from *ncand*) (ics-from *nics*) (lp *ntmp*) (flags *r-flags*) (depth *r-depth*) (rto *r-to*)
              (best +cand-cap+) (f 0))
          (declare (type (unsigned-byte 32) from ics-from lp flags depth rto best f))
          (tmp-push x)
          (let ((args (lp-take lp)))
            (declare (type (unsigned-byte 32) args))
            (setq *no-user* 1)
            (add-ctor-candidates c args 1 1)
            (setq *no-user* 0))
          (let ((viable 0))
            (declare (type (unsigned-byte 32) viable))
            (loop for i from from below *ncand*
                  do (when (= (aref *cd-ok* i) 1)
                       (setq viable 1)
                       (when (or (= best +cand-cap+) (cand-better i best)) (setq best i))))
            (when (= viable 1)
              (loop for i from from below *ncand*
                    do (when (and (= (aref *cd-ok* i) 1) (/= i best) (not (cand-better best i)))
                         (fail +r-ambiguous+ 0)))
              (setq f (aref *cd-fn* best))))
          (setq *ncand* from *nics* ics-from *r-flags* flags *r-depth* depth *r-to* rto)
          f))))

(defun construct-one (f x to)
  "the class TO made by its constructor F of the one argument X"
  (declare (type (unsigned-byte 32) f x to))
  (let ((a (convert x (fn-param (etype f) 0))) (from *ntmp*) (ty (etype f)))
    (declare (type (unsigned-byte 32) a from ty))
    (when (eflag f +ef-deleted+) (fail +r-deleted+ 0))
    (check-access f 0 *cur-node*)
    (tmp-push a)
    (loop for i from 1 below (fn-nparams ty) do (tmp-push (default-arg f i)))
    (xnew +x-construct+ (unqual to) +prvalue+ f from)))

(defun construct (to args nargs copy n)
  "a prvalue of the class type TO from the arguments ARGS by a constructor"
  (declare (type (unsigned-byte 32) to args nargs copy n))
  (let ((c (ta to)))
    (declare (type (unsigned-byte 32) c))
    (cond
      ((/= (aref *en-state* c) 2) (fail +r-incomplete+ n) (xconst 0 (t-int)))
      ;; the copy or move constructor, which is the implicit one: a declared one is refused
      ((same-class-arg args nargs c)
       (when (eflag c +ef-deleted+) (fail +r-deleted+ n))
       (convert-class (pl args 0) (unqual to)))
      ((not (cflag c +cf-user-ctor+))
       (cond ((/= nargs 0) (fail +r-no-viable+ n) (xconst 0 (t-int)))
             (t (when (cflag c +cf-no-default+) (fail +r-need-init+ n))
                (x0 +x-construct+ (unqual to) +prvalue+ 0))))
      (t (let ((from *ncand*) (ics-from *nics*) (best 0))
           (declare (type (unsigned-byte 32) from ics-from best))
           (add-ctor-candidates c args nargs 0)
           (setq best (best-candidate from n (esym c)))
           (setq *ncand* from *nics* ics-from)
           (if (= best +cand-cap+)
               (xconst 0 (t-int))
               (let ((f (aref *cd-fn* best)) (ty (aref *cd-type* best)))
                 (declare (type (unsigned-byte 32) f ty))
                 (when (eflag f +ef-deleted+) (fail +r-deleted+ n))
                 (when (and (= copy 1) (eflag f +ef-explicit+)) (fail +r-no-convert+ n))
                 (check-access f 0 n)
                 (let ((list (call-args f ty args nargs)) (m *ntmp*))
                   (declare (type (unsigned-byte 32) list m))
                   (dotimes (i (arg-total ty nargs)) (tmp-push (pl list i)))
                   (xnew +x-construct+ (unqual to) +prvalue+ f m)))))))))

;;; ---- arguments ----------------------------------------------------------------------------------

(defun arg-total (ty nargs)
  (declare (type (unsigned-byte 32) ty nargs))
  (if (> (fn-nparams ty) nargs) (fn-nparams ty) nargs))

(defun vararg (x)
  "an argument for an ellipsis ([expr.call]): the default argument promotions"
  (declare (type (unsigned-byte 32) x))
  (let ((ty (value-type x)))
    (declare (type (unsigned-byte 32) ty))
    (cond ((class-p ty) (fail +r-construct+ 0) x)
          ((void-p ty) (fail +r-bad-operands+ 0) x)
          ((and (float-p ty) (= (ta ty) +a-float+)) (convert-std x (arith +a-double+)))
          (t (promoted x)))))

(defun call-args (f ty args nargs)
  "the arguments of a call of F converted to the parameters, with the defaults -> a list in *LP*"
  (declare (type (unsigned-byte 32) f ty args nargs))
  (let ((from *ntmp*) (np (fn-nparams ty)))
    (declare (type (unsigned-byte 32) from np))
    (dotimes (i (arg-total ty nargs))
      (let ((a (cond ((>= i nargs) (default-arg f i))
                     ((< i np) (convert (pl args i) (fn-param ty i)))
                     (t (vararg (pl args i))))))
        (declare (type (unsigned-byte 32) a))
        (tmp-push a)))
    (lp-take from)))

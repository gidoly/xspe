;;;; init.lisp - the C++ checker's initialization of objects and references [N4950] 9.4
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; INIT-OBJECT gives the checked initializer of an object: a converted expression, a construction, or
;;;; a list with one entry for each element. 0 is default-initialization that does nothing.

(in-package :xcc.cxx)

(defun aggregate-class-p (c)
  (declare (type (unsigned-byte 32) c))
  (not (or (cflag c +cf-user-ctor+) (cflag c +cf-not-aggregate+))))

(defun needs-ctor-p (c)
  "does default-initialization of an object of the class C do anything"
  (declare (type (unsigned-byte 32) c))
  (cflag c +cf-user-ctor+))

(defun default-init (ty n)
  "default-initialization of an object of type TY ([dcl.init.general])"
  (declare (type (unsigned-byte 32) ty n))
  (let ((k (tkind ty)) (x ty))
    (declare (type (unsigned-byte 32) k x))
    (cond
      ((= k +tk-lref+) (fail +r-need-init+ n) 0)
      ((= k +tk-rref+) (fail +r-need-init+ n) 0)
      ((dependent-p ty) 0)
      (t
       (loop while (array-p x) do (setq x (elem x)))
       (cond
         ((class-p x)
          (let ((c (ta x)))
            (declare (type (unsigned-byte 32) c))
            (cond ((/= (aref *en-state* c) 2) (fail +r-incomplete+ n) 0)
                  ((needs-ctor-p c)
                   (let ((v (construct (unqual x) 0 0 0 n)))
                     (declare (type (unsigned-byte 32) v))
                     (if (array-p ty) (x1 +x-initlist+ ty +prvalue+ 1 v) v)))
                  (t (when (cflag c +cf-no-default+) (fail +r-need-init+ n))
                     (when (and (/= (cv-of ty) 0) (cflag c +cf-const-default+)) (fail +r-need-init+ n))
                     (x0 +x-construct+ (strip-cv ty) +prvalue+ 0)))))
         (t (when (/= (logand (cv-of ty) +const+) 0) (fail +r-need-init+ n))
            0))))))

(defun value-init (ty n)
  "value-initialization: zero, or a construction"
  (declare (type (unsigned-byte 32) ty n))
  (cond
    ((ref-p ty) (fail +r-need-init+ n) (bad-x))
    ((dependent-p ty) (dep-typed-x ty))
    ((class-p ty)
     (let ((c (ta ty)))
       (declare (type (unsigned-byte 32) c))
       (cond ((/= (aref *en-state* c) 2) (fail +r-incomplete+ n) (bad-x))
             ((needs-ctor-p c) (construct (unqual ty) 0 0 0 n))
             (t (when (cflag c +cf-no-default+) (fail +r-need-init+ n))
                (x0 +x-zero+ (unqual ty) +prvalue+ 0)))))
    ((array-p ty) (x0 +x-initlist+ ty +prvalue+ 0))
    ((or (void-p ty) (func-p ty) (ref-p ty)) (fail +r-need-init+ n) (bad-x))
    (t (x0 +x-zero+ (unqual ty) +prvalue+ 0))))

;;; ---- narrowing ----------------------------------------------------------------------------------

(defun int-fits (v from to)
  "does the value V of the arithmetic type FROM have the same value as TO"
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) from to))
  (let ((w (norm-val v to))
        (vneg (and (a-signed from) (neg-p v))))
    (declare (type (unsigned-byte 64) w))
    (and (= w v) (eq vneg (and (a-signed to) (neg-p w))))))

(defun all-values-fit (from to)
  "has TO every value of the integral type FROM"
  (declare (type (unsigned-byte 32) from to))
  (cond ((= to +a-bool+) (= from +a-bool+))
        ((eq (a-signed from) (a-signed to)) (>= (a-bits to) (a-bits from)))
        ((a-signed from) nil)
        (t (> (a-bits to) (a-bits from)))))

(defun check-narrowing (x to n)
  "the conversion of X to TO in braces is no narrowing conversion ([dcl.init.list])"
  (declare (type (unsigned-byte 32) x to n))
  (let ((from (value-type x)) (ty (unqual to)))
    (declare (type (unsigned-byte 32) from ty))
    (when (and (= *bad* 0) (/= from ty) (arith-p ty)
               (not (dependent-p from)) (not (dependent-p ty)))
      (cond
        ((or (ptr-p from) (= (tkind from) +tk-nullptr+)) (fail +r-narrowing+ n))
        ((float-p from)
         (cond ((float-p ty)
                (when (and (= (ta from) +a-double+) (= (ta ty) +a-float+)) (fail +r-narrowing+ n)))
               (t (fail +r-narrowing+ n))))
        ((or (integral-p from) (enum-p from))
         (let ((a (int-arith from)) (v (rvalue x)))
           (declare (type (unsigned-byte 32) a v))
           (setq *cfail* 0)
           (let ((value (ceval v 0)) (constant (= *cfail* 0))
                 (dep (and (= *cfail* +cf-dep+) (= *in-template* 1))))
             (declare (type (unsigned-byte 64) value))
             (setq *cfail* 0)
             (cond
               (dep)
               ((float-p ty)
                (unless (and constant (< (magnitude value) (if (= (ta ty) +a-float+) 16777216 9007199254740992)))
                  (fail +r-narrowing+ n)))
               ((all-values-fit a (ta ty)))
               ((and constant (int-fits value a (ta ty))))
               (t (fail +r-narrowing+ n))))))))))

;;; ---- braces -------------------------------------------------------------------------------------

(defun check-items (b)
  "no designator and no pack in the braced list B"
  (declare (type (unsigned-byte 32) b))
  (dotimes (i (nn b))
    (let ((k (nk (kid b i))))
      (declare (type (unsigned-byte 32) k))
      (when (or (= k +n-designated+) (= k +n-expand+)) (fail +r-init-list+ (kid b i))))))

(defun init-element (ty item)
  "an element of type TY of a braced list from its item"
  (declare (type (unsigned-byte 32) ty item))
  (cond
    ((/= *bad* 0) (bad-x))
    ((= (nk item) +n-braced+) (init-braced ty item))
    ((and (array-p ty) (= (nk item) +n-string-list+)) (init-string ty item))
    ((array-p ty) (fail +r-init-list+ item) (bad-x))
    (t (let ((x (check-expr item)))
         (declare (type (unsigned-byte 32) x))
         (setq *cur-node* item)
         (cond
           ((/= *bad* 0) x)
           ((or (dependent-p (xty x)) (dependent-p ty)) (dep-typed-x ty))
           ((ref-p ty) (convert x ty))
           ;; an aggregate member from an expression that is not of its class would elide braces
           ((and (class-p ty) (aggregate-class-p (ta ty))
                 (not (and (class-p (xty x)) (< (base-depth (ta (xty x)) (ta ty)) 100))))
            (fail +r-init-list+ item) x)
           (t (check-narrowing x ty item)
              (convert x ty)))))))

(defun init-string (ty item)
  "a char array from a string literal"
  (declare (type (unsigned-byte 32) ty item))
  (let ((x (check-expr item)))
    (declare (type (unsigned-byte 32) x))
    (cond ((/= *bad* 0) x)
          ((not (and (arith-p (elem ty)) (let ((a (ta (elem ty))))
                                           (declare (type (unsigned-byte 32) a))
                                           (or (= a +a-char+) (= a +a-schar+) (= a +a-uchar+)))))
           (fail +r-no-convert+ item) x)
          ((and (/= (ta ty) +no-bound+) (< (ta ty) (ta (xty x)))) (fail +r-excess-init+ item) x)
          (t (x1 +x-load+ (array-of (unqual (elem ty)) (if (= (ta ty) +no-bound+) (ta (xty x)) (ta ty)))
                 +prvalue+ 0 x)))))

(defun init-braced (ty b)
  "list-initialization of a non-reference of type TY from the braced list B"
  (declare (type (unsigned-byte 32) ty b))
  (check-items b)
  (setq *cur-node* b)
  (let ((count (nn b)) (k (tkind ty)))
    (declare (type (unsigned-byte 32) count k))
    (cond
      ((/= *bad* 0) (bad-x))
      ((dependent-p ty)
       (dotimes (i count)
         (let ((it (kid b i)))
           (declare (type (unsigned-byte 32) it))
           (if (= (nk it) +n-braced+)
               (init-braced +t-dep+ it)
               (check-expr it))))
       (if (and (= k +tk-array+) (= (ta ty) +no-bound+))
           (dep-typed-x (array-of (elem ty) (if (> count 0) count +dep-bound+)))
           (dep-typed-x ty)))
      ((= k +tk-array+)
       (cond
         ((and (= count 1) (= (nk (kid b 0)) +n-string-list+) (arith-p (elem ty))) (init-string ty (kid b 0)))
         ((and (/= (ta ty) +no-bound+) (> count (ta ty))) (fail +r-excess-init+ b) (bad-x))
         (t (let ((m *ntmp*) (e (elem ty)))
              (declare (type (unsigned-byte 32) m e))
              (dotimes (i count)
                (let ((v (init-element e (kid b i))))
                  (declare (type (unsigned-byte 32) v))
                  (tmp-push v)))
              ;; the elements that the list leaves out
              (when (and (/= (ta ty) +no-bound+) (< count (ta ty)))
                (let ((x e))
                  (declare (type (unsigned-byte 32) x))
                  (loop while (array-p x) do (setq x (elem x)))
                  (cond ((ref-p e) (fail +r-need-init+ b))
                        ((and (class-p x) (needs-ctor-p (ta x))) (fail +r-init-list+ b)))))
              (setq *cur-node* b)
              (xnew +x-initlist+ (array-of e (if (= (ta ty) +no-bound+) count (ta ty))) +prvalue+ 0 m)))))
      ((= k +tk-class+) (init-braced-class ty b))
      ((or (= k +tk-lref+) (= k +tk-rref+) (= k +tk-void+) (= k +tk-func+)) (fail +r-init-list+ b) (bad-x))
      ((= count 0) (x0 +x-zero+ (unqual ty) +prvalue+ 0))
      ((> count 1) (fail +r-excess-init+ b) (bad-x))
      ((= (nk (kid b 0)) +n-braced+) (fail +r-init-list+ b) (bad-x))
      (t (let ((x (check-expr (kid b 0))))
           (declare (type (unsigned-byte 32) x))
           (setq *cur-node* b)
           (cond ((/= *bad* 0) x)
                 (t (check-narrowing x ty b)
                    (convert x (unqual ty)))))))))

(defun init-braced-class (ty b)
  (declare (type (unsigned-byte 32) ty b))
  (let ((c (ta ty)) (count (nn b)))
    (declare (type (unsigned-byte 32) c count))
    (cond
      ((/= (aref *en-state* c) 2) (fail +r-incomplete+ b) (bad-x))
      ((aggregate-class-p c)
       (cond
         ((= count 0) (value-init ty b))
         (t (let ((m *ntmp*) (field (first-field c)) (i 0))
              (declare (type (unsigned-byte 32) m field i))
              ;; one expression of the class itself copies it
              (when (and (= count 1) (/= (nk (kid b 0)) +n-braced+))
                (let ((x (check-expr (kid b 0))))
                  (declare (type (unsigned-byte 32) x))
                  (when (and (= *bad* 0) (dependent-p (xty x)))
                    (return-from init-braced-class (dep-typed-x ty)))
                  (when (and (= *bad* 0) (class-p (xty x)) (< (base-depth (ta (xty x)) c) 100))
                    (return-from init-braced-class (convert x (unqual ty))))))
              (when (/= (class-base c) 0) (fail +r-init-list+ b))
              (loop while (and (< i count) (= *bad* 0))
                    do (cond ((= field 0) (fail +r-excess-init+ b))
                             (t (let ((v (init-element (etype field) (kid b i))))
                                  (declare (type (unsigned-byte 32) v))
                                  (tmp-push v))
                                (setq field (next-field c field) i (+ i 1)))))
              (loop while (/= field 0)
                    do (check-left-out field b)
                       (setq field (next-field c field)))
              (setq *cur-node* b)
              (xnew +x-initlist+ (unqual ty) +prvalue+ 0 m)))))
      (t (let ((m *ntmp*))
           (declare (type (unsigned-byte 32) m))
           (dotimes (i count)
             (cond ((= (nk (kid b i)) +n-braced+) (fail +r-init-list+ (kid b i)) (tmp-push (bad-x)))
                   (t (let ((x (check-expr (kid b i))))
                        (declare (type (unsigned-byte 32) x))
                        (tmp-push x)))))
           (let ((args (lp-take m)))
             (declare (type (unsigned-byte 32) args))
             (setq *cur-node* b)
             (cond
               ((/= *bad* 0) (bad-x))
               ((and (= *in-template* 1) (args-dep-p args count)) (dep-typed-x ty))
               (t (let ((r (construct (unqual ty) args count 0 b)))
                    (declare (type (unsigned-byte 32) r))
                    ;; the conversions of the arguments may not narrow
                    (when (and (= *bad* 0) (= (xop r) +x-construct+) (/= (xa r) 0))
                      (dotimes (i count)
                        (check-narrowing (pl args i) (fn-param (etype (xa r)) i) b)))
                    r)))))))))

(defun check-left-out (field n)
  "the member FIELD that a braced list leaves out"
  (declare (type (unsigned-byte 32) field n))
  (when (= (aref *en-init* field) 0)
    (let ((ty (etype field)))
      (declare (type (unsigned-byte 32) ty))
      (when (ref-p ty) (fail +r-need-init+ n))
      (loop while (array-p ty) do (setq ty (elem ty)))
      (when (and (class-p ty) (needs-ctor-p (ta ty))) (fail +r-init-list+ n)))))

;;; ---- an object's initializer --------------------------------------------------------------------

(defun init-object (ty init n)
  "the checked initializer of an object or reference of type TY from the node INIT, 0 for none"
  (declare (type (unsigned-byte 32) ty init n))
  (setq *cur-node* n)
  (cond
    ((= init 0) (default-init ty n))
    ((= (nk init) +n-braced+) (init-list-form ty init))
    ((/= (nk init) +n-init+) (fail +r-construct+ init) 0)
    (t
     (let ((copy (= (first-tk init) +k-eq+)))
       (cond
         ((and copy (= (nn init) 1) (= (nk (kid init 0)) +n-braced+)) (init-list-form ty (kid init 0)))
         (copy (init-expr ty (kid init 0) 1))
         ((array-p ty) (fail +r-init-list+ init) 0)
         ((dependent-p ty)
          (check-args init 0)
          (if (/= *bad* 0) 0 (dep-typed-x ty)))
         ((class-p ty)
          (let ((args (check-args init 0)) (nargs (nn init)))
            (declare (type (unsigned-byte 32) args nargs))
            (setq *cur-node* init)
            (cond ((/= *bad* 0) 0)
                  ((and (= *in-template* 1) (args-dep-p args nargs)) (dep-typed-x ty))
                  (t (construct (unqual ty) args nargs 0 init)))))
         ((/= (nn init) 1) (fail +r-excess-init+ init) 0)
         (t (init-expr ty (kid init 0) 0)))))))

(defun init-list-form (ty b)
  "T x{...} and T x = {...}"
  (declare (type (unsigned-byte 32) ty b))
  (cond ((ref-p ty)
         (cond ((/= (nn b) 1) (fail +r-init-list+ b) 0)
               ((= (nk (kid b 0)) +n-braced+) (fail +r-init-list+ b) 0)
               (t (check-items b)
                  (let ((x (check-expr (kid b 0))))
                    (declare (type (unsigned-byte 32) x))
                    (setq *cur-node* b)
                    (cond ((/= *bad* 0) 0)
                          ((= (strip-cv (elem ty)) (strip-cv (xty x))) (convert x ty))
                          (t (check-narrowing x (elem ty) b) (convert x ty)))))))
        (t (init-braced ty b))))

(defun init-expr (ty e copy)
  "an object of type TY from the expression node E"
  (declare (type (unsigned-byte 32) ty e copy))
  (cond
    ((and (array-p ty) (= (nk e) +n-string-list+))
     (if (dependent-p ty)
         (progn (check-expr e) (dep-typed-x ty))
         (init-string ty e)))
    ((array-p ty) (fail +r-init-list+ e) 0)
    (t (let ((x (check-expr e)))
         (declare (type (unsigned-byte 32) x))
         (setq *cur-node* e)
         (cond ((/= *bad* 0) 0)
               ;; direct-initialization of bool may take nullptr
               ((and (= copy 0) (= (strip-cv ty) (t-bool)) (= (tkind (xty x)) +tk-nullptr+)) (to-bool x))
               (t (convert x ty)))))))

(defun default-arg (f i)
  "the default argument I of the function F, checked where it was declared"
  (declare (type (unsigned-byte 32) f i))
  (let ((d (aref *en-defargs* f)))
    (declare (type (unsigned-byte 32) d))
    (cond
      ((or (= d 0) (= (pl d i) 0)) (fail +r-arg-count+ 0) (bad-x))
      ((> *depth* 100) (fail +r-deep+ 0) (bad-x))
      (t (let ((scope *scope*) (vis *vis*) (this *this*) (fn *cur-fn*) (class *cur-class*)
               (node *cur-node*) (naming *found-naming*) (s (aref *en-scope* f)) (x 0))
           (declare (type (unsigned-byte 32) scope vis this fn class node naming s x))
           (setq *scope* s *vis* f *this* 0 *cur-fn* 0
                 *cur-class* (if (= (sk s) +s-class+) (aref *s2-entity* s) 0)
                 *depth* (+ *depth* 1))
           (setq x (init-expr (fn-param (etype f) i) (pl d i) 1))
           (setq *scope* scope *vis* vis *this* this *cur-fn* fn *cur-class* class *cur-node* node
                 *found-naming* naming *depth* (- *depth* 1))
           x)))))

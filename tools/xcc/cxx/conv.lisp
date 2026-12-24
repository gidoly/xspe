;;;; conv.lisp - implicit conversion sequences: what converts, how well, and the nodes of a conversion
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ICS says whether an expression converts to a type and how good the sequence is ([over.best.ics],
;;;; [over.ics.rank]). CONVERT builds its nodes. Both read the same rules, so overload resolution and
;;;; initialization cannot disagree. No class has a conversion function: a declaration of one is
;;;; refused, so a class converts only to itself and its bases.

(in-package :xcc.cxx)

(defconstant +rk-exact+ 0)
(defconstant +rk-promotion+ 1)
(defconstant +rk-conversion+ 2)
(defconstant +rk-user+ 3)
(defconstant +rk-ellipsis+ 4)
(defconstant +rk-none+ 9)

(defconstant +i-qual+ 1 "a qualification conversion: not the identity")
(defconstant +i-ref+ 2 "a reference binding")
(defconstant +i-rref+ 4 "of an rvalue reference")
(defconstant +i-rvalue+ 8 "to an rvalue")
(defconstant +i-ptrbool+ 16 "a pointer or nullptr to bool")
(defconstant +i-fixed+ 32 "the promotion of an enumeration to other than its fixed underlying type")
(defconstant +i-nq+ 64 "an implicit object parameter of a function with no ref-qualifier")

(defconstant +ics-cap+ 65536)
(defarray *ic-rank* +ics-cap+)
(defarray *ic-flags* +ics-cap+)
(defarray *ic-to* +ics-cap+)         ; the target type, of a reference what it refers to
(defarray *ic-depth* +ics-cap+)      ; derived to base: the classes passed; to void*: 100
(defvar *nics* 0)
(declaim (type (unsigned-byte 32) *nics*))

(defvar *r-flags* 0)
(defvar *r-depth* 0)
(defvar *r-to* 0)
(declaim (type (unsigned-byte 32) *r-flags* *r-depth* *r-to*))

(defun class-base (c)
  "the base class entity of the class C, or 0"
  (declare (type (unsigned-byte 32) c))
  (aref *en-link* c))

(defun base-depth (d b)
  "the steps from the class entity D up to its base B, 0 when D is B, or 100 when B is no base"
  (declare (type (unsigned-byte 32) d b))
  (let ((c d) (n 0))
    (declare (type (unsigned-byte 32) c n))
    (loop while (and (/= c 0) (/= c b) (< n 100)) do (setq c (class-base c) n (+ n 1)))
    (if (= c b) n 100)))

(defun derived-p (d b)
  "is the class type D derived from the class type B, not the same"
  (declare (type (unsigned-byte 32) d b))
  (and (class-p d) (class-p b) (/= (ta d) (ta b)) (< (base-depth (ta d) (ta b)) 100)))

(defun accessible-base (d b)
  "is each step from class entity D to B public"
  (declare (type (unsigned-byte 32) d b))
  (let ((c d))
    (declare (type (unsigned-byte 32) c))
    (loop while (and (/= c 0) (/= c b))
          do (when (/= (aref *en-baseacc* c) +acc-public+) (return-from accessible-base nil))
             (setq c (class-base c)))
    t))

(defun to-base (x b)
  "the glvalue X of a derived class as its base class type B"
  (declare (type (unsigned-byte 32) x b))
  (let ((ty (xty x)))
    (declare (type (unsigned-byte 32) ty))
    (cond ((= (unqual ty) (unqual b)) x)
          (t (unless (accessible-base (ta ty) (ta b)) (fail +r-access+ 0))
             (x1 +x-base+ (add-cv (unqual b) (cv ty)) (xcat x) 0 x)))))

(defun value-type (x)
  "the type of X after lvalue-to-rvalue, array-to-pointer and function-to-pointer"
  (declare (type (unsigned-byte 32) x))
  (let ((ty (xty x)))
    (declare (type (unsigned-byte 32) ty))
    (cond ((array-p ty) (ptr-to (elem ty)))
          ((func-p ty) (ptr-to ty))
          ((class-p ty) ty)
          (t (unqual ty)))))

(defun rvalue (x)
  "X as a prvalue: loaded, or decayed"
  (declare (type (unsigned-byte 32) x))
  (let ((ty (xty x)))
    (declare (type (unsigned-byte 32) ty))
    (cond ((array-p ty) (x1 +x-conv+ (ptr-to (elem ty)) +prvalue+ +cv-array+ x))
          ((func-p ty) (x1 +x-conv+ (ptr-to ty) +prvalue+ +cv-funcptr+ x))
          ((= (xcat x) +prvalue+) x)
          (t (when (and (class-p ty) (= (aref *en-state* (ta ty)) 2) (eflag (ta ty) +ef-deleted+))
               (fail +r-deleted+ 0))
             (x1 +x-load+ (if (class-p ty) ty (unqual ty)) +prvalue+ 0 x)))))

(defun qual-convertible (from to)
  "do the pointer types FROM and TO, similar, differ by a qualification conversion ([conv.qual])"
  (declare (type (unsigned-byte 32) from to))
  (let ((f from) (tt to) (level 0) (all-const 1))
    (declare (type (unsigned-byte 32) f tt level all-const))
    (loop
      (cond ((and (ptr-p f) (ptr-p tt))
             (setq f (elem f) tt (elem tt) level (+ level 1))
             (let ((a (cv-of f)) (b (cv-of tt)))
               (declare (type (unsigned-byte 32) a b))
               ;; no qualifier is lost; a new one needs const at every level above
               (when (/= (logandc2 a b) 0) (return-from qual-convertible nil))
               (when (and (/= a b) (= all-const 0)) (return-from qual-convertible nil))
               (when (= (logand b +const+) 0) (setq all-const 0))))
            (t (return-from qual-convertible (= (strip-cv f) (strip-cv tt))))))))

(defun null-constant-p (x)
  "is X a null pointer constant: the literal 0, or of nullptr's type"
  (declare (type (unsigned-byte 32) x))
  (or (= (tkind (xty x)) +tk-nullptr+)
      (and (= (xop x) +x-const+) (= (aref *x-b* x) 1) (= (aref *x-val* x) 0) (integral-p (xty x)))))

(defun promotes (from to)
  "is the conversion of the unqualified FROM to TO a promotion"
  (declare (type (unsigned-byte 32) from to))
  (setq *r-flags* (logandc2 *r-flags* +i-fixed+))
  (cond ((and (integral-p from) (integral-p to))
         (and (< (ta from) +a-int+) (= (ta to) (a-promoted (ta from)))))
        ((and (= (tkind from) +tk-arith+) (= (tkind to) +tk-arith+))
         (and (= (ta from) +a-float+) (= (ta to) +a-double+)))
        ((and (enum-p from) (integral-p to) (not (eflag (ta from) +ef-explicit+)))
         (let ((u (ta (aref *en-link* (ta from)))))
           (declare (type (unsigned-byte 32) u))
           (cond ((eflag (ta from) +ef-static+)   ; a fixed underlying type
                  (cond ((= (ta to) u) t)
                        ((= (ta to) (a-promoted u)) (setq *r-flags* (logior *r-flags* +i-fixed+)) t)
                        (t nil)))
                 (t (= (ta to) (a-promoted u))))))
        (t nil)))

(defun std-ics (x to)
  "the rank of the standard conversion sequence from X to the non-reference, non-class type TO"
  (declare (type (unsigned-byte 32) x to))
  (let ((from (value-type x)) (ty (unqual to)))
    (declare (type (unsigned-byte 32) from ty))
    (setq *r-to* ty)
    (cond
      ((= from ty) +rk-exact+)
      ((= (tkind ty) +tk-arith+)
       (cond ((promotes (unqual from) ty) +rk-promotion+)
             ((= (tkind from) +tk-arith+) +rk-conversion+)
             ((and (enum-p from) (not (eflag (ta from) +ef-explicit+))) +rk-conversion+)
             ((and (= (ta ty) +a-bool+) (ptr-p from))
              (setq *r-flags* (logior *r-flags* +i-ptrbool+))
              +rk-conversion+)
             (t +rk-none+)))
      ((ptr-p ty)
       (cond ((null-constant-p x) +rk-conversion+)
             ((not (ptr-p from)) +rk-none+)
             ((qual-convertible from ty)
              (setq *r-flags* (logior *r-flags* +i-qual+))
              +rk-exact+)
             (t (let ((f (elem from)) (p (elem ty)))
                  (declare (type (unsigned-byte 32) f p))
                  (cond ((/= (logandc2 (cv-of f) (cv-of p)) 0) +rk-none+)
                        ((and (void-p p) (not (func-p f))) (setq *r-depth* 100) +rk-conversion+)
                        ((derived-p (unqual f) (unqual p))
                         (setq *r-depth* (base-depth (ta f) (ta p)))
                         +rk-conversion+)
                        (t +rk-none+))))))
      (t +rk-none+))))

(defun ref-ics (x to)
  "the rank of binding the reference type TO to X ([over.ics.ref], [dcl.init.ref])"
  (declare (type (unsigned-byte 32) x to))
  (let* ((t1 (elem to)) (t2 (xty x)) (rref (= (tkind to) +tk-rref+)) (lv (= (xcat x) +lvalue+))
         (same (= (strip-cv t1) (strip-cv t2))) (derived (derived-p (unqual t2) (unqual t1)))
         (compatible (and (or same derived) (= (logandc2 (cv-of t2) (cv-of t1)) 0))))
    (declare (type (unsigned-byte 32) t1 t2))
    (setq *r-flags* (logior *r-flags* +i-ref+ (if rref +i-rref+ 0) (if lv 0 +i-rvalue+))
          *r-to* t1)
    (when derived (setq *r-depth* (base-depth (ta t2) (ta t1))))
    (cond
      (compatible
       (cond ((and rref lv (not (func-p t2))) +rk-none+)
             ((and (not rref) (not lv) (not (func-p t2)) (/= (cv-of t1) +const+)) +rk-none+)
             (derived +rk-conversion+)
             (t +rk-exact+)))
      ;; related but less qualified, or a non-const lvalue reference to what needs a temporary
      ((or same derived) +rk-none+)
      ((and (not rref) (/= (cv-of t1) +const+)) +rk-none+)
      ((class-p t1) (class-ics x (unqual t1)))
      ((array-p t1) +rk-none+)
      (t (let ((r (std-ics x t1)))
           (declare (type (unsigned-byte 32) r))
           (setq *r-flags* (logior *r-flags* +i-rvalue+) *r-to* t1)
           r)))))

(defun class-ics (x to)
  "the rank of the conversion from X to the class type TO, not by a reference's direct binding"
  (declare (type (unsigned-byte 32) x to))
  (let ((from (unqual (xty x))))
    (declare (type (unsigned-byte 32) from))
    (setq *r-to* to)
    (cond ((and (class-p from) (= (ta from) (ta to))) +rk-exact+)
          ((and (class-p from) (derived-p from to))
           (setq *r-depth* (base-depth (ta from) (ta to)))
           +rk-conversion+)
          ((/= (converting-ctor x to) 0) +rk-user+)
          (t +rk-none+))))

(defun ics (x to)
  "the rank of the implicit conversion sequence from X to TO; *R-FLAGS*, *R-DEPTH* and *R-TO* say more"
  (declare (type (unsigned-byte 32) x to))
  (setq *r-flags* 0 *r-depth* 0 *r-to* to)
  (cond ((ref-p to) (ref-ics x to))
        ((class-p to) (class-ics x (unqual to)))
        (t (std-ics x to))))

(defun ics-push (rank)
  "keep the sequence that ICS gave last"
  (declare (type (unsigned-byte 32) rank))
  (if (>= *nics* +ics-cap+)
      (fail +r-full+ 0)
      (progn (setf (aref *ic-rank* *nics*) rank (aref *ic-flags* *nics*) *r-flags*
                   (aref *ic-to* *nics*) *r-to* (aref *ic-depth* *nics*) *r-depth*)
             (setq *nics* (+ *nics* 1)))))

(defun ics-cv-less (a b)
  "do the types of the sequences A and B differ only in qualifiers, those of A fewer"
  (declare (type (unsigned-byte 32) a b))
  (let ((x (aref *ic-to* a)) (y (aref *ic-to* b)))
    (declare (type (unsigned-byte 32) x y))
    (and (/= x y)
         (cond ((/= (logand (aref *ic-flags* a) +i-ref+) 0)
                (and (= (strip-cv x) (strip-cv y)) (= (logandc2 (cv-of x) (cv-of y)) 0)))
               (t (and (ptr-p x) (ptr-p y) (qual-convertible x y)))))))

(defun ics-better (a b)
  "is the sequence A better than B ([over.ics.rank])"
  (declare (type (unsigned-byte 32) a b))
  (let ((ra (aref *ic-rank* a)) (rb (aref *ic-rank* b))
        (fa (aref *ic-flags* a)) (fb (aref *ic-flags* b)))
    (declare (type (unsigned-byte 32) ra rb fa fb))
    (cond
      ((< ra rb) t)
      ((> ra rb) nil)
      ((= ra +rk-user+) nil)
      (t
       (let ((da (aref *ic-depth* a)) (db (aref *ic-depth* b)))
         (declare (type (unsigned-byte 32) da db))
         (cond
           ((and (= (logand fa +i-ptrbool+) 0) (/= (logand fb +i-ptrbool+) 0)) t)
           ((and (= (logand fa +i-fixed+) 0) (/= (logand fb +i-fixed+) 0)) t)
           ((and (> da 0) (> db 0) (< da db)) t)
           ;; the identity is a subsequence of a qualification conversion
           ((and (= (logand fa +i-qual+) 0) (/= (logand fb +i-qual+) 0)
                 (= (logand fa (logior +i-ptrbool+ +i-ref+)) 0))
            t)
           ((and (/= (logand fa +i-ref+) 0) (/= (logand fb +i-ref+) 0)
                 (= (logand (logior fa fb) +i-nq+) 0)
                 (/= (logand fa +i-rref+) 0) (/= (logand fa +i-rvalue+) 0) (= (logand fb +i-rref+) 0))
            t)
           (t (ics-cv-less a b))))))))

;;; ---- applying -----------------------------------------------------------------------------------

(defun convert-std (x to)
  "the prvalue of the non-reference, non-class type TO made of X, which STD-ICS accepts"
  (declare (type (unsigned-byte 32) x to))
  (let* ((ty (unqual to)) (null (and (ptr-p ty) (null-constant-p x))))
    (declare (type (unsigned-byte 32) ty))
    (if null
        (x1 +x-conv+ ty +prvalue+ +cv-ptr+
            (if (= (tkind (xty x)) +tk-nullptr+) (rvalue x) (xconst 0 (t-long))))
        (let* ((v (rvalue x)) (from (unqual (xty v))))
          (declare (type (unsigned-byte 32) v from))
          (cond ((= from ty) v)
                ((ptr-p ty)
                 (cond ((and (class-p (elem ty)) (derived-p (unqual (elem from)) (unqual (elem ty))))
                        (unless (accessible-base (ta (elem from)) (ta (elem ty))) (fail +r-access+ 0))
                        (x1 +x-conv+ ty +prvalue+ +cv-ptr+ v))
                       (t (x1 +x-conv+ ty +prvalue+ +cv-ptr+ v))))
                ((and (arith-p ty) (= (ta ty) +a-bool+)) (x1 +x-conv+ ty +prvalue+ +cv-bool+ v))
                (t (let ((ff (float-p from)) (tf (float-p ty)))
                     (x1 +x-conv+ ty +prvalue+
                         (cond ((and ff tf) +cv-float+) (ff +cv-float2int+) (tf +cv-int2float+) (t +cv-int+))
                         v))))))))

(defun temp (x)
  "a temporary that holds the prvalue X"
  (declare (type (unsigned-byte 32) x))
  (x1 +x-temp+ (xty x) +xvalue+ 0 x))

(defun convert-class (x to)
  "the prvalue of the class type TO made of X, which CLASS-ICS accepts"
  (declare (type (unsigned-byte 32) x to))
  (let ((from (unqual (xty x))))
    (declare (type (unsigned-byte 32) from))
    (cond ((and (class-p from) (= (ta from) (ta to)))
           (rvalue x))
          ((and (class-p from) (derived-p from to))
           (rvalue (to-base (if (= (xcat x) +prvalue+) (temp x) x) to)))
          (t (let ((c (converting-ctor x to)))
               (declare (type (unsigned-byte 32) c))
               (if (= c 0)
                   (progn (fail +r-no-convert+ 0) x)
                   (construct-one c x to)))))))

(defun convert (x to)
  "X implicitly converted to TO: a glvalue for a reference, else a prvalue ([conv], [dcl.init])"
  (declare (type (unsigned-byte 32) x to))
  (cond
    ((/= *bad* 0) x)
    ((or (dependent-p (xty x)) (dependent-p to)) (dep-typed-x to))
    ((= (ics x to) +rk-none+)
     (fail (if (ref-p to) +r-ref-bind+ +r-no-convert+) 0)
     x)
    ((ref-p to)
     (let* ((t1 (elem to)) (t2 (xty x))
            (related (or (= (strip-cv t1) (strip-cv t2)) (derived-p (unqual t2) (unqual t1)))))
       (declare (type (unsigned-byte 32) t1 t2))
       (cond (related
              (let ((g (if (= (xcat x) +prvalue+) (temp x) x)))
                (declare (type (unsigned-byte 32) g))
                (cond ((= (strip-cv t1) (strip-cv t2)) g)
                      (t (to-base g (unqual t1))))))
             ((class-p t1) (temp (convert-class x (unqual t1))))
             (t (temp (convert-std x t1))))))
    ((class-p to) (convert-class x (unqual to)))
    (t (convert-std x to))))

(defun to-bool (x)
  "X contextually converted to bool ([conv.general])"
  (declare (type (unsigned-byte 32) x))
  (let ((from (value-type x)))
    (declare (type (unsigned-byte 32) from))
    (cond ((/= *bad* 0) x)
          ((dependent-p from) (dep-typed-x (t-bool)))
          ((and (= (tkind from) +tk-arith+) (= (ta from) +a-bool+)) (rvalue x))
          ((or (= (tkind from) +tk-arith+) (ptr-p from) (and (enum-p from) (not (eflag (ta from) +ef-explicit+)))
               (= (tkind from) +tk-nullptr+))
           (x1 +x-conv+ (t-bool) +prvalue+ +cv-bool+ (rvalue x)))
          (t (fail +r-condition+ 0) x))))

(defun promoted (x)
  "X after the integral promotions"
  (declare (type (unsigned-byte 32) x))
  (let* ((v (rvalue x)) (ty (xty v)))
    (declare (type (unsigned-byte 32) v ty))
    (cond ((and (integral-p ty) (< (ta ty) +a-int+)) (convert-std v (arith (a-promoted (ta ty)))))
          ((and (enum-p ty) (not (eflag (ta ty) +ef-explicit+)))
           (convert-std v (arith (a-promoted (ta (aref *en-link* (ta ty)))))))
          (t v))))

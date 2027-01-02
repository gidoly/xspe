;;;; check.lisp - the Rust checker's passes, its entry and its report [RUSTREF]
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The caller puts the source in *SRC* and its length in *NSRC*, then calls RS-CHECK. The crate is
;;;; checked as a library: that a binary has a main is the link's question. After the types, each
;;;; function's body is borrow checked (borrow.lisp).

(in-package :xcc.rust)

(defenum ck
  (ok "typed and borrow checked")
  (error "rustc refuses it: REASON-CODE of *BAD*")
  (refused "not checked yet: *BAD*")
  (syntax "RS-PARSE did not give +RS-OK+: see RS-REPORT"))

;;; ---- the end of a body --------------------------------------------------------------------------

(defun body-reset ()
  (setq *nwb* 0 *nob* 0 *nsz* 0 *nlit* 0 *nneg* 0 *ncast* 0 *npm* 0 *ngl* 0 *ntrail* 0 *nsc* 0 *nlp* 0
        *unsafe* 0 *div* 0 *in-const* 0 *params* 0 *infer-ok* 0 *wf-on* 0 *body* 1 *proj-depth* 0 *elaborating* 0))

(defun default-numbers (first)
  "each number of no decided type: i32 or f64 [RUSTREF literal expressions]"
  (declare (type (unsigned-byte 32) first))
  (let ((v first))
    (declare (type (unsigned-byte 32) v))
    (loop while (<= v *nvar*)
          do (when (= (aref *vr-bind* v) 0)
               (cond ((= (aref *vr-kind* v) +var-int+) (setf (aref *vr-bind* v) (int-ty +int-i32+)))
                     ((= (aref *vr-kind* v) +var-float+) (setf (aref *vr-bind* v) (float-ty 64)))
                     (t nil)))
             (setq v (+ v 1)))))

(defun int-max (code)
  "the largest value that fits the integer type of CODE on every target, up to 64 bits"
  (declare (type (unsigned-byte 32) code))
  (case code
    ((0) 127) ((1) 32767) ((2) 2147483647) ((3) 9223372036854775807)
    ((4) 18446744073709551615) ((5) 2147483647)
    ((6) 255) ((7) 65535) ((8) 4294967295) ((11) 4294967295)
    (t 18446744073709551615)))

(defun check-literals ()
  (dotimes (i *nlit*)
    (letu ((n (aref *lit-node* i)) (neg (aref *lit-neg* i)) (ty (zonk (aref *nt* n))))
      (when (and (= *bad* 0) (= (tk ty) +ty-int+))
        (let ((v (lit-value (aref *nd-t0* n) n)) (code (ta ty)))
          (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) code))
          (let ((max (int-max code)))
            (declare (type (unsigned-byte 64) max))
            (when (and (= neg 1) (< code +int-u8+) (< max 18446744073709551615)) (setq max (+ max 1)))
            (when (> v max)
              ;; usize and isize are the target's: past 32 bits is not decided here
              (check-fail (if (in-set code +int-usize+ +int-isize+) +r-big-literal+ +r-literal-range+)
                          n))))))))

(defun check-negs ()
  (dotimes (i *nneg*)
    (letu ((ty (zonk (aref *nt* (aref *neg-node* i)))))
      (when (and (= *bad* 0) (= (tk ty) +ty-int+) (>= (ta ty) +int-u8+))
        (check-fail +r-bad-neg+ (aref *neg-node* i))))))

(defun fieldless-p (d)
  (declare (type (unsigned-byte 32) d))
  (do-df-kids (v d) (unless (df-is v +df-unit+) (return-from fieldless-p nil)))
  t)

(defun cast-ok (n from to)
  "may a value of type FROM be cast to TO [RUSTREF type cast expressions]"
  (declare (type (unsigned-byte 32) n from to))
  (if (or (= from to) (= from +ty-never+))
      t
      (letu ((f (tk from)))
        (kcase (tk to)
          (+ty-ref+ (and (= f +ty-ref+) (progn (coerce-to n from to) (= *bad* 0))))
          (+ty-int+
           (or (in-set f +ty-int+ +ty-float+ +ty-fnptr+ +ty-fnitem+)
               (in-set from +ty-bool+ +ty-char+)
               (and (= f +ty-adt+) (= (dk (ta from)) +d-enum+) (fieldless-p (ta from)))
               (and (= f +ty-ptr+) (sized-p (elem from)))))
          (+ty-float+ (in-set f +ty-int+ +ty-float+))
          (+ty-char+ (and (= f +ty-int+) (= (ta from) +int-u8+)))
          (+ty-ptr+
           (kcase f
             ((+ty-int+ +ty-fnptr+ +ty-fnitem+) (sized-p (elem to)))
             (+ty-ptr+ (or (and (sized-p (elem from)) (sized-p (elem to))) (= (elem from) (elem to))
                           (sized-p (elem to))))
             (+ty-ref+
              (and (or (= (ta to) 0) (= (ta from) 1))
                   (or (= (elem from) (elem to))
                       (and (= (tk (elem from)) +ty-array+) (= (elem (elem from)) (elem to))))))
             (t nil)))
          ;; else only what coerces
          (t (and (= f (tk to)) (try-unify from to)))))))

(defun primitive-p (ty)
  "a type that a primitive cast can name"
  (declare (type (unsigned-byte 32) ty))
  (letu ((k (tk ty)))
    (or (in-set ty +ty-bool+ +ty-char+) (in-set k +ty-int+ +ty-float+ +ty-ptr+)
        (and (= k +ty-adt+) (= (dk (ta ty)) +d-enum+) (fieldless-p (ta ty))))))

(defun check-casts ()
  (dotimes (i *ncast*)
    (when (= *bad* 0)
      (letu ((n (aref *cast-node* i)) (from (zonk (aref *cast-from* i))) (to (zonk (aref *cast-to* i))))
        (cond ((or (has-vars from) (has-vars to)) (check-fail +r-need-type+ n))
              ((not (cast-ok n from to))
               (check-fail (cond ((not (and (primitive-p from) (primitive-p to))) +r-cast-kind+)
                                 ((= to +ty-char+) +r-cast-char+)
                                 (t +r-bad-cast+))
                           n)))))))

(defun check-sizes ()
  (dotimes (i *nsz*)
    (unless (sized-p (zonk (aref *sz-ty* i))) (check-fail +r-not-sized+ (aref *sz-node* i)))))

(defun writeback ()
  "each recorded type is known"
  (dotimes (i *nwb*)
    (letu ((n (aref *wb* i)) (ty (zonk (aref *nt* n))))
      (when (has-vars ty) (check-fail +r-need-type+ n))
      (setf (aref *nt* n) ty)
      (when (/= (aref *ns* n) 0) (setf (aref *ns* n) (zonk (aref *ns* n))))))
  (dotimes (i *ngl*)
    (letu ((at (aref *gl-at* i)))
      (dotimes (j (aref *gl-n* i))
        (letu ((ty (zonk (pl at j))))
          (when (has-vars ty) (check-fail +r-need-type+ (aref *gl-node* i)))
          (setf (aref *pool* (+ at j)) ty))))))

(defun finish-body (first-var first-local)
  "settle the body's types, then what needed them"
  (declare (type (unsigned-byte 32) first-var first-local))
  (when (= *bad* 0) (solve))
  (when (= *bad* 0) (default-numbers first-var))
  (when (= *bad* 0) (solve-rest))
  (when (= *bad* 0) (check-literals))
  (when (= *bad* 0) (check-negs))
  (when (= *bad* 0) (check-casts))
  (when (= *bad* 0) (writeback))
  (when (= *bad* 0) (check-sizes))
  (when (= *bad* 0)
    (let ((l first-local))
      (declare (type (unsigned-byte 32) l))
      (loop while (<= l *nlc*)
            do (setf (aref *lc-ty* l) (zonk (aref *lc-ty* l)))
               (setq l (+ l 1)))))
  (dotimes (i *npm*)
    (when (= *bad* 0)
      (covers (aref *pm-node* i) (zonk (aref *pm-ty* i)) (aref *pm-kind* i)))))

;;; ---- the bodies ---------------------------------------------------------------------------------

(defun self-token (p)
  "the token `self` of the self parameter P"
  (declare (type (unsigned-byte 32) p))
  (let ((i (aref *nd-t0* p)))
    (declare (type (unsigned-byte 32) i))
    (loop while (and (< i (aref *nd-t1* p)) (/= (tok-kind i) +k-self+)) do (setq i (+ i 1)))
    i))

(defun check-fn (d)
  "the parameters and the body of the function D"
  (declare (type (unsigned-byte 32) d))
  (letu ((node (aref *df-node* d)) (body (find-kid node +n-block+)) (params (find-kid node +n-params+))
         (sig (aref *df-type* d)) (v0 (+ *nvar* 1)) (l0 (+ *nlc* 1)) (at 0))
    (body-reset)
    (enter-item d)
    (item-env d)
    (setq sig (norm-now sig node))
    (setq *ret-ty* (targ sig (- (tn sig) 1)) *params* 1 *pat-mark* 0 *pat-mut* 1)
    (when (df-is d +df-unsafe+) (setq *unsafe* 1))
    (when (/= body 0)
      (setq *wf-on* 1 *wf-owner* d)
      (need-sized *ret-ty* node)
      (do-ukids (p params)
        (when (= *bad* 0)
          (letu ((ty (targ sig at)))
            (need-sized ty p)
            (cond ((= (nk p) +n-self-param+)
                   (bind p (tok-sym (self-token p)) ty
                         (if (and (flag-p p +fl-mut+) (not (flag-p p +fl-ref+))) +lc-mut+ 0))
                   (set-type p ty))
                  (t (pattern (kid p 0) ty +by-value+)
                     (later-match (kid p 0) ty 2))))
          (setq at (+ at 1))))
      (setq *params* 0)
      (check-coerce body *ret-ty*)
      (finish-body v0 l0))))

(defun const-form (n)
  "a constant's value is built of literals, names, constructors and &: nothing is evaluated"
  (declare (type (unsigned-byte 32) n))
  (when (= *bad* 0)
    (kcase (nk n)
      ((+n-lit+ +n-path+) nil)
      (+n-neg+ (unless (= (nk (kid n 0)) +n-lit+) (check-fail +r-const-expr+ n)))
      (+n-attributed+ (const-form (last-kid n)))
      ((+n-tuple+ +n-array+) (do-kids (c n) (const-form c)))
      (+n-addr+ (if (and (not (flag-p n +fl-mut+)) (not (flag-p n +fl-raw+)))
                    (const-form (kid n 0))
                    (check-fail +r-const-expr+ n)))
      (+n-cast+ (const-form (kid n 0)))
      (+n-struct-expr+
       (do-ukids (c n 1)
         (cond ((= (nk c) +n-base+) (check-fail +r-const-expr+ c))
               ((= (nn c) 2) (const-form (kid c 1)))
               (t nil))))
      (+n-call+
       (if (= (nk (kid n 0)) +n-path+)
           (do-kids (c n 1) (const-form c))
           (check-fail +r-not-const+ n)))
      (+n-field-expr+ (check-fail (if (flag-p n +fl-call+) +r-not-const+ +r-const-expr+) n))
      (t (check-fail +r-const-expr+ n)))))

(defun check-const (d)
  "the value of the constant or static D"
  (declare (type (unsigned-byte 32) d))
  (letu ((node (aref *df-node* d)) (v0 (+ *nvar* 1)) (l0 (+ *nlc* 1)))
    (when (df-is d +df-body+)
      (body-reset)
      (enter-item d)
      (item-env d)
      (setq *in-const* 1 *ret-ty* (aref *df-type* d))
      (const-form (last-kid node))
      (when (= *bad* 0)
        (check-coerce (last-kid node) (aref *df-type* d))
        (finish-body v0 l0)))))

;; 1 while a constant's value is being followed, 2 when it has no cycle
(def-u32s +def-cap+ *mark*)

(defun const-cycle (d depth)
  (declare (type (unsigned-byte 32) d depth))
  (cond ((= (aref *mark* d) 2) nil)
        ((or (= (aref *mark* d) 1) (> depth 200)) (check-fail +r-const-cycle+ (aref *df-node* d)))
        (t (setf (aref *mark* d) 1)
           (when (df-is d +df-body+) (const-uses (last-kid (aref *df-node* d)) (+ depth 1)))
           (setf (aref *mark* d) 2))))

(defun const-uses (n depth)
  (declare (type (unsigned-byte 32) n depth))
  (when (= *bad* 0)
    (letu ((r (aref *nr* n)))
      (when (and (= (nk n) +n-path+) (/= r 0) (< r +res-local+) (in-set (dk r) +d-const+ +d-static+))
        (const-cycle r depth)))
    (unless (in-set (nk n) +n-ident+ +n-lit+)
      (do-kids (c n) (const-uses c depth)))))

;;; ---- structs, enums and statics -----------------------------------------------------------------

(defconstant +stack-cap+ 64)
(def-u32s +stack-cap+ *rec-stk*)

(defun holds (ty depth)
  "a value of TY holds its fields' values: none may hold TY again"
  (declare (type (unsigned-byte 32) ty depth))
  (when (= *fuel* 0) (check-fail +r-deep+ 0))
  (when (and (= *bad* 0) (> *fuel* 0))
    (setq *fuel* (- *fuel* 1))
    (kcase (tk ty)
      (+ty-var+ (check-fail +r-deep+ 0))
      (+ty-tuple+ (dotimes (i (tn ty)) (holds (targ ty i) depth)))
      (+ty-array+ (holds (elem ty) depth))
      (+ty-adt+
       (letu ((d (ta ty)))
         (dotimes (i depth)
           (when (= (aref *rec-stk* i) ty) (check-fail-name +r-recursive+ (aref *df-node* d) (aref *df-sym* d))))
         (cond ((>= depth +stack-cap+) (check-fail +r-deep+ (aref *df-node* d)))
               ((= *bad* 0)
                (setf (aref *rec-stk* depth) ty)
                (if (= (dk d) +d-enum+)
                    (do-df-kids (vd d)
                      (do-df-kids (f vd) (holds (field-type f ty) (+ depth 1))))
                    (do-df-kids (f d) (holds (field-type f ty) (+ depth 1))))))))
      (t nil))))

(defun mentions (ty p through)
  "does TY mention the parameter P, in an argument that its type uses; THROUGH 1: a projection's count"
  (declare (type (unsigned-byte 32) ty p through))
  (kcase (tk ty)
    (+ty-param+ (= (ta ty) p))
    (+ty-adt+
     (dotimes (i (tn ty))
       (when (and (= (aref *df-state* (pl (aref *df-gens* (ta ty)) i)) 1) (mentions (targ ty i) p through))
         (return-from mentions t)))
     nil)
    (+ty-proj+
     (unless (= through 0)
       (dotimes (i (tn ty))
         (when (mentions (targ ty i) p through) (return-from mentions t)))
       nil))
    (t (dotimes (i (tn ty))
         (when (mentions (targ ty i) p through) (return-from mentions t)))
       nil)))

(defun fields-mention (d p)
  (declare (type (unsigned-byte 32) d p))
  (do-df-kids (f d)
    (when (mentions (aref *df-type* f) p 1) (return-from fields-mention t)))
  nil)

(defun used-params ()
  "each parameter of a struct or an enum is used by a field, not only through itself"
  (fixpoint
    (do-items (d *nitems0*)
      (when (in-set (dk d) +d-struct+ +d-enum+)
        (dotimes (j (aref *df-ngens* d))
          (letu ((p (pl (aref *df-gens* d) j)) (found 0))
            (when (= (aref *df-state* p) 0)
              (if (= (dk d) +d-enum+)
                  (do-df-kids (v d) (when (fields-mention v p) (setq found 1)))
                  (when (fields-mention d p) (setq found 1)))
              (when (= found 1)
                (setf (aref *df-state* p) 1)
                (setq *grew* 1))))))))
  (do-items (d *nitems0*)
    (when (in-set (dk d) +d-struct+ +d-enum+)
      (dotimes (j (aref *df-ngens* d))
        (letu ((p (pl (aref *df-gens* d) j)))
          (when (= (aref *df-state* p) 0)
            (check-fail-name +r-unused-param+ (aref *df-node* p) (aref *df-sym* p))))))))

(declaim (type (simple-array (signed-byte 64) (65536)) *df-discr*))
(defvar *df-discr* (make-array +def-cap+ :element-type '(signed-byte 64) :initial-element 0))

(defun discriminants (d)
  "each variant's discriminant: the written literal, else one past the last [RUSTREF enumerations]"
  (declare (type (unsigned-byte 32) d))
  (let ((next 0) (explicit 0))
    (declare (type (signed-byte 64) next) (type (unsigned-byte 32) explicit))
    (dotimes (i (aref *df-nkids* d))
      (letu ((v (df-kid d i)) (disc (find-kid (aref *df-node* v) +n-discr+)))
        (when (/= disc 0)
          (setq explicit 1)
          (letu ((e (kid disc 0)) (neg 0))
            (when (= (nk e) +n-neg+) (setq neg 1 e (kid e 0)))
            (if (and (= (nk e) +n-lit+) (= (tok-kind (aref *nd-t0* e)) +k-int+)
                     (= (suffix-type (aref *nd-t0* e)) 0))
                (let ((u (lit-value (aref *nd-t0* e) e)))
                  (declare (type (unsigned-byte 64) u))
                  (if (> u 2147483647)
                      (check-fail +r-discr+ disc)
                      (setq next (if (= neg 1) (- 0 u) u))))
                (check-fail +r-discr+ disc))))
        (dotimes (j i)
          (when (= (aref *df-discr* (df-kid d j)) next) (check-fail +r-dup-discr+ (aref *df-node* v))))
        (setf (aref *df-discr* v) next)
        (setq next (+ next 1))))
    (when (and (= explicit 1) (not (fieldless-p d))) (check-fail +r-discr+ (aref *df-node* d)))))

(defun holds-ptr (ty)
  "a value of TY holds a raw pointer, which is not Sync"
  (declare (type (unsigned-byte 32) ty))
  (when (= *fuel* 0) (return-from holds-ptr t))
  (setq *fuel* (- *fuel* 1))
  (kcase (tk ty)
    (+ty-ptr+ t)
    (+ty-adt+
     (letu ((d (ta ty)))
       (if (= (dk d) +d-enum+)
           (do-df-kids (vd d)
             (do-df-kids (f vd)
               (when (holds-ptr (field-type f ty)) (return-from holds-ptr t))))
           (do-df-kids (f d)
             (when (holds-ptr (field-type f ty)) (return-from holds-ptr t))))
       nil))
    (+ty-fnptr+ nil)
    (t (dotimes (i (tn ty))
         (when (holds-ptr (targ ty i)) (return-from holds-ptr t)))
       nil)))

(defun check-types ()
  "the structs, the enums and the statics as a whole"
  (do-items (d *nitems0*)
    (when (and (= *bad* 0) (in-set (dk d) +d-struct+ +d-enum+))
      (setq *fuel* 4096)
      ;; a field may be a projection
      (body-reset)
      (item-env d)
      (holds (adt-type d (param-list d)) 0)
      (when (= (dk d) +d-enum+) (discriminants d)))
    (when (and (= *bad* 0) (= (dk d) +d-static+) (not (df-is d (logior +df-mut+ +df-foreign+))))
      (setq *fuel* 4096)
      (when (holds-ptr (aref *df-type* d)) (check-fail +r-unsatisfied+ (aref *df-node* d))))))

;;; ---- traits and impls ---------------------------------------------------------------------------

(defun trait-cycle (d depth)
  (declare (type (unsigned-byte 32) d depth))
  (cond ((= (aref *mark* d) 2) nil)
        ((or (= (aref *mark* d) 1) (> depth 64)) (check-fail +r-const-cycle+ (aref *df-node* d)))
        (t (setf (aref *mark* d) 1)
           (do-bounds (b d) (trait-cycle (aref *bn-trait* b) (+ depth 1)))
           (setf (aref *mark* d) 2))))

(defun impl-constrains (im)
  "each parameter of the impl is in its Self type or in its trait's arguments"
  (declare (type (unsigned-byte 32) im))
  (dotimes (i (aref *df-ngens* im))
    (letu ((p (pl (aref *df-gens* im) i)) (found 0) (tr (aref *df-trait* im)))
      (when (mentions (aref *df-type* im) p 0) (setq found 1))
      (when (/= tr 0)
        (dotimes (j (aref *df-ngens* tr))
          (when (mentions (pl (aref *df-targs* im) j) p 0) (setq found 1))))
      (when (= found 0) (check-fail-name +r-unconstrained+ (aref *df-node* p) (aref *df-sym* p))))))

(defun bound-excludes (im list)
  "has the impl IM, its parameters the types of LIST, a bound that cannot hold: for a trait of the
crate, or for a type of the crate [RUSTREF trait implementation coherence, overlap]"
  (declare (type (unsigned-byte 32) im list))
  (do-bounds (b im)
    (letu ((tr (aref *bn-trait* b)))
      (when (/= (dk tr) +d-assoc+)
        (letu ((self (zonk (instance-type im list (aref *bn-self* b)))) (x self))
          (loop while (= (tk x) +ty-ref+) do (setq x (elem x)))
          ;; core may later give its trait to a type that is not the crate's
          (when (and (or (not (core-p tr)) (and (= (tk x) +ty-adt+) (not (core-p (ta x)))))
                     (not (may-impl self tr 0)))
            (return-from bound-excludes t))))))
  nil)

(defun impl-pair (a b)
  "do the impls A and B, of one trait or both inherent, have a type in common"
  (declare (type (unsigned-byte 32) a b))
  (letu ((tr (aref *df-trait* a)) (la 0) (lb 0) (ok 0))
    (with-trial
      (setq la (fresh-list a (aref *df-node* a)) lb (fresh-list b (aref *df-node* b)))
      (when (unify (instance-type a la (aref *df-type* a)) (instance-type b lb (aref *df-type* b)))
        (setq ok 1)
        (when (/= tr 0)
          (dotimes (j (aref *df-ngens* tr))
            (unless (unify (instance-type a la (pl (aref *df-targs* a) j))
                           (instance-type b lb (pl (aref *df-targs* b) j)))
              (setq ok 0)))))
      (when (and (= ok 1) (or (bound-excludes a la) (bound-excludes b lb))) (setq ok 0)))
    (= ok 1)))

(defun orphan (im)
  "an impl of the user's for what is core's [RUSTREF trait implementation coherence]"
  (declare (type (unsigned-byte 32) im))
  (letu ((tr (aref *df-trait* im)) (ty (aref *df-type* im)) (node (aref *df-node* im)))
    (cond
      ((= tr 0)
       (cond ((/= (tk ty) +ty-adt+) (check-fail +r-inherent-prim+ node))
             ((core-p (ta ty)) (check-fail +r-inherent-foreign+ node))
             (t nil)))
      ((core-p tr)
       (letu ((x ty) (mine 0))
         (loop while (= (tk x) +ty-ref+) do (setq x (elem x)))
         (dotimes (i (aref *df-ngens* tr))
           (letu ((a (pl (aref *df-targs* im) i)))
             (when (and (= (tk a) +ty-adt+) (not (core-p (ta a)))) (setq mine 1))))
         (cond ((and (= (tk x) +ty-adt+) (not (core-p (ta x)))) nil)
               ((= mine 1) (check-fail +r-orphan+ node))
               ((= (tk x) +ty-param+) (check-fail +r-orphan-param+ node))
               (t (check-fail +r-orphan-foreign+ node))))))))

(defun check-overlap ()
  (setq *nenv* 0)
  (loop for i from *nimpls0* below *nimpls*
        do (dotimes (j i)
             (letu ((a (aref *impls* j)) (b (aref *impls* i)))
               (when (and (= *bad* 0) (= (aref *df-trait* a) (aref *df-trait* b)) (impl-pair a b))
                 (if (= (aref *df-trait* a) 0)
                     (do-df-kids (m b)
                       (when (/= (member-named a (aref *df-sym* m)) 0)
                         (check-fail-name +r-dup-method+ (aref *df-node* m) (aref *df-sym* m))))
                     ;; the later impl is the source's: it is the one to report
                     (check-fail (if (and (= (aref *df-nbnd* a) 0) (= (aref *df-nbnd* b) 0)) +r-dup-impl+ +r-overlap+)
                                 (aref *df-node* (if (core-p b) a b)))))))))

(defun impl-env (im)
  (declare (type (unsigned-byte 32) im))
  (setq *nenv* 0)
  (env-add im)
  (elaborate))

(defun trait-subst (im on)
  "map the trait of the impl IM: its parameters to the impl's arguments, Self to its Self; ON 0 undoes it"
  (declare (type (unsigned-byte 32) im on))
  (letu ((tr (aref *df-trait* im)))
    (if (= on 1)
        (progn (sub-set tr (aref *df-targs* im))
               (setf (aref *sub-of* (aref *df-value* tr)) (aref *df-type* im)))
        (progn (sub-clear tr)
               (setf (aref *sub-of* (aref *df-value* tr)) 0)))))

(defmacro with-trait-subst ((im) &body body)
  "run BODY with IM's trait parameters and Self substituted, then undo"
  (let ((i (gensym "IM")))
    `(letu ((,i ,im))
       (trait-subst ,i 1)
       ,@body
       (trait-subst ,i 0))))

(defun compare-method (im m tm)
  "the method M of the impl IM against the trait's TM"
  (declare (type (unsigned-byte 32) im m tm))
  (letu ((node (aref *df-node* m)))
    (cond
      ((/= (dk tm) +d-fn+) (check-fail +r-extra-item+ node))
      ((/= (aref *df-ngens* m) (aref *df-ngens* tm)) (check-fail +r-method-generics+ node))
      ((/= (if (= (aref *df-recv* m) 0) 1 0) (if (= (aref *df-recv* tm) 0) 1 0)) (check-fail +r-sig-mismatch+ node))
      (t
       (letu ((own (param-list m)))
         ;; the impl's method may ask for no more than the trait's does
         (body-reset)
         (setq *nenv* 0)
         (env-add im)
         (with-trait-subst (im)
           (with-subst (tm own)
             (do-bounds (b tm)
               (letu ((tr (aref *bn-trait* b)) (self (ty-subst (aref *bn-self* b))) (from *ntmp*))
                 (copy-list-subst (aref *bn-args* b) (bn-arity tr))
                 (add-bound self tr from node)
                 (env-push *nbn*)))))
         (elaborate)
         (do-bounds (b m)
           (unless (env-has (aref *bn-self* b) (aref *bn-trait* b) (aref *bn-args* b))
             (check-fail +r-stricter+ node)))
         (letu ((want 0) (have (aref *df-type* m)))
           (with-trait-subst (im)
             (with-subst (tm own) (setq want (ty-subst (aref *df-type* tm)))))
           (setq want (norm want node) have (norm have node))
           (solve-rest)
           (setq want (zonk want) have (zonk have))
           (cond
             ((/= *bad* 0) nil)
             ((/= (tn want) (tn have)) (check-fail +r-method-params+ node))
             ((or (> (logand (ta have) 1) (logand (ta want) 1)) (/= (logand (ta have) 2) (logand (ta want) 2)))
              (check-fail +r-sig-mismatch+ node))
             (t (dotimes (i (tn want))
                  (unless (= (targ want i) (targ have i)) (check-fail +r-sig-mismatch+ node))))))
         (setq *body* 0))))))

(defun copy-fields (d ty)
  "each field of the struct or variant D, in the ADT type TY, is to be Copy"
  (declare (type (unsigned-byte 32) d ty))
  (do-df-kids (f d)
    (letu ((from *ntmp*))
      (push-ob (field-type f ty) *l-copy* from (aref *df-node* f) 0))))

(defun check-copy (im)
  "the fields of the type of the Copy impl IM are Copy (E0204)"
  (declare (type (unsigned-byte 32) im))
  (letu ((ty (aref *df-type* im)))
    (when (and (= (tk ty) +ty-adt+) (not (core-p (ta ty))))
      (body-reset)
      (impl-env im)
      (letu ((d (ta ty)))
        (if (= (dk d) +d-enum+)
            (do-df-kids (v d) (copy-fields v ty))
            (copy-fields d ty)))
      (solve-rest)
      (when (= *bad* +r-unsatisfied+) (setq *bad* +r-copy-field+)))))

(defun check-trait-impl (im)
  (declare (type (unsigned-byte 32) im))
  (letu ((tr (aref *df-trait* im)) (node (aref *df-node* im)))
    (when (/= (logand (aref *df-flags* im) +df-unsafe+) (logand (aref *df-flags* tr) +df-unsafe+))
      (check-fail (if (df-is tr +df-unsafe+) +r-impl-needs-unsafe+ +r-impl-unsafe+) node))
    (do-df-kids (m im)
      (when (= *bad* 0)
        (letu ((tm (member-named tr (aref *df-sym* m))))
          (cond ((= (dk m) +d-assoc+)
                 (when (= (assoc-named tr (aref *df-sym* m)) 0)
                   (check-fail-name (if (core-p tr) +r-core-method+ +r-extra-assoc+) (aref *df-node* m)
                                    (aref *df-sym* m))))
                ((or (= tm 0) (/= (dk m) +d-fn+))
                 ;; core's trait may have the item, which this checker does not declare
                 (check-fail-name (if (core-p tr) +r-core-method+ +r-extra-item+) (aref *df-node* m)
                                  (aref *df-sym* m)))
                (t (compare-method im m tm))))))
    (do-df-kids (tm tr)
      (when (and (not (df-is tm +df-body+))
                 (= (if (= (dk tm) +d-assoc+)
                        (assoc-named im (aref *df-sym* tm))
                        (member-named im (aref *df-sym* tm)))
                    0))
        (check-fail-name +r-missing-item+ node (aref *df-sym* tm))))
    ;; the trait's own bounds, its supertraits among them
    (when (= *bad* 0)
      (body-reset)
      (impl-env im)
      (with-trait-subst (im)
        (push-bounds tr node 0)
        ;; what the trait asks of each associated type, of the type that the impl gives
        (do-df-kids (a tr)
          (when (= (dk a) +d-assoc+)
            (letu ((m (assoc-named im (aref *df-sym* a))))
              (push-bounds a (if (= m 0) node (aref *df-node* m)) 0)
              ;; the type that it gives must come to an end
              (when (/= m 0) (norm (aref *df-type* m) (aref *df-node* m)))))))
      (solve-rest)
      (when (and (= *bad* 0) (= tr *l-copy*))
        (check-copy im)))))

(defun check-impls ()
  (loop for i from *ntraits0* below *ntraits*
        do (when (= *bad* 0) (trait-cycle (aref *traits* i) 0)))
  (loop for i from *nimpls0* below *nimpls*
        do (when (= *bad* 0)
             (letu ((im (aref *impls* i)))
               (impl-constrains im)
               (when (and (= *bad* 0) (not (core-p im))) (orphan im)))))
  (when (= *bad* 0) (check-overlap))
  (loop for i from *nimpls0* below *nimpls*
        do (when (and (= *bad* 0) (/= (aref *df-trait* (aref *impls* i)) 0))
             (check-trait-impl (aref *impls* i))))
  (setq *body* 0))

(defun check-written (first)
  "the bounds of each struct or enum type that was written, from the entry FIRST"
  (loop for i from first below *nwf*
        do (when (= *bad* 0)
             (letu ((ty (zonk (aref *wf-ty* i))) (item (aref *wf-item* i)))
               (body-reset)
               (if (= (dk item) +d-impl+) (impl-env item) (item-env item))
               (if (= (tk ty) +ty-proj+)
                   (letu ((from *ntmp*))
                     (loop for j from 1 below (tn ty) do (tmp-push (targ ty j)))
                     (push-ob (targ ty 0) (aref *df-owner* (ta ty)) from (aref *df-node* item) 0))
                   (letu ((d (ta ty)))
                     (dotimes (j (tn ty))
                       (setf (aref *sub-of* (pl (aref *df-gens* d) j)) (targ ty j)))
                     (push-bounds d (aref *df-node* item) 0)
                     (sub-clear d)))
               (solve-rest)))))

;;; ---- the entry ----------------------------------------------------------------------------------

;;; ---- core, once ---------------------------------------------------------------------------------

;; core's text is at the end of *SRC*, above any source that is taken, and core is checked before the
;; first source. Its tree and tables stay: a source is added after them, and the next source's reset
;; takes it off. Nothing that the check of a source writes is below the marks, but the root's bindings.
(def-u32-vars *core-ready* (*nbn0* 0 "core's bounds") (*high* 0 "the most nodes that a source had"))

(defun check-reset ()
  "drop what the last source added"
  (dotimes (i (+ *ndef* 1)) (setf (aref *sub-of* i) 0 (aref *mark* i) 0))
  (resolve-reset)
  (types-reset)
  (when (> *nnodes* *high*) (setq *high* *nnodes*))
  (loop for i from (if (= *core-ready* 0) 0 *nnodes-base*) below *high*
        do (setf (aref *nt* i) 0 (aref *nr* i) 0 (aref *na* i) 0 (aref *ng* i) 0 (aref *ns* i) 0 (aref *nc* i) 0
                 (aref *nd-def* i) 0))
  (setq *nbn* *nbn0* *nenv* 0 *nwf* 0 *nlc* 0 *ngs* 0 *nls* 0 *nob* 0 *neq* 0 *body* 0 *proj-depth* 0))

(defun check-crate ()
  "what the parser added last: core, or a source after it"
  (collect-crate *root*)
  (when (= *bad* 0) (resolve-imports))
  (when (and (= *bad* 0) (= *ndef0* 0)) (lang-items))
  (when (= *bad* 0) (signatures))
  ;; which parameters a type uses, before what constrains an impl's
  (when (= *bad* 0) (used-params))
  (when (= *bad* 0) (check-impls))
  (when (= *bad* 0) (check-types))
  (when (= *bad* 0) (check-written 0))
  (letu ((written *nwf*))
    (do-items (d *nitems0*)
      (when (and (= *bad* 0) (not (df-is d +df-foreign+)))
        (kcase (dk d)
          (+d-fn+ (check-fn d))
          ((+d-const+ +d-static+) (check-const d))
          (t nil))))
    ;; the types that the bodies wrote
    (when (= *bad* 0) (check-written written)))
  (do-items (d *nitems0*)
    (when (and (= *bad* 0) (= (dk d) +d-const+)) (const-cycle d 0)))
  ;; core is not borrow checked: a body of it that a program calls is taken by its signature
  (when (and (= *bad* 0) (= *core-ready* 1)) (borrowck-crate)))

(defun marks-clear ()
  "no core: the next check makes it"
  (setq *core-ready* 0 *lex-at* 0 *ntk-base* 0 *nnodes-base* 1 *nlst-base* 0 *nsym0* 0 *nty0* 0 *npool0* 1
        *ndef0* 0 *nbind0* 0 *nim0* 0 *nunder0* 0 *nimpls0* 0 *ntraits0* 0 *nitems0* 0 *nbn0* 0
        *root-bind0* 0))

(defun core-load ()
  "parse and check core, and mark where it ends -> 1, or 0 with its reason in *BAD*"
  (let ((n *nsrc*) (at (- +src-cap+ +core-len+)))
    (declare (type (unsigned-byte 32) n at))
    (marks-clear)
    (dotimes (i +core-len+)
      (setf (aref *src* (+ at i)) (aref *core-text* i)))
    (setq *lex-at* at *core-at* at *nsrc* +src-cap+ *bad* 0)
    (if (= (rs-parse) +rs-ok+)
        (progn (check-reset) (check-crate))
        (setq *bad* +r-full+ *bad-tok* 0))
    (setq *lex-at* 0 *nsrc* n)
    (if (/= *bad* 0)
        0
        (progn (setq *ntk-base* *ntk* *nnodes-base* *nnodes* *nlst-base* *nlst* *nsym0* *nsym* *nty0* *nty*
                     *npool0* *npool* *ndef0* *ndef* *nbind0* *nbind* *nim0* *nim* *nunder0* *nunder*
                     *nimpls0* *nimpls* *ntraits0* *ntraits* *nitems0* *nitems* *nbn0* *nbn*
                     *root-bind0* (aref *df-first-bind* *root-mod*) *core-ready* 1)
               1))))

(defun rs-check ()
  "parse and type the source -> +CK-OK+, +CK-ERROR+, +CK-REFUSED+ or +CK-SYNTAX+"
  (cond
    ;; a source this long is over core's text, or would be
    ((>= *nsrc* (- +src-cap+ +core-len+))
     (marks-clear)
     ;; the report names the source's first byte: no token of it was lexed
     (setf (aref *tk-start* 0) 0)
     (setq *bad* +r-full+ *bad-tok* 0 *bad-sym* 0 *ntk* 1)
     +ck-refused+)
    ((and (= *core-ready* 0) (= (core-load) 0)) +ck-refused+)
    ((/= (rs-parse) +rs-ok+) +ck-syntax+)
    (t (check-reset)
       (check-crate)
       (cond ((= *bad* 0) +ck-ok+)
             ((= (reason-code *bad*) 0) +ck-refused+)
             (t +ck-error+)))))

;;; ---- the report ---------------------------------------------------------------------------------

(defmacro wr (&rest parts)
  "write formatted pieces: string literal, :nl, (:sym x), (:ty x), (:def x), (:dec x), or a form"
  `(progn
     ,@(loop for p in parts
             collect (cond ((stringp p) `(host-write-string ,p))
                           ((eq p :nl) '(host-newline))
                           ((and (consp p) (eq (car p) :sym)) `(sym-write ,(cadr p)))
                           ((and (consp p) (eq (car p) :ty)) `(type-write ,(cadr p)))
                           ((and (consp p) (eq (car p) :def)) `(def-write ,(cadr p)))
                           ((and (consp p) (eq (car p) :dec)) `(host-write-dec ,(cadr p)))
                           (t p)))))

(defun rs-check-report (status)
  "one line: the verdict, or the line, the column and the reason"
  (declare (type (unsigned-byte 32) status))
  (cond
    ((= status +ck-ok+) (wr "typed and borrow checked"))
    (t (letu ((pos (tok-start *bad-tok*)) (code (reason-code *bad*)))
         (wr (:dec (line-of pos)) ":" (:dec (column-of pos)))
         (cond ((= code 0) (wr ": not checked: "))
               ;; a deny lint: rustc's error has no code
               ((= code 1) (wr ": error: "))
               (t (wr ": error E"
                      (when (< code 1000) (host-write-string "0"))
                      (when (< code 100) (host-write-string "0"))
                      (when (< code 10) (host-write-string "0"))
                      (:dec code) ": ")))
         (reason-write *bad*)
         (when (/= *bad-sym* 0) (wr " `" (:sym *bad-sym*) "`")))))
  (host-newline))

;;; ---- the typed tree as text ---------------------------------------------------------------------

(defun int-write (code)
  (declare (type (unsigned-byte 32) code))
  (host-write-string
   (case code
     ((0) "i8") ((1) "i16") ((2) "i32") ((3) "i64") ((4) "i128") ((5) "isize")
     ((6) "u8") ((7) "u16") ((8) "u32") ((9) "u64") ((10) "u128") (t "usize"))))

(defun types-write (ty from upto)
  "the list of TY from FROM to UPTO, with commas"
  (declare (type (unsigned-byte 32) ty from upto))
  (loop for i from from below upto
        do (when (> i from) (wr ", "))
           (type-write (targ ty i))))

(defun type-write (ty)
  (declare (type (unsigned-byte 32) ty))
  (letu ((x (shallow ty)))
    (kcase (tk x)
      (+ty-bool+ (wr "bool"))
      (+ty-char+ (wr "char"))
      (+ty-str+ (wr "str"))
      (+ty-never+ (wr "!"))
      (+ty-int+ (int-write (ta x)))
      (+ty-float+ (host-write-string (if (= (ta x) 32) "f32" "f64")))
      (+ty-tuple+ (wr "(" (types-write x 0 (tn x)) (when (= (tn x) 1) (wr ",")) ")"))
      (+ty-adt+
       (wr (:sym (aref *df-sym* (ta x)))
           (when (> (tn x) 0) (wr "<" (types-write x 0 (tn x)) ">"))))
      (+ty-proj+
       (letu ((a (ta x)))
         (wr "<" (:ty (targ x 0)) " as " (:sym (aref *df-sym* (aref *df-owner* a)))
             (when (> (tn x) 1) (wr "<" (types-write x 1 (tn x)) ">"))
             ">::" (:sym (aref *df-sym* a)))))
      (+ty-ref+ (wr (host-write-string (if (= (ta x) 1) "&mut " "&")) (:ty (elem x))))
      (+ty-ptr+ (wr (host-write-string (if (= (ta x) 1) "*mut " "*const ")) (:ty (elem x))))
      (+ty-array+ (wr "[" (:ty (elem x)) "; " (:dec (ta x)) "]"))
      (+ty-slice+ (wr "[" (:ty (elem x)) "]"))
      (+ty-fnptr+
       (wr (when (= (logand (ta x) 1) 1) (wr "unsafe "))
           (when (= (logand (ta x) 2) 2) (wr "extern "))
           "fn(" (types-write x 0 (- (tn x) 1)) ") -> " (:ty (targ x (- (tn x) 1)))))
      (+ty-fnitem+
       (wr "{fn " (:sym (aref *df-sym* (ta x)))
           (when (> (tn x) 1) (wr "::<" (types-write x 1 (tn x)) ">")) "}"))
      (+ty-param+
       (if (= (aref *df-sym* (ta x)) 0) (wr "Self") (sym-write (aref *df-sym* (ta x)))))
      (t (wr "_")))))

(defun def-write (d)
  "the path of the definition D"
  (declare (type (unsigned-byte 32) d))
  (letu ((o (aref *df-owner* d)))
    (cond ((= o 0) nil)
          ((= (dk o) +d-impl+) (wr (:ty (aref *df-type* o)) "::"))
          (t (wr (:def o) "::"))))
  (sym-write (aref *df-sym* d)))

(defun adjust-write (a)
  (declare (type (unsigned-byte 32) a))
  (dotimes (i (logand a 255)) (wr " deref"))
  (when (/= (logand a +ad-ref+) 0) (wr " &"))
  (when (/= (logand a +ad-refmut+) 0) (wr " &mut"))
  (when (/= (logand a +ad-unsize+) 0) (wr " unsize"))
  (when (/= (logand a +ad-reify+) 0) (wr " reify"))
  (when (/= (logand a +ad-ptr+) 0) (wr " as-ptr")))

(defun dump-node (n)
  "what lowering needs of each node below N that is more than its type: methods, adjustments, and the
arguments of generic items"
  (declare (type (unsigned-byte 32) n))
  (letu ((k (nk n)) (r (aref *nr* n)) (a (aref *na* n)))
    (when (and (= k +n-field-expr+) (flag-p n +fl-call+) (/= r 0))
      (wr "    ." (:sym (aref *df-sym* r)) " = " (:def r)
          " Self=" (:ty (aref *ns* n)) " : " (:ty (aref *nt* n)) :nl))
    (when (and (/= (aref *ng* n) 0) (/= r 0) (< r +res-local+) (= (dk r) +d-fn+))
      (letu ((at (aref *ng* n)) (o (aref *df-owner* r))
             (count (+ (aref *df-ngens* r)
                       (if (and (/= o 0) (in-set (dk o) +d-impl+ +d-trait+)) (aref *df-ngens* o) 0))))
        (when (> count 0)
          (wr "    " (:def r) "::<"
              (dotimes (i count) (when (> i 0) (wr ", ")) (type-write (pl at i)))
              ">" :nl))))
    (when (and (/= (logand a (logxor +ad-reborrow+ #xFFFFFFFF)) 0) (/= k +n-pat-path+) (< k +n-pat-wild+))
      (wr "    adjust "
          (text-write (aref *tk-start* (aref *nd-t0* n)) (aref *tk-len* (aref *nd-t0* n)))
          ":" (adjust-write a) :nl))
    (unless (in-set k +n-ident+ +n-lit+ +n-tt+)
      (do-kids (c n) (dump-node c)))))

(defun rs-check-dump ()
  "after +CK-OK+: each function with its signature, its locals' types and what else lowering reads"
  (letu ((l 1))
    (do-items (d)
      (when (and (= (dk d) +d-fn+) (not (df-is d +df-foreign+)) (not (core-p d)))
        (letu ((node (aref *df-node* d)) (blk (find-kid node +n-block+)))
          (wr "  " (:def d) ": " (:ty (aref *df-type* d)) :nl)
          (when (/= blk 0)
            (setq l 1)
            (loop while (<= l *nlc*)
                  do (letu ((at (aref *lc-node* l)))
                       (when (and (>= (aref *nd-t0* at) (aref *nd-t0* node))
                                  (< (aref *nd-t0* at) (aref *nd-t1* node)))
                         (wr "    " (when (/= (logand (aref *lc-flags* l) +lc-mut+) 0) (wr "mut "))
                             (:sym (aref *lc-sym* l)) ": " (:ty (aref *lc-ty* l)) :nl)))
                     (setq l (+ l 1)))
            (dump-node blk)))))))

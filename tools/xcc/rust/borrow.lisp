;;;; borrow.lisp - loans in scope, what conflicts with them, and the borrow check of a crate [RUSTREF]
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A loan is in scope from its borrow to where its region ends or the borrowed local is written over.
;;;; Each access of each statement is compared with each loan in scope. A two-phase borrow counts as a
;;;; shared one until the call that uses it [RUSTCDEV two-phase borrows].

(in-package :xcc.rust)

(declaim (type (simple-array (unsigned-byte 32) (#.+bits-cap+)) *lsc* *res*)
         (type (unsigned-byte 32) *wn*))
(def-u32s +bits-cap+ *lsc* *res*)
(defvar *wn* 1 "words of a set of loans")

;;; ---- which loans reach each statement -----------------------------------------------------------

(defun kill-local (v)
  "the loans of what is in the local V leave the row in *TB*"
  (declare (type (unsigned-byte 32) v))
  (loop for l from 1 below *nln*
        do (when (= (place-local (aref *ln-pl* l)) v) (bit-clear *tb* 0 l))))

(defun loan-step (s)
  "what S does to the loans in *TB*"
  (declare (type (unsigned-byte 32) s))
  (let ((k (aref *st-kind* s)) (d (dest-place s)))
    (declare (type (unsigned-byte 32) k d))
    (cond ((and (/= d 0) (= (aref *pl-up* d) 0)) (kill-local (aref *pl-arg* d)))
          ((= k +s-dead+) (kill-local (aref *st-a* s)))
          (t nil))
    (when (and (= k +s-assign+) (= (aref *st-b* s) +rv-ref+) (/= (aref *st-e* s) 0))
      (bit-set *tb* 0 (aref *st-e* s)))
    (when (= k +s-fake+)
      (if (= (aref *st-b* s) 0)
          (bit-set *tb* 0 (aref *st-a* s))
          (bit-clear *tb* 0 (aref *st-a* s))))))

(defun loan-into (to)
  "the loans in *TB* whose region has the point TO reach it"
  (declare (type (unsigned-byte 32) to))
  (when (/= to 0)
    (loop for l from 1 below *nln*
          do (when (and (bit-on *tb* 0 l) (bit-on *rv* (region-row (aref *ln-reg* l)) to)
                        (not (bit-on *lsc* (* to *wn*) l)))
               (bit-set *lsc* (* to *wn*) l)
               (setq *grew* 1)))))

(defun loan-flow ()
  (setq *wn* (words *nln*))
  (if (or (> *wn* 512) (>= (* *wn* *nst*) +bits-cap+))
      (mir-full)
      (progn
        (dotimes (i (* *wn* *nst*)) (setf (aref *lsc* i) 0))
        (setq *grew* 1)
        (loop while (= *grew* 1)
              do (setq *grew* 0)
                 (loop for s from 1 below *nst*
                       do (when (= (aref *reach* s) 1)
                            (dotimes (w *wn*) (setf (aref *tb* w) (aref *lsc* (+ (* s *wn*) w))))
                            (loan-step s)
                            (loan-into (aref *sx1* s))
                            (loan-into (aref *sx2* s))))))))

(defun reservations ()
  "for each two-phase loan, the statements between its borrow and the call that activates it"
  (setq *wp* (words *nst*))
  (if (>= (* *wp* *nln*) +bits-cap+)
      (mir-full)
      (loop for l from 1 below *nln*
            do (let ((act (aref *ln-act* l)) (row (* l *wp*)) (start (aref *ln-st* l)))
                 (declare (type (unsigned-byte 32) act row start))
                 (dotimes (w *wp*) (setf (aref *res* (+ row w)) 0))
                 (when (= act #xFFFFFFFF) (setf (aref *ln-act* l) 0) (setq act 0))
                 (when (and (/= act 0) (/= (aref *sx1* start) 0))
                   (bit-set *res* row (aref *sx1* start))
                   (setq *grew* 1)
                   (loop while (= *grew* 1)
                         do (setq *grew* 0)
                            (loop for s from 1 below *nst*
                                  do (when (and (bit-on *res* row s) (/= s act))
                                       (reserve-into row (aref *sx1* s))
                                       (reserve-into row (aref *sx2* s))))))))))

(defun reserve-into (row to)
  (declare (type (unsigned-byte 32) row to))
  (when (and (/= to 0) (not (bit-on *res* row to)))
    (bit-set *res* row to)
    (setq *grew* 1)))

;;; ---- conflicts ----------------------------------------------------------------------------------

(defconstant +ac-copy+ 1)
(defconstant +ac-move+ 2)
(defconstant +ac-assign+ 3)
(defconstant +ac-mut+ 4)
(defconstant +ac-shared+ 5)
(defconstant +ac-dead+ 6)

(defun write-access (a)
  (declare (type (unsigned-byte 32) a))
  (or (= a +ac-move+) (= a +ac-assign+) (= a +ac-mut+) (= a +ac-dead+)))

(defun place-depth (p)
  (declare (type (unsigned-byte 32) p))
  (let ((q p) (n 0))
    (declare (type (unsigned-byte 32) q n))
    (loop while (/= (aref *pl-up* q) 0) do (setq q (aref *pl-up* q) n (+ n 1)))
    n))

(defun overlaps (a b deep)
  "does an access of the place A touch the borrowed place B; DEEP 1: of all that A reaches"
  (declare (type (unsigned-byte 32) a b deep))
  (let ((x a) (y b) (da (place-depth a)) (db (place-depth b)) (through nil))
    (declare (type (unsigned-byte 32) x y da db))
    ;; the borrowed place past A's depth: is there a reference in it
    (loop for i from da below db
          do (when (= (aref *pl-kind* y) +pj-deref+) (setq through t))
             (setq y (aref *pl-up* y)))
    (loop for i from db below da do (setq x (aref *pl-up* x)))
    (loop while (and (/= x y) (/= (aref *pl-up* x) 0))
          do (when (and (= (aref *pl-kind* x) (aref *pl-kind* y))
                        (/= (aref *pl-arg* x) (aref *pl-arg* y))
                        (or (= (aref *pl-kind* x) +pj-field+) (= (aref *pl-kind* x) +pj-variant+)))
               (return-from overlaps nil))
             (setq x (aref *pl-up* x) y (aref *pl-up* y)))
    (and (or (= x y) (= (aref *pl-arg* x) (aref *pl-arg* y)))
         (or (<= db da) (= deep 1) (not through)))))

(defun loan-reserved (l s)
  (declare (type (unsigned-byte 32) l s))
  (and (/= (aref *ln-act* l) 0) (bit-on *res* (* l *wp*) s)))

(defun dead-code (l)
  "why a borrowed local may not end here"
  (declare (type (unsigned-byte 32) l))
  (let ((v (place-local (aref *ln-pl* l))) (out (region-escapes (aref *ln-reg* l))))
    (declare (type (unsigned-byte 32) v))
    (cond ((and out (/= (logand (aref *lv-flags* v) +lf-maybe-promoted+) 0)) +r-bk-promote+)
          (out +r-return-local+)
          ((= (aref *lv-kind* v) +lv-temp+) +r-temp-dropped+)
          (t +r-short-life+))))

(defun conflict-code (l a)
  (declare (type (unsigned-byte 32) l a))
  (cond ((= (aref *ln-mut* l) 2) +r-bk-guard+)
        ((= a +ac-move+) +r-move-borrowed+)
        ((= a +ac-copy+) +r-use-mut-borrowed+)
        ((= a +ac-assign+) +r-assign-borrowed+)
        ((= a +ac-mut+) (if (= (aref *ln-mut* l) 1) +r-mut-mut+ +r-shared-mut+))
        ((= a +ac-shared+) +r-shared-mut+)
        (t (dead-code l))))

(defun access (s place deep a self)
  "the statement S accesses PLACE as A, beside the loans that reach it but SELF"
  (declare (type (unsigned-byte 32) s place deep a self))
  (when (= *bad* 0)
    (let ((write (write-access a)))
      (loop for l from 1 below *nln*
            do (when (and (/= l self) (= *bad* 0) (bit-on *lsc* (* s *wn*) l)
                          (or write (and (= (aref *ln-mut* l) 1) (not (loan-reserved l s))))
                          (overlaps place (aref *ln-pl* l) (if (= (aref *ln-mut* l) 2) 1 deep)))
                 (check-fail (conflict-code l a) *here*))))))

(defun check-operands (s)
  (declare (type (unsigned-byte 32) s))
  (let ((first (aref *st-c* s)))
    (declare (type (unsigned-byte 32) first))
    (dotimes (i (operand-count s))
      (let ((o (+ first i)))
        (declare (type (unsigned-byte 32) o))
        (cond ((= (aref *opd-kind* o) +o-copy+) (access s (aref *opd-val* o) 1 +ac-copy+ 0))
              ((= (aref *opd-kind* o) +o-move+) (access s (aref *opd-val* o) 1 +ac-move+ 0))
              (t nil))))))

(defun check-rvalue (s)
  (declare (type (unsigned-byte 32) s))
  (let ((p (rv-place s)))
    (declare (type (unsigned-byte 32) p))
    (when (/= p 0)
      (let ((rv (aref *st-b* s)) (mut (aref *st-d* s)))
        (declare (type (unsigned-byte 32) rv mut))
        (cond ((= rv +rv-ref+)
               (let ((l (aref *st-e* s)))
                 (declare (type (unsigned-byte 32) l))
                 ;; a two-phase borrow starts as a read; pass 0 for self so a loan
                 ;; still alive from an earlier loop iteration conflicts with itself
                 (if (and (= mut 1) (or (= l 0) (= (aref *ln-act* l) 0)))
                     (access s p 1 +ac-mut+ 0)
                     (access s p 1 +ac-shared+ 0))))
              ((= rv +rv-raw+) (access s p 1 (if (= mut 1) +ac-mut+ +ac-shared+) 0))
              ((= rv +rv-next+) (access s p 1 (if (= mut 1) +ac-mut+ +ac-copy+) 0))
              ((= rv +rv-discr+) (access s p 0 +ac-copy+ 0))
              (t (access s p 1 +ac-copy+ 0)))))))

(defun check-return (s)
  "no loan of what the function owns outlives it"
  (declare (type (unsigned-byte 32) s))
  (loop for l from 1 below *nln*
        do (when (and (= *bad* 0) (bit-on *lsc* (* s *wn*) l) (/= (aref *ln-mut* l) 2))
             (let ((p (aref *ln-pl* l)))
               (declare (type (unsigned-byte 32) p))
               (let ((k (aref *lv-kind* (place-local p))) (q p) (through nil))
                 (declare (type (unsigned-byte 32) k q))
                 (loop while (/= (aref *pl-up* q) 0)
                       do (when (= (aref *pl-kind* q) +pj-deref+) (setq through t))
                          (setq q (aref *pl-up* q)))
                 (unless (or through (= k +lv-static+) (= k +lv-promoted+))
                   (check-fail (dead-code l) *here*)))))))

(defun check-conflicts ()
  (loop for s from 1 below *nst*
        do (when (and (= (aref *reach* s) 1) (= *bad* 0))
             (setq *here* (aref *st-node* s))
             (let ((k (aref *st-kind* s)) (d (dest-place s)))
               (declare (type (unsigned-byte 32) k d))
               (check-operands s)
               (check-rvalue s)
               (when (= k +s-access+) (access s (aref *st-a* s) 1 (if (= (aref *st-b* s) 1) +ac-mut+ +ac-copy+) 0))
               ;; the call activates its two-phase borrows
               (when (= k +s-call+)
                 (loop for l from 1 below *nln*
                       do (when (= (aref *ln-act* l) s) (access s (aref *ln-pl* l) 1 +ac-mut+ l))))
               (when (/= d 0) (access s d 0 +ac-assign+ 0))
               (when (= k +s-dead+) (access s (lv-place (aref *st-a* s)) 0 +ac-dead+ 0))
               (when (= k +s-return+) (check-return s))))))

;;; ---- a function ---------------------------------------------------------------------------------

(def-u32s +arg-cap+ *param-sp*)

(defun borrow-reset ()
  (setq *nlv* 1 *npc* 1 *nst* 1 *nbb* 1 *nopd* 0 *ncs* 0 *nln* 1 *nrho* 0 *nsk* 0 *level* 0 *nlo* 0 *narg* 0 *in-guard* 0
        *nrp* 0 *nrs* 0 *nrg* 1 *nunder-r* 0 *under-floor* 0 *wf-mode* 0)
  (dotimes (i +rg-cap+) (setf (aref *rg-univ* i) 0))
  (dotimes (i +uv-cap+) (setf (aref *ur-lo* i) 0 (aref *ur-hi* i) 0))
  (loop for l from 0 to *nlc* do (setf (aref *gl2v* l) 0 (aref *l2v* l) 0))
  ;; region 0 is 'static
  (setq *nuv* 1)
  (setf (aref *rg-univ* 0) 1 (aref *uv-rg* 0) 0))

(defun param-generics (d)
  "the generic parameters that D's signature names have no regions here"
  (declare (type (unsigned-byte 32) d))
  (let ((o (aref *df-owner* d)))
    (declare (type (unsigned-byte 32) o))
    (setq *npmap* 0)
    (when (and (/= o 0) (or (= (dk o) +d-impl+) (= (dk o) +d-trait+)))
      (dotimes (i (aref *df-ngens* o)) (pm-add (pl (aref *df-gens* o) i) 0))
      (when (= (dk o) +d-trait+) (pm-add (aref *df-value* o) 0)))
    (dotimes (i (aref *df-ngens* d)) (pm-add (pl (aref *df-gens* d) i) 0))))

(defun signature-locals (d sig)
  "the universal regions of D, and the locals of its result (local 1) and parameters"
  (declare (type (unsigned-byte 32) d sig))
  (param-generics d)
  (let ((ncode (aref *sg-ncode* d)) (n (- (tn sig) 1)) (at (aref *sg-at* d)) (raw (aref *df-type* d))
        (ret-sp 0))
    (declare (type (unsigned-byte 32) ncode n at raw ret-sp))
    (when (or (>= ncode +pm-cap+) (>= n +arg-cap+)) (bk-fail +r-bk-full+ *here*) (setq ncode 0 n 0))
    (setf (aref *cm-val* 0) 0)
    (dotimes (i ncode) (setf (aref *cm-val* (+ i 1)) (new-universal)))
    (dotimes (i (aref *sg-npair* d))
      (declare-outlives (aref *cm-val* (aref *rt* (+ (aref *sg-pair* d) (* i 2))))
                        (aref *cm-val* (aref *rt* (+ (aref *sg-pair* d) (* i 2) 1)))))
    (dotimes (i n)
      (let ((from *nrs*) (cty (targ sig i)))
        (declare (type (unsigned-byte 32) from cty))
        (check-fnptrs cty)
        (setq at (inst (targ raw i) cty at))
        (setf (aref *param-sp* i) (rp-take from))))
    (let ((from *nrs*) (ret (targ sig n)))
      (declare (type (unsigned-byte 32) from ret))
      (check-fnptrs ret)
      (unless (= (targ raw n) +ty-never+) (inst (targ raw n) ret at))
      (setq ret-sp (rp-take from)))
    ;; what the signature's types need holds in the body [RUSTREF implied bounds]
    (setq *wf-mode* 1)
    (new-local-at +lv-return+ (targ sig n) ret-sp *here* +lf-mut+)
    (dotimes (i n)
      (wf-type (targ sig i) (aref *param-sp* i)))
    (wf-type (targ sig n) ret-sp)
    (setq *wf-mode* 0)))

(defun self-local (p)
  (declare (type (unsigned-byte 32) p))
  (loop for l from 1 to *nlc*
        do (when (= (aref *lc-node* l) p) (return-from self-local l)))
  0)

(defun param-locals (params sig)
  (declare (type (unsigned-byte 32) params sig))
  (dotimes (i (nn params))
    (let ((p (unwrap (kid params i))))
      (declare (type (unsigned-byte 32) p))
      (when (= *bad* 0)
        (let ((ty (targ sig i)) (sp (aref *param-sp* i))
              (plain (if (= (nk p) +n-self-param+) p (plain-binding (kid p 0)))))
          (declare (type (unsigned-byte 32) ty sp plain))
          (setq *here* p)
          (cond ((/= plain 0)
                 (let ((l (if (= (nk p) +n-self-param+) (self-local p) (- (aref *nr* plain) +res-local+))))
                   (declare (type (unsigned-byte 32) l))
                   (setf (aref *l2v* l)
                         (new-local-at +lv-param+ ty sp plain
                                       (if (/= (logand (aref *lc-flags* l) +lc-mut+) 0) +lf-mut+ 0)))))
                (t (let ((v (new-local-at +lv-param+ ty sp p 0)))
                     (declare (type (unsigned-byte 32) v))
                     (setq *bind-owner* 1)
                     (irrefutable (kid p 0) (lv-place v))))))))))

(defun borrowck-fn (d)
  (declare (type (unsigned-byte 32) d))
  (let ((node (aref *df-node* d)))
    (declare (type (unsigned-byte 32) node))
    (let ((body (find-kid node +n-block+)) (params (find-kid node +n-params+)) (sig (aref *df-type* d)))
      (declare (type (unsigned-byte 32) body params sig))
      (when (/= body 0)
        (body-reset)
        (enter-item d)
        (item-env d)
        (setq sig (norm-now sig node))
        (solve)
        (setq sig (zonk sig))
        (fn-template d)
        (borrow-reset)
        (setq *here* node *tw-node* node)
        (when (= *bad* 0) (signature-locals d sig))
        (when (= *bad* 0)
          (switch-to (new-block))
          (setq *level* 1)
          (param-locals params sig)
          (build-into (lv-place 1) body 0)
          (setq *here* body)
          (scope-dead 1)
          (emit +s-return+ 0 0 0 0 0))
        (when (= *bad* 0) (successors) (init-flow))
        (when (= *bad* 0) (init-check))
        (when (= *bad* 0) (live-flow))
        (when (= *bad* 0) (solve-regions))
        (when (= *bad* 0) (universal-check))
        (when (= *bad* 0) (loan-flow))
        (when (= *bad* 0) (reservations))
        (when (= *bad* 0) (check-conflicts))
        (when (= *bad* 0) (check-panics))))))

;;; ---- an impl's method beside the trait's --------------------------------------------------------

(defconstant +map-cap+ 64)
(def-u32s +map-cap+ *to-trait* *to-impl*)

(defun codes-match (a b)
  "the code A of the impl's method is the code B of the trait's, one for one"
  (declare (type (unsigned-byte 32) a b))
  (cond ((or (= a 0) (= b 0)) (= a b))
        ((or (>= a +map-cap+) (>= b +map-cap+)) nil)
        ((and (= (aref *to-trait* a) 0) (= (aref *to-impl* b) 0))
         (setf (aref *to-trait* a) b (aref *to-impl* b) a)
         t)
        (t (and (= (aref *to-trait* a) b) (= (aref *to-impl* b) a)))))

(defun sig-match (it at tt bt self-n self)
  "the impl's type IT with its codes at AT in *RT* borrows as the trait's TT does (codes at BT, its Self
the parameter SELF)"
  (declare (type (unsigned-byte 32) it at tt bt self-n self))
  (cond
    ((or (and (= (tk tt) +ty-param+) (= (ta tt) self)) (= (tk tt) +ty-proj+))
     ;; where the trait says Self or an associated type, the impl may name only its own lifetimes
     (dotimes (i (nslots it))
       (when (> (aref *rt* (+ at i)) self-n) (return-from sig-match nil)))
     t)
    ((= (nslots it) 0) (= (nslots tt) 0))
    ((or (/= (tk it) (tk tt)) (/= (tn it) (tn tt))) nil)
    (t
     (let ((lts (cond ((= (tk it) +ty-ref+) 1) ((= (tk it) +ty-adt+) (aref *df-nlt* (ta it))) (t 0))))
       (declare (type (unsigned-byte 32) lts))
       (dotimes (i lts)
         (unless (codes-match (aref *rt* (+ at i)) (aref *rt* (+ bt i))) (return-from sig-match nil)))
       (setq at (+ at lts) bt (+ bt lts))
       (dotimes (i (tn it))
         (unless (sig-match (targ it i) at (targ tt i) bt self-n self) (return-from sig-match nil))
         (setq at (+ at (nslots (targ it i))) bt (+ bt (nslots (targ tt i)))))
       t))))

(defun check-impl-sig (d)
  "a method of an impl of a trait borrows as the trait declares: callers may rely on either"
  (declare (type (unsigned-byte 32) d))
  (let ((o (aref *df-owner* d)))
    (declare (type (unsigned-byte 32) o))
    (when (and (/= o 0) (= (dk o) +d-impl+) (/= (aref *df-trait* o) 0))
      (let ((tr (aref *df-trait* o)) (m 0))
        (declare (type (unsigned-byte 32) tr m))
        (dotimes (i (aref *df-nkids* tr))
          (let ((c (df-kid tr i)))
            (declare (type (unsigned-byte 32) c))
            (when (and (= (dk c) +d-fn+) (= (aref *df-sym* c) (aref *df-sym* d))) (setq m c))))
        ;; core's signatures hold no lifetime bounds, and their templates are made the same way
        (when (/= m 0)
          (fn-template d)
          (fn-template m)
          (when (= *bad* 0)
            (let ((it (aref *df-type* d)) (tt (aref *df-type* m)) (at (aref *sg-at* d)) (bt (aref *sg-at* m))
                  (ok (and (= (aref *sg-npair* d) 0) (= (aref *sg-npair* m) 0))))
              (declare (type (unsigned-byte 32) it tt at bt))
              (dotimes (i +map-cap+) (setf (aref *to-trait* i) 0 (aref *to-impl* i) 0))
              (when (/= (tn it) (tn tt)) (setq ok nil))
              (when ok
                (dotimes (i (tn it))
                  (unless (sig-match (targ it i) at (targ tt i) bt (nslots (aref *df-type* o))
                                     (aref *df-value* tr))
                    (setq ok nil))
                  (setq at (+ at (nslots (targ it i))) bt (+ bt (nslots (targ tt i))))))
              (unless ok (bk-fail +r-bk-sig+ (aref *df-node* d))))))))))

;;; ---- the crate ----------------------------------------------------------------------------------

(defun borrowck-crate ()
  "borrow check each function of what was parsed last"
  (setq *nrt* 2)
  (dotimes (i (+ *ndef* 1)) (setf (aref *sg-at* i) 0 (aref *var-at* i) 0 (aref *io-at* i) 0 (aref *io-n* i) 0))
  (setq *nrp* 0 *nrs* 0 *nunder-r* 0)
  (variances)
  (loop for i from *nitems0* below *nitems*
        do (let ((d (aref *items* i)))
             (declare (type (unsigned-byte 32) d))
             (when (and (= *bad* 0) (= (dk d) +d-fn+) (not (df-is d +df-foreign+)))
               (check-impl-sig d)
               (when (= *bad* 0) (borrowck-fn d))))))

;;;; covermem.lisp - a cover with its own memo table, made inside another cover, is a cover from the top.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host's lane cover makes the covers of a lane's body with a memo table
;;;; of their own, inside the cover of an instruction. A cover that met a
;;;; cycle is kept only until the cover from the top of its memo table ends
;;;; (tile.lisp, *COVER-SCRATCH*), so such a cover must not read what a cover
;;;; with another memo table kept that way.
;;;;
;;;; Here (k) is spelled (p), and (p) is spelled (k) or the operand (l): a
;;;; cycle. Under the cover of (p), (k) meets (p) under way and has no cover.
;;;; From the top, (k) is covered through (p), by (l).

(in-package :isel)

(defun spellings (expr kind)
  (declare (ignore kind))
  (cond ((equal expr '(p)) (list '(k) '(l)))
        ((equal expr '(k)) (list '(p)))))

(defun cover-k ()
  "the cover of (k) with a memo table of its own, after (p) was covered with another"
  (cover '(p) :u32 nil (make-hash-table :test 'equal))
  (cover '(k) :u32 nil (make-hash-table :test 'equal)))

(defun show (what cost plan)
  (format t "~A: ~:[no cover~;~:*cost ~D, ~S~]~%" what cost plan))

(let ((*alternatives* 'spellings)
      (*leaf-p* (lambda (expr kind leaves) (declare (ignore kind leaves)) (equal expr '(l))))
      (*rewrites* nil)
      ;; one host operation, which none of these expressions is
      (*tile-source* (let ((tiles (list (list :op 'other :rkind :u32 :params '(x) :okinds '(:u32) :body '(other x)))))
                       (lambda () tiles))))
  (multiple-value-bind (cost plan) (cover-k)
    (show "(k) with its own memo table" cost plan))
  ;; the same two covers, made inside the cover of another expression
  (let ((*lane-cover* (lambda (expr kind leaves memo)
                        (declare (ignore expr kind leaves memo))
                        (cover-k))))
    (multiple-value-bind (cost plan) (cover '(logand (a) (b)) :u32 nil (make-hash-table :test 'equal))
      (show "the same inside another cover" cost plan)))
  ;; regression: ctx-memo-table invalidates on context change and cap, and cover :eq-cache matches memo
  (let* ((box (cons nil nil))
         (a (list 1)) (b (list 2))
         (t1 (core::ctx-memo-table box (list a b) 2)))
    (setf (gethash 'k1 t1) 11)
    (unless (eql (gethash 'k1 (core::ctx-memo-table box (list a b) 2)) 11)
      (error "ctx-memo-table missed same context"))
    (setf (gethash 'k2 t1) 22)
    (unless (zerop (hash-table-count (core::ctx-memo-table box (list a b) 2)))
      (error "ctx-memo-table did not clear at cap"))
    (setf (gethash 'k1 t1) 33)
    (unless (zerop (hash-table-count (core::ctx-memo-table box (list a (list 2)) 2)))
      (error "ctx-memo-table did not clear on context change")))
  (let* ((m (make-hash-table :test 'equal))
         (e (list 'p)))
    (multiple-value-bind (c1 p1) (cover e :u32 nil m)
      (multiple-value-bind (c2 p2) (cover e :u32 nil m)
        (unless (and (eql c1 c2) (equal p1 p2) (gethash :eq-cache m))
          (error "cover :eq-cache mismatch")))))
  ;; regression: unify fast-path (early fail, length/dotted mismatch, sext/wrap/logxor/logand views)
  (unless (and (equal (unify '(+ a b) '(+ 1 2) '(a b) nil) '((b . 2) (a . 1)))
               (eq (unify '(+ a b) '(- 1 2) '(a b) nil) :fail)
               (eq (unify '(+ a b) '(+ 1 2 3) '(a b) nil) :fail)
               (eq (unify '(a . b) '(1 . 2) '(a b) nil) :fail)
               (equal (unify '(sext 32 x) 7 '(x) nil) '((x . 7)))
               (equal (unify '(wrap 8 x) 255 '(x) nil) '((x . 255)))
               (equal (unify '(logxor x 5) 3 '(x) nil) '((x . 6)))
               (equal (unify '(logand x 31) '(wrap 5 y) '(x) nil) '((x . y)))
               (equal (unify '(sext 32 x) '(sext 32 (+ a b)) '(x) nil) '((x . (wrap 32 (+ a b))))))
    (error "unify fast-path mismatch"))
  ;; regression: cover-lane-body shares memo and uwidth closure across bodies in same env
  (clrhash *lane-body-memo*)
  (let ((lt (list (list :op 'ladd :rkind :lane32 :params '(x y) :okinds '(:lane32 :lane32) :body '(+ x y)))))
    (multiple-value-bind (c1 p1) (cover-lane-body '(+ a b) 32 '(a b) lt nil nil)
      (multiple-value-bind (c2 p2) (cover-lane-body '(+ (+ a b) a) 32 '(a b) lt nil nil)
        (unless (and (eql c1 1) (eql c2 2) (consp p1) (consp p2))
          (error "cover-lane-body shared memo mismatch")))))
  ;; regression: core::hoist-mem-read-if hoists matching pure memory reads out of IF/LET/%PLAN-NODE
  (let ((mrp (lambda (s) (and (symbolp s) (member (symbol-name s) '("LE-MEM" "MEM-READ") :test #'string=)))))
    (unless (and (equal (core::hoist-mem-read-if '(if c (%plan-node 1 (let ((a x)) (le-mem 32 a))) (le-mem 32 y)) mrp)
                        '(le-mem 32 (if c x y)))
                 (equal (core::hoist-mem-read-if '(if c (le-mem 32 x) (le-mem 16 y)) mrp)
                        '(if c (le-mem 32 x) (le-mem 16 y)))
                 (equal (core::hoist-mem-read-if '(if c (mem-read 32 x :le) (mem-read 32 y :be)) mrp)
                        '(if c (mem-read 32 x :le) (mem-read 32 y :be))))
      (error "hoist-mem-read-if mismatch")))
  ;; regression: core::prove-small-field-split splits <=2-bit selector fields and folds IFs
  (let ((seen nil))
    (unless (and (equal (core::find-small-split-field '(if (= s 0) x y) '((s . 2) (big . 5))) '(s . 2))
                 (null (core::find-small-split-field '(if (= big 0) x y) '((s . 2) (big . 5))))
                 (equal (core::subst-field-fold '(if (= s 1) a b) 's 1 #'simp) 'a)
                 (equal (core::prove-small-field-split '(if (= s 0) a b) '(if (= s 0) a b) '((s . 1)) nil #'simp
                          (lambda (as2 rf) (declare (ignore as2 rf)) nil)
                          (lambda (a2 b2 rf as2) (declare (ignore rf as2)) (push (cons a2 b2) seen) '(:proved))
                          (lambda (r1 r2) (declare (ignore r2)) r1))
                        '(:proved))
                 (equal seen '((b . b) (a . a))))
      (error "prove-small-field-split mismatch")))
  ;; regression: core::plan-cost-fast-table separates per-kind EQL tables and clears on context change
  (let* ((box (cons (list nil nil nil nil) nil))
         (m1 (list 'm1)) (m2 (list 'm2))
         (ti (core::plan-cost-fast-table box :i64 m1 0 16 '(a)))
         (tl (core::plan-cost-fast-table box :lane64 m1 0 16 '(a)))
         (tv (core::plan-cost-fast-table box :v128 m1 0 16 '(a))))
    (setf (gethash 42 ti) 101 (gethash 42 tl) 202 (gethash 42 tv) 303)
    (unless (and (eq ti (core::plan-cost-fast-table box :i64 m1 0 16 '(a)))
                 (eq tl (core::plan-cost-fast-table box :lane64 m1 0 16 '(a)))
                 (eq tv (core::plan-cost-fast-table box :v128 m1 0 16 '(a)))
                 (eql (gethash 42 ti) 101)
                 (eql (gethash 42 tl) 202)
                 (eql (gethash 42 tv) 303)
                 (null (core::plan-cost-fast-table box :other m1 0 16 '(a))))
      (error "plan-cost-fast-table separation or hit mismatch"))
    (core::plan-cost-fast-table box :lane64 m2 0 16 '(a))
    (unless (and (eql (gethash 42 ti) 101)
                 (zerop (hash-table-count tl))
                 (eql (gethash 42 tv) 303))
      (error "plan-cost-fast-table model change should only clear matching kind"))
    (setf (gethash 7 tl) 77)
    (core::plan-cost-fast-table box :lane64 m2 1 16 '(a))
    (unless (zerop (hash-table-count tl))
      (error "plan-cost-fast-table did not clear on bypass change"))))
  ;; regression: simp O(1) head dispatch across representative operators
  (unless (and (equal (simp '(lane-le 32 x 1)) '(wrap 32 (ash x -32)))
               (equal (simp '(ldb (byte 8 16) x)) '(wrap 8 (ash x -16)))
               (equal (simp '(wrap 8 (wrap 16 x))) '(wrap 8 x))
               (equal (simp '(logand 15 6)) 6)
               (equal (simp '(logior 1 2)) 3)
               (equal (simp '(if t a b)) 'a)
               (equal (simp '(if (= 1 1) a b)) 'a)
               (equal (simp '(+ 0 x)) 'x)
               (equal (simp '(ash x 0)) 'x)
               (equal (simp '(fadd :f32 0 a b)) (list 'fadd :f32 (nth 0 *rounding-modes*) 'a 'b)))
    (error "simp dispatch regression mismatch"))

;;;; affine.lisp - general 1D and multi-dimensional integer/modular affine transform algebra.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Complements src/core/dioph.lisp (multivariate polynomials & rational interpolation) and
;;;; src/core/analysis.lisp (range bounds) with exact integer and modular Z/2^w Z affine algebra:
;;;;   1. Modular inversion: Hensel/Newton quadratic lifting a^-1 mod 2^w (for odd a), extended
;;;;      Euclidean inverse a^-1 mod m, and 2-adic valuation v_2(n).
;;;;   2. 1D affine forms f(x) = a*x + b (over Z or Z/2^w Z): composition, exact inversion,
;;;;      O(log k) iteration f^k, pointwise linear combinations, alignment/divisibility inference,
;;;;      exact range/wrap-safety propagation, IR lifting & strength-reduced emission.
;;;;   3. Multi-dimensional affine forms y = A*x + b (over Z or Z/2^w Z): composition, exact
;;;;      fraction-free Bareiss determinant, unimodular (|det|=1) and modular (odd det) matrix
;;;;      inversion via exact adjugate, stride/offset canonicalisation, multi-dimensional bounds
;;;;      propagation, and nested loop/index affine fusion & strength reduction.
;;;;   4. Live core:rules identity-rewrite hook (:affine) for modular affine composition fusion,
;;;;      multiplicative inverse cancellation, offset folding, and alignment mask elimination.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

;;; ============================================================================
;;; 1. Exact modular inverse (Hensel / Newton) & divisibility helpers
;;; ============================================================================

(defun affine-mask (w)
  "unsigned W-bit mask 2^W - 1"
  (1- (ash 1 w)))

(defun affine-mod (x w)
  "reduce integer X modulo 2^W into [0, 2^W - 1] when W is positive, else return X"
  (if w (logand x (affine-mask w)) x))

(defun affine-v2 (n)
  "2-adic valuation v_2(N): largest k >= 0 with 2^k | N, or NIL when N = 0"
  (when (and (integerp n) (/= n 0))
    (let ((v (abs n)) (k 0))
      (loop while (= (logand v 1) 0) do
        (setq v (ash v -1) k (1+ k)))
      k)))

(defun affine-ext-gcd (a b)
  "extended Euclidean algorithm on integers A, B -> (values g x y) with g >= 0 and A*x + B*y = g"
  (let ((old-r a) (r b)
        (old-s 1) (s 0)
        (old-t 0) (t0 1))
    (loop while (/= r 0) do
      (multiple-value-bind (q rem) (floor old-r r)
        (setq old-r r r rem)
        (let ((ns (- old-s (* q s)))
              (nt (- old-t (* q t0))))
          (setq old-s s s ns
                old-t t0 t0 nt))))
    (if (< old-r 0)
        (values (- old-r) (- old-s) (- old-t))
        (values old-r old-s old-t))))

(defun affine-mod-inv (a w)
  "exact multiplicative inverse of odd integer A modulo 2^W via quadratic Hensel/Newton lifting:
   x_{k+1} = x_k * (2 - A * x_k) mod 2^W. Returns NIL if A is even or W <= 0."
  (when (and (integerp a) (integerp w) (> w 0) (= (logand a 1) 1))
    (let ((mask (affine-mask w))
          (a0 (logand a (affine-mask w)))
          (x 1)
          (bits 1))
      (loop while (< bits w) do
        (setq x (logand (* x (- 2 (* a0 x))) mask)
              bits (ash bits 1)))
      x)))

(defun affine-mod-inv-m (a m)
  "exact multiplicative inverse of integer A modulo positive integer M, or NIL if gcd(A, M) /= 1"
  (when (and (integerp a) (integerp m) (> m 0))
    (if (= m 1)
        0
        (multiple-value-bind (g x y) (affine-ext-gcd (mod a m) m)
          (declare (ignore y))
          (when (= g 1) (mod x m))))))

;;; ============================================================================
;;; 2. 1D Affine transforms: f(x) = a*x + b (over Z when W = NIL, or Z/2^W Z)
;;; ============================================================================

(defstruct (aff1 (:conc-name aff1-))
  (a 1 :type integer)
  (b 0 :type integer)
  (w nil))

(defun aff1-make (a b &optional w)
  "construct a canonical 1D affine transform f(x) = A*x + B (mod 2^W when W is given)"
  (when (and w (not (and (integerp w) (> w 0))))
    (error "aff1-make: width must be NIL or positive integer, got ~S" w))
  (make-aff1 :a (affine-mod a w) :b (affine-mod b w) :w w))

(defun aff1-identity (&optional w) "identity affine transform x -> x" (aff1-make 1 0 w))
(defun aff1-const (c &optional w) "constant affine transform x -> C" (aff1-make 0 c w))

(defun aff1-eval (f x)
  "evaluate 1D affine transform F at integer X"
  (affine-mod (+ (* (aff1-a f) x) (aff1-b f)) (aff1-w f)))

(defun aff1-equal-p (f1 f2)
  "exact equality of two 1D affine transforms F1 and F2"
  (and (eql (aff1-w f1) (aff1-w f2))
       (= (aff1-a f1) (aff1-a f2))
       (= (aff1-b f1) (aff1-b f2))))

(defun aff1-join-width (w1 w2)
  (cond ((eql w1 w2) w1)
        ((null w1) w2)
        ((null w2) w1)
        (t (error "aff1: mismatched modular widths ~S and ~S" w1 w2))))

(defun aff1-compose (f g)
  "compose 1D affine transforms: (F o G)(x) = F(G(x)) = (a_f*a_g)*x + (a_f*b_g + b_f)"
  (let ((w (aff1-join-width (aff1-w f) (aff1-w g))))
    (aff1-make (* (aff1-a f) (aff1-a g))
               (+ (* (aff1-a f) (aff1-b g)) (aff1-b f))
               w)))

(defun aff1-invertible-p (f)
  "is 1D affine transform F invertible? (|a|=1 over Z; odd a over Z/2^W Z)"
  (let ((a (aff1-a f)) (w (aff1-w f)))
    (if w
        (= (logand a 1) 1)
        (or (= a 1) (= a -1)))))

(defun aff1-inverse (f)
  "exact inverse F^-1 of 1D affine transform F (such that F o F^-1 = F^-1 o F = id), or NIL"
  (let ((a (aff1-a f)) (b (aff1-b f)) (w (aff1-w f)))
    (if w
        (let ((ai (affine-mod-inv a w)))
          (when ai
            (aff1-make ai (- (* ai b)) w)))
        (when (or (= a 1) (= a -1))
          (aff1-make a (- (* a b)) nil)))))

(defun aff1-pow (f k)
  "K-th iterate F^K(x) of 1D affine transform F for non-negative integer K via O(log K) squaring"
  (unless (and (integerp k) (>= k 0))
    (error "aff1-pow: exponent must be non-negative integer, got ~S" k))
  (let ((res (aff1-identity (aff1-w f)))
        (base f)
        (e k))
    (loop while (> e 0) do
      (when (= (logand e 1) 1)
        (setq res (aff1-compose base res)))
      (setq e (ash e -1))
      (when (> e 0)
        (setq base (aff1-compose base base))))
    res))

(defun aff1-add (f g)
  "pointwise sum (F + G)(x) = (a_f + a_g)*x + (b_f + b_g)"
  (let ((w (aff1-join-width (aff1-w f) (aff1-w g))))
    (aff1-make (+ (aff1-a f) (aff1-a g)) (+ (aff1-b f) (aff1-b g)) w)))

(defun aff1-sub (f g)
  "pointwise difference (F - G)(x) = (a_f - a_g)*x + (b_f - b_g)"
  (let ((w (aff1-join-width (aff1-w f) (aff1-w g))))
    (aff1-make (- (aff1-a f) (aff1-a g)) (- (aff1-b f) (aff1-b g)) w)))

(defun aff1-scale (f s)
  "pointwise scalar multiple (S * F)(x) = (S*a)*x + (S*b)"
  (aff1-make (* s (aff1-a f)) (* s (aff1-b f)) (aff1-w f)))

(defun aff1-align (f &key var context)
  "infer exact divisibility / alignment of F(x) = a*x + b for all integers x, optionally
   incorporating known power-of-2 alignment of VAR from ALG-CONTEXT CONTEXT:
   returns (values modulus residue pow2-align)."
  (let* ((ctx (alg-ctx-coerce context))
         (v-p2 (and ctx var (cdr (assoc var (alg-ctx-var-align ctx) :test #'equal))))
         (a (if (and (integerp v-p2) (> v-p2 0))
                (ash (aff1-a f) v-p2)
                (aff1-a f)))
         (b (aff1-b f)) (w (aff1-w f))
         (m (if w (dioph-gcd a (ash 1 w)) (abs a)))
         (r (if (> m 0) (mod b m) b))
         (g-all (if w (dioph-gcd (dioph-gcd a b) (ash 1 w)) (dioph-gcd a b)))
         (p2 (cond ((= g-all 0) (or w 0))
                   (t (or (affine-v2 g-all) 0)))))
    (values m r p2)))

(defun aff1-range (f &optional x-lo x-hi &key var context)
  "propagate exact bounds [X-LO, X-HI] (or VAR's bounds from CONTEXT) through 1D affine transform F:
   returns plist (:lo LO :hi HI :wrapped WRAPPED :modulus M :residue R :pow2-align P2).
   For modular W-bit F, WRAPPED is NIL iff the unwrapped image lies inside one 2^W period."
  (let* ((ctx (alg-ctx-coerce context))
         (cb (and ctx var (assoc var (alg-ctx-var-bounds ctx) :test #'equal)))
         (lo (or x-lo (and cb (second cb))))
         (hi (or x-hi (and cb (third cb)))))
    (unless (and (integerp lo) (integerp hi))
      (error "aff1-range: missing bounds (x-lo=~S x-hi=~S var=~S)" lo hi var))
    (when (> lo hi)
      (error "aff1-range: empty interval [~S, ~S]" lo hi))
    (let* ((a (aff1-a f)) (b (aff1-b f)) (w (aff1-w f)))
      (multiple-value-bind (mod-g rem-r p2) (aff1-align f :var var :context ctx)
        (if (null w)
            (let* ((v1 (+ (* a lo) b))
                   (v2 (+ (* a hi) b)))
              (list :lo (min v1 v2) :hi (max v1 v2) :wrapped nil
                    :modulus mod-g :residue rem-r :pow2-align p2))
            (let* ((p (ash 1 w))
                   ;; choose signed representative of a to get tightest unwrapped span
                   (sa (if (>= a (ash 1 (1- w))) (- a p) a))
                   (v1 (+ (* sa lo) b))
                   (v2 (+ (* sa hi) b))
                   (ulo (min v1 v2))
                   (uhi (max v1 v2))
                   (span (- uhi ulo))
                   (qlo (dioph-floor-div ulo p))
                   (qhi (dioph-floor-div uhi p)))
              (if (= qlo qhi)
                  (list :lo (logand ulo (affine-mask w))
                        :hi (logand uhi (affine-mask w))
                        :wrapped nil
                        :modulus mod-g :residue rem-r :pow2-align p2)
                  (list :lo 0 :hi (1- p) :wrapped t
                        :split (when (< span p)
                                 (list (cons (logand ulo (affine-mask w)) (1- p))
                                       (cons 0 (logand uhi (affine-mask w)))))
                        :modulus mod-g :residue rem-r :pow2-align p2))))))))

(defun aff1-from-expr (expr var &key width)
  "lift xspe IR expression EXPR into a 1D affine form in VAR (mod 2^WIDTH if WIDTH is given),
   or return NIL if EXPR is non-affine in VAR or references other variables."
  (labels ((lift (e w)
             (cond
               ((integerp e) (aff1-const e w))
               ((equal e var) (aff1-identity w))
               ((atom e) nil)
               (t
                (case (car e)
                  (+
                   (let ((acc (aff1-const 0 w)))
                     (dolist (arg (cdr e) acc)
                       (let ((sub (lift arg w)))
                         (unless sub (return-from lift nil))
                         (setq acc (aff1-add acc sub))))))
                  (-
                   (cond ((= (length e) 2)
                          (let ((sub (lift (second e) w)))
                            (and sub (aff1-scale sub -1))))
                         ((>= (length e) 3)
                          (let ((acc (lift (second e) w)))
                            (unless acc (return-from lift nil))
                            (dolist (arg (cddr e) acc)
                              (let ((sub (lift arg w)))
                                (unless sub (return-from lift nil))
                                (setq acc (aff1-sub acc sub))))))
                         (t nil)))
                  (*
                   (let ((acc (aff1-const 1 w)))
                     (dolist (arg (cdr e) acc)
                       (let ((sub (lift arg w)))
                         (unless sub (return-from lift nil))
                         (cond ((= (aff1-a acc) 0) (setq acc (aff1-scale sub (aff1-b acc))))
                               ((= (aff1-a sub) 0) (setq acc (aff1-scale acc (aff1-b sub))))
                               (t (return-from lift nil)))))))
                  (ash
                   (when (and (= (length e) 3) (integerp (third e)) (>= (third e) 0))
                     (let ((sub (lift (second e) w)))
                       (and sub (aff1-scale sub (ash 1 (third e)))))))
                  (lognot
                   ;; ~x = -x - 1
                   (when (= (length e) 2)
                     (let ((sub (lift (second e) w)))
                       (and sub (aff1-sub (aff1-scale sub -1) (aff1-const 1 w))))))
                  (wrap
                   (when (and (= (length e) 3) (integerp (second e)) (> (second e) 0))
                     (let ((ew (second e)))
                       (cond ((null w) (lift (third e) ew))
                             ((>= ew w) (lift (third e) w))
                             (t nil)))))
                  (t nil))))))
    (lift expr width)))

(defun aff1-to-expr (f var &key (strength-reduce t))
  "lower 1D affine form F back to canonical strength-reduced xspe IR in VAR"
  (let* ((a (aff1-a f)) (b (aff1-b f)) (w (aff1-w f))
         (sa (if (and w (>= a (ash 1 (1- w)))) (- a (ash 1 w)) a))
         (sb (if (and w (>= b (ash 1 (1- w)))) (- b (ash 1 w)) b)))
    (when (= sa 0)
      (return-from aff1-to-expr (if w (affine-mod b w) b)))
    (let* ((aterm
            (cond ((= sa 1) var)
                  ((= sa -1) `(- ,var))
                  ((and strength-reduce (> sa 1) (dioph-pow2-exp sa))
                   `(ash ,var ,(dioph-pow2-exp sa)))
                  ((and strength-reduce (> sa 2) (dioph-pow2-exp (1- sa)))
                   `(+ (ash ,var ,(dioph-pow2-exp (1- sa))) ,var))
                  ((and strength-reduce (> sa 2) (dioph-pow2-exp (1+ sa)))
                   `(- (ash ,var ,(dioph-pow2-exp (1+ sa))) ,var))
                  ((and strength-reduce (< sa -1) (dioph-pow2-exp (- sa)))
                   `(- (ash ,var ,(dioph-pow2-exp (- sa)))))
                  (t `(* ,sa ,var))))
           (core
            (cond ((= sb 0) aterm)
                  ((< sb 0) `(- ,aterm ,(- sb)))
                  (t `(+ ,aterm ,sb)))))
      (if w `(wrap ,w ,core) core))))

;;; ============================================================================
;;; 3. Multi-dimensional Affine transforms: y = A*x + b (over Z or Z/2^W Z)
;;; ============================================================================

(defstruct (affn (:conc-name affn-))
  (rows 0 :type integer)
  (cols 0 :type integer)
  (mat nil)    ; list of ROWS lists, each of length COLS
  (bias nil)   ; list of length ROWS
  (w nil))

(defun affn-make (mat bias &optional w)
  "construct an M x N affine transform y = MAT*x + BIAS (mod 2^W when W is given)"
  (let* ((rows (length mat))
         (cols (if (> rows 0) (length (first mat)) 0)))
    (unless (= (length bias) rows)
      (error "affn-make: bias length ~D /= row count ~D" (length bias) rows))
    (dolist (row mat)
      (unless (= (length row) cols)
        (error "affn-make: ragged matrix row length ~D /= ~D" (length row) cols)))
    (make-affn
     :rows rows :cols cols :w w
     :mat (mapcar (lambda (row) (mapcar (lambda (c) (affine-mod c w)) row)) mat)
     :bias (mapcar (lambda (c) (affine-mod c w)) bias))))

(defun affn-identity (n &optional w)
  "N-dimensional identity affine transform I_N * x + 0"
  (affn-make
   (loop for i below n collect
         (loop for j below n collect (if (= i j) 1 0)))
   (loop repeat n collect 0)
   w))

(defun affn-eval (f vec)
  "evaluate multi-dimensional affine transform F at input coordinate list VEC"
  (unless (= (length vec) (affn-cols f))
    (error "affn-eval: input length ~D /= cols ~D" (length vec) (affn-cols f)))
  (let ((w (affn-w f)))
    (loop for row in (affn-mat f)
          for bi in (affn-bias f)
          collect (affine-mod (+ bi (loop for a in row for x in vec sum (* a x))) w))))

(defun affn-equal-p (f1 f2)
  "exact structural equality of two multi-dimensional affine transforms"
  (and (eql (affn-w f1) (affn-w f2))
       (= (affn-rows f1) (affn-rows f2))
       (= (affn-cols f1) (affn-cols f2))
       (equal (affn-mat f1) (affn-mat f2))
       (equal (affn-bias f1) (affn-bias f2))))

(defun affn-mat-mul (a b &optional w)
  "exact matrix product A * B (mod 2^W when W is given)"
  (let* ((m (length a))
         (k (if (> m 0) (length (first a)) 0))
         (n (if (> (length b) 0) (length (first b)) 0)))
    (unless (= k (length b))
      (error "affn-mat-mul: inner dimension mismatch ~D /= ~D" k (length b)))
    (loop for i below m collect
          (let ((row-a (nth i a)))
            (loop for j below n collect
                  (affine-mod (loop for t0 below k
                                    sum (* (nth t0 row-a) (nth j (nth t0 b))))
                              w))))))

(defun affn-mat-vec (a v &optional w)
  "exact matrix-vector product A * V (mod 2^W when W is given)"
  (loop for row in a
        collect (affine-mod (loop for c in row for x in v sum (* c x)) w)))

(defun affn-compose (f g)
  "compose multi-dimensional affine transforms: (F o G)(x) = (A_f * A_g)*x + (A_f * b_g + b_f)"
  (unless (= (affn-cols f) (affn-rows g))
    (error "affn-compose: dimension mismatch (~Dx~D) o (~Dx~D)"
           (affn-rows f) (affn-cols f) (affn-rows g) (affn-cols g)))
  (let* ((w (aff1-join-width (affn-w f) (affn-w g)))
         (m (affn-mat-mul (affn-mat f) (affn-mat g) w))
         (ab (affn-mat-vec (affn-mat f) (affn-bias g) w))
         (bias (mapcar (lambda (x y) (affine-mod (+ x y) w)) ab (affn-bias f))))
    (affn-make m bias w)))

(defun affn-det (mat &optional w)
  "exact integer determinant of square matrix MAT via fraction-free Bareiss elimination
   (reduced mod 2^W when W is given)"
  (let ((n (length mat)))
    (cond ((= n 0) 1)
          ((= n 1) (affine-mod (first (first mat)) w))
          ((= n 2)
           (let ((r0 (first mat)) (r1 (second mat)))
             (affine-mod (- (* (first r0) (second r1)) (* (second r0) (first r1))) w)))
          (t
           ;; Bareiss algorithm over Z (exact division at every step; flat 1D array for ctil portability)
           (let ((a (make-array (* n n) :initial-element 0))
                 (sign 1)
                 (prev-piv 1))
             (flet ((mref (i j) (aref a (+ (* i n) j)))
                    (mset (i j v) (setf (aref a (+ (* i n) j)) v)))
               (loop for i below n do
                 (loop for j below n do
                   (mset i j (nth j (nth i mat)))))
               (loop for k below n do
                 (let ((piv-row k))
                   (loop while (and (< piv-row n) (= (mref piv-row k) 0)) do
                     (incf piv-row))
                   (when (= piv-row n)
                     (return-from affn-det 0))
                   (when (/= piv-row k)
                     (setq sign (- sign))
                     (loop for j below n do
                       (let ((tmp (mref k j)))
                         (mset k j (mref piv-row j))
                         (mset piv-row j tmp))))
                   (let ((piv (mref k k)))
                     (loop for i from (1+ k) below n do
                       (loop for j from (1+ k) below n do
                         (mset i j
                               (truncate (- (* piv (mref i j))
                                            (* (mref i k) (mref k j)))
                                         prev-piv)))
                       (mset i k 0))
                     (setq prev-piv piv))))
               (affine-mod (* sign (mref (1- n) (1- n))) w)))))))

(defun affn-minor (mat skip-r skip-c)
  "submatrix of MAT with row SKIP-R and column SKIP-C removed"
  (loop for row in mat for i from 0
        unless (= i skip-r)
          collect (loop for val in row for j from 0
                        unless (= j skip-c) collect val)))

(defun affn-adjugate (mat &optional w)
  "classical adjugate matrix adj(MAT) satisfying MAT * adj(MAT) = det(MAT) * I"
  (let ((n (length mat)))
    (loop for i below n collect
          (loop for j below n collect
                (let ((cof (affn-det (affn-minor mat j i) nil)))
                  (affine-mod (if (oddp (+ i j)) (- cof) cof) w))))))

(defun affn-invertible-p (f)
  "is multi-dimensional affine transform F invertible?
   Square matrix with |det(A)| = 1 (unimodular) over Z, or odd det(A) over Z/2^W Z."
  (when (= (affn-rows f) (affn-cols f))
    (let ((d (affn-det (affn-mat f) (affn-w f))))
      (if (affn-w f)
          (= (logand d 1) 1)
          (or (= d 1) (= d -1))))))

(defun affn-inverse (f)
  "exact inverse F^-1 of invertible square affine transform F (unimodular over Z or
   odd-determinant over Z/2^W Z), or NIL if non-invertible"
  (when (= (affn-rows f) (affn-cols f))
    (let* ((w (affn-w f))
           (mat (affn-mat f))
           (d (affn-det mat w))
           (d-inv (cond (w (affine-mod-inv d w))
                        ((or (= d 1) (= d -1)) d)
                        (t nil))))
      (when d-inv
        (let* ((adj (affn-adjugate mat w))
               (inv-mat (mapcar (lambda (row)
                                  (mapcar (lambda (c) (affine-mod (* c d-inv) w)) row))
                                adj))
               (inv-bias (mapcar (lambda (x) (affine-mod (- x) w))
                                 (affn-mat-vec inv-mat (affn-bias f) w))))
          (affn-make inv-mat inv-bias w))))))

;;; ============================================================================
;;; 4. Stride/offset canonicalisation, bounds propagation & loop affine fusion
;;; ============================================================================

(defun affn-stride-canon (terms const &key width)
  "canonicalise a strided multi-variable affine address CONST + sum (VAR . STRIDE):
   merges duplicate variables, drops zero-stride terms, sorts descending by |STRIDE| then var name,
   factors stride GCD G, and infers exact alignment/divisibility.
   Returns plist (:terms CANON-TERMS :const C :gcd G :factor-terms SCALED :align-mod M :align-rem R :pow2-align P2)."
  (let ((acc nil))
    (dolist (pair terms)
      (let* ((v (car pair))
             (s (affine-mod (cdr pair) width))
             (hit (assoc v acc :test #'equal)))
        (if hit
            (setf (cdr hit) (affine-mod (+ (cdr hit) s) width))
            (push (cons v s) acc))))
    ;; normalize signed stride magnitude for sorting & drop zero terms
    (let ((clean nil))
      (dolist (pair acc)
        (let ((s (affine-mod (cdr pair) width)))
          (when (/= s 0)
            (push (cons (car pair) s) clean))))
      (flet ((abs-stride (s)
               (if (and width (>= s (ash 1 (1- width))))
                   (- (ash 1 width) s)
                   (abs s))))
        (setq clean
              (sort clean
                    (lambda (p1 p2)
                      (let ((a1 (abs-stride (cdr p1))) (a2 (abs-stride (cdr p2))))
                        (cond ((/= a1 a2) (> a1 a2))
                              (t (dioph-term-< (car p1) (car p2)))))))))
      (let* ((c0 (affine-mod const width))
             (g 0))
        (dolist (pair clean)
          (setq g (dioph-gcd g (cdr pair))))
        (let* ((align-mod (if width (dioph-gcd g (ash 1 width)) g))
               (align-rem (if (> align-mod 0) (mod c0 align-mod) c0))
               (g-all (if width (dioph-gcd (dioph-gcd g c0) (ash 1 width)) (dioph-gcd g c0)))
               (p2 (if (= g-all 0) (or width 0) (or (affine-v2 g-all) 0)))
               (factored (if (> g 1)
                             (mapcar (lambda (p) (cons (car p) (truncate (cdr p) g))) clean)
                             clean)))
          (list :terms clean :const c0 :gcd g :factor-terms factored
                :align-mod align-mod :align-rem align-rem :pow2-align p2))))))

(defun affn-range (terms const &optional var-bounds &key width context)
  "propagate multi-dimensional variable bounds VAR-BOUNDS (falling back to CONTEXT's :var-bounds)
   through affine expression CONST + sum (var . stride) (mod 2^WIDTH if WIDTH or CONTEXT width given).
   Returns plist (:lo LO :hi HI :wrapped WRAPPED :pow2-align P2)."
  (let* ((ctx (alg-ctx-coerce context))
         (eff-w (or width (and ctx (alg-ctx-width ctx))))
         (eff-bounds (append var-bounds (and ctx (alg-ctx-var-bounds ctx))))
         (canon (affn-stride-canon terms const :width eff-w))
         (ulo (affine-mod const eff-w))
         (uhi (affine-mod const eff-w)))
    (dolist (pair (getf canon :terms))
      (let* ((v (car pair))
             (s (cdr pair))
             (ss (if (and eff-w (>= s (ash 1 (1- eff-w)))) (- s (ash 1 eff-w)) s))
             (b (assoc v eff-bounds :test #'equal)))
        (unless b (error "affn-range: missing bounds for variable ~S" v))
        (let ((vlo (second b)) (vhi (third b)))
          (if (>= ss 0)
              (setq ulo (+ ulo (* ss vlo)) uhi (+ uhi (* ss vhi)))
              (setq ulo (+ ulo (* ss vhi)) uhi (+ uhi (* ss vlo)))))))
    (if (null eff-w)
        (list :lo ulo :hi uhi :wrapped nil :pow2-align (getf canon :pow2-align))
        (let* ((p (ash 1 eff-w))
               (qlo (dioph-floor-div ulo p))
               (qhi (dioph-floor-div uhi p)))
          (if (= qlo qhi)
              (list :lo (logand ulo (affine-mask eff-w))
                    :hi (logand uhi (affine-mask eff-w))
                    :wrapped nil :pow2-align (getf canon :pow2-align))
              (list :lo 0 :hi (1- p) :wrapped t :pow2-align (getf canon :pow2-align)))))))

(defun affn-loop-fuse (outer-step inner-step inner-trip base &key width)
  "analyse nested affine loop address BASE + OUTER-STEP * i + INNER-STEP * j (0 <= j < INNER-TRIP):
   - detects contiguous coalescing when OUTER-STEP == INNER-STEP * INNER-TRIP (mod 2^WIDTH),
     collapsing the 2D nest into a single linear induction BASE + INNER-STEP * k;
   - computes exact pointer-increment strength reduction: inner increment INNER-STEP and
     outer wraparound delta (OUTER-STEP - INNER-STEP * INNER-TRIP) (mod 2^WIDTH)."
  (let* ((os (affine-mod outer-step width))
         (is (affine-mod inner-step width))
         (b0 (affine-mod base width))
         (span (affine-mod (* is inner-trip) width))
         (delta (affine-mod (- os span) width))
         (coalescable (= delta 0)))
    (list :coalescable coalescable
          :base b0
          :inner-step is
          :outer-step os
          :inner-trip inner-trip
          :wrap-delta delta
          :fused-aff (when coalescable (aff1-make is b0 width)))))

;;; ============================================================================
;;; 5. Live core:rules integration (:affine rewrite hook)
;;; ============================================================================

(defun affine-pow2-mask-bits (m)
  "if M = 2^k - 1 (k >= 1), return k; else NIL (avoids (1+ m) overflow at 1023-bit masks)"
  (when (and (integerp m) (> m 0)
             (= (logior m (ash m -1)) m))
    (integer-length m)))

(defun affine-try-rewrite-impl (expr &key context)
  "O(1)/bounded-cost exact affine rewrite hook (accepts optional ALG-CONTEXT CONTEXT):
   1. Modular affine composition fusion: (wrap w (+ (* a (wrap w (+ (* c x) d))) b)) -> fused;
   2. Modular offset folding: (wrap w (+ (wrap w (+ x c1)) c2)) -> (wrap w (+ x (c1+c2 mod 2^w)));
   3. Modular multiplicative fusion & inverse cancellation: (wrap w (* a (wrap w (* b x)))) -> (wrap w x) when a*b == 1;
   4. Alignment/divisibility mask elimination: (logand (+ (* a x) b) (2^k-1)) -> (logand b (2^k-1)) when 2^k | a,
      and contextual ABI/OS alignment (logand sp (2^k-1)) -> 0 / (logand (+ sp c) (2^k-1)) -> (logand c (2^k-1));
   5. Shift alignment mask elimination: (logand (ash x s) m) -> 0 when m < 2^s;
   6. Contextual range wrap elimination: (wrap w expr) -> expr when CONTEXT bounds prove expr in [0, 2^w - 1]."
  (let ((ctx (alg-ctx-coerce context)))
    (when (consp expr)
      (case (car expr)
        (wrap
         (when (and (= (length expr) 3) (integerp (second expr)) (<= 1 (second expr) 128))
           (let ((w (second expr))
                 (inner (third expr)))
             ;; Contextual range wrap elimination: if inner is affine in a bounded var and fits in [0, 2^w-1]
             (when (and ctx (alg-ctx-var-bounds ctx))
               (dolist (vb (alg-ctx-var-bounds ctx))
                 (let ((af (aff1-from-expr inner (first vb) :width nil)))
                   (when af
                     (let ((rg (aff1-range af (second vb) (third vb))))
                       (when (and (>= (getf rg :lo) 0) (< (getf rg :hi) (ash 1 w)))
                         (return-from affine-try-rewrite-impl inner)))))))
             (when (consp inner)
               (case (car inner)
                 ;; (wrap w (+ (wrap w ...) const)) or nested modular affine composition
                 ((+ -)
                  (when (and (= (length inner) 3)
                             (or (and (consp (second inner)) (eq (car (second inner)) 'wrap))
                                 (and (consp (third inner)) (eq (car (third inner)) 'wrap))
                                 (and (consp (second inner)) (eq (car (second inner)) '*)
                                      (or (and (consp (second (second inner))) (eq (car (second (second inner))) 'wrap))
                                          (and (consp (third (second inner))) (eq (car (third (second inner))) 'wrap))))))
                    ;; find the single candidate variable inside INNER
                    (let ((var nil) (ok t))
                      (labels ((find-var (e depth)
                                 (when (> depth 8) (setq ok nil) (return-from find-var nil))
                                 (cond ((integerp e) nil)
                                       ((symbolp e)
                                        (if (null var)
                                            (setq var e)
                                            (unless (eq var e) (setq ok nil))))
                                       ((consp e)
                                        (if (member (car e) '(+ - * ash lognot wrap))
                                            (let ((args (if (eq (car e) 'wrap) (cddr e) (cdr e))))
                                              (dolist (a args) (find-var a (1+ depth))))
                                            (setq ok nil)))
                                       (t (setq ok nil)))))
                        (find-var inner 0))
                      (when (and ok var)
                        (let ((f (aff1-from-expr expr var :width w)))
                          (when f
                            (let ((res (aff1-to-expr f var :strength-reduce nil)))
                              (unless (equal res expr) res))))))))
                 ;; (wrap w (* a (wrap w (* b x)))) -> multiplicative fusion / inverse cancellation
                 (*
                  (when (= (length inner) 3)
                    (let* ((p1 (second inner)) (p2 (third inner))
                           (c1 (cond ((integerp p1) p1) ((integerp p2) p2)))
                           (sub (cond ((integerp p1) p2) ((integerp p2) p1))))
                      (when (and c1 (consp sub) (eq (car sub) 'wrap) (= (length sub) 3)
                                 (integerp (second sub)) (>= (second sub) w)
                                 (consp (third sub)) (eq (car (third sub)) '*) (= (length (third sub)) 3))
                        (let* ((q1 (second (third sub))) (q2 (third (third sub)))
                               (c2 (cond ((integerp q1) q1) ((integerp q2) q2)))
                               (x (cond ((integerp q1) q2) ((integerp q2) q1))))
                          (when c2
                            (let ((prod (affine-mod (* c1 c2) w)))
                              (cond ((= prod 0) 0)
                                    ((= prod 1) `(wrap ,w ,x))
                                    (t `(wrap ,w (* ,prod ,x))))))))))))))))
        (logand
         (when (= (length expr) 3)
           (let* ((lhs (second expr)) (rhs (third expr))
                  (m (cond ((integerp rhs) rhs) ((integerp lhs) lhs)))
                  (e (cond ((integerp rhs) lhs) ((integerp lhs) rhs)))
                  (k (and m (>= m 0) (affine-pow2-mask-bits m))))
             (flet ((var-div-2k-p (v)
                      (and ctx k
                           (let ((va (cdr (assoc v (alg-ctx-var-align ctx) :test #'equal))))
                             (and (integerp va) (>= va k))))))
               (when (and m (>= m 0))
                 (cond
                   ;; Contextual ABI/OS variable alignment: (logand sp (2^k-1)) -> 0
                   ((and k (var-div-2k-p e)) 0)
                   ;; (logand (ash x s) m) -> 0 when s >= 0 and m < 2^s
                   ((and (consp e) (eq (car e) 'ash) (= (length e) 3)
                         (integerp (third e)) (>= (third e) 0)
                         (<= (integer-length m) (third e)))
                    0)
                   ;; (logand (+ t1 t2) (2^k - 1)) when 2^k divides t1 or t2 (explicit or contextual)
                   ((and (consp e) (eq (car e) '+) (= (length e) 3) k)
                    (let ((t1 (second e)) (t2 (third e)))
                      (flet ((div-by-2k-p (term)
                               (or (var-div-2k-p term)
                                   (and (consp term)
                                        (or (and (eq (car term) '*) (= (length term) 3)
                                                 (or (and (integerp (second term))
                                                          (= (logand (second term) m) 0))
                                                     (and (integerp (third term))
                                                          (= (logand (third term) m) 0))))
                                            (and (eq (car term) 'ash) (= (length term) 3)
                                                 (integerp (third term)) (>= (third term) k)))))))
                        (cond ((div-by-2k-p t1) (if (integerp t2) (logand t2 m) `(logand ,t2 ,m)))
                              ((div-by-2k-p t2) (if (integerp t1) (logand t1 m) `(logand ,t1 ,m)))))))))))))))))

;; Wire live into src/core/rules.lisp
(setq *affine-rewrite-fn* #'affine-try-rewrite-impl)
(register-identity-rewrite-hook :affine '(wrap logand) #'affine-try-rewrite-impl)

) ; end eval-when

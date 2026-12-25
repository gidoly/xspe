;;;; gf.lisp - general finite-field algebra over GF(2^n), GF(p^n), and GF(2) affine bit-matrices.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture-independent finite-field arithmetic, reduction, inversion, and linear algebra:
;;;;   1. Binary polynomials GF(2)[x] (arbitrary degree): carryless multiply, Euclidean divmod,
;;;;      GCD / extended GCD, bit-dilation Frobenius squaring, and Rabin irreducibility test.
;;;;   2. Arbitrary binary extension fields GF(2^n) for any degree N >= 1 and modulus P:
;;;;      multiplication, squaring, exponentiation, extended-Euclidean inverse, exact Barrett
;;;;      CLMUL reduction, exact Montgomery CLMUL reduction (Hensel polynomial inverse mod x^n),
;;;;      and constant GF-multiplier decomposition (bit-matrix & shift-XOR IR forms).
;;;;   3. GF(2) linear and affine bit-matrices (y = M*x ^ b): apply, transpose, multiply, rank,
;;;;      Gauss-Jordan inverse, binary exponentiation M^k, affine composition & inversion, and
;;;;      IR emission (covering S-box affine layers, bit-permutations, BMAT, and CRC folding).
;;;;   4. General prime-power finite fields GF(p^n) over GF(p)[x]: polynomial arithmetic,
;;;;      Euclidean divmod & extended GCD, field multiply/inverse/power, and Frobenius a^p.
;;;;   5. Static-subset runtime macros and live core:rules rewrite hook (:gf).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

;;; ============================================================================
;;; 1. Binary polynomial arithmetic over GF(2)[x]
;;; ============================================================================

(defun gf2-bitmask (n)
  "N-bit unsigned mask 2^N - 1"
  (1- (ash 1 n)))

(defun gf2-poly-deg (a)
  "degree of binary polynomial A in GF(2)[x] (-1 for the zero polynomial)"
  (1- (integer-length a)))

(defun gf2-poly-add (a b) "sum A + B in GF(2)[x]" (logxor a b))
(defun gf2-poly-sub (a b) "difference A - B in GF(2)[x]" (logxor a b))

(defun gf2-clmul (a b)
  "exact arbitrary-degree carryless multiplication of non-negative integers A and B in GF(2)[x]"
  (let ((p 0) (va a) (vb b))
    (loop while (> vb 0) do
      (when (= (logand vb 1) 1)
        (setq p (logxor p va)))
      (setq va (ash va 1)
            vb (ash vb -1)))
    p))

(defun gf2-sq-poly (a)
  "exact Frobenius squaring A(x)^2 = A(x^2) in GF(2)[x] via bit zero-dilation"
  (let ((res 0) (v a) (pos 0))
    (loop while (> v 0) do
      (when (= (logand v 1) 1)
        (setq res (logior res (ash 1 pos))))
      (setq v (ash v -1)
            pos (+ pos 2)))
    res))

(defun gf2-poly-divmod (a b)
  "polynomial Euclidean division in GF(2)[x]: returns (values q r) with A = clmul(q, B) ^ r
   and deg(r) < deg(B)"
  (when (= b 0) (error "gf2-poly-divmod: division by zero polynomial"))
  (let ((db (gf2-poly-deg b))
        (q 0)
        (r a))
    (loop for dr = (gf2-poly-deg r)
          while (>= dr db) do
            (let ((shift (- dr db)))
              (setq q (logxor q (ash 1 shift))
                    r (logxor r (ash b shift)))))
    (values q r)))

(defun gf2-poly-mod (a p)
  "polynomial remainder A mod P in GF(2)[x]"
  (multiple-value-bind (q r) (gf2-poly-divmod a p)
    (declare (ignore q))
    r))

(defun gf2-poly-gcd (a b)
  "greatest common divisor of polynomials A and B in GF(2)[x]"
  (let ((x a) (y b))
    (loop while (/= y 0) do
      (let ((r (gf2-poly-mod x y)))
        (setq x y y r)))
    x))

(defun gf2-poly-ext-gcd (a b)
  "extended Euclidean algorithm in GF(2)[x]: returns (values g u v) with
   clmul(u, A) ^ clmul(v, B) = g"
  (let ((old-r a) (r b)
        (old-s 1) (s 0)
        (old-t 0) (t0 1))
    (loop while (/= r 0) do
      (multiple-value-bind (q rem) (gf2-poly-divmod old-r r)
        (setq old-r r r rem)
        (let ((ns (logxor old-s (gf2-clmul q s)))
              (nt (logxor old-t (gf2-clmul q t0))))
          (setq old-s s s ns
                old-t t0 t0 nt))))
    (values old-r old-s old-t)))

(defun gf2-prime-factors (n)
  "sorted list of distinct prime factors of positive integer N"
  (let ((rem n) (d 2) (out nil))
    (loop while (<= (* d d) rem) do
      (when (= (mod rem d) 0)
        (push d out)
        (loop while (= (mod rem d) 0) do (setq rem (truncate rem d))))
      (incf d))
    (when (> rem 1) (push rem out))
    (nreverse out)))

(defun gf2-poly-irreducible-p (p)
  "Rabin's irreducibility test over GF(2)[x]: returns T iff polynomial P (deg >= 1) is irreducible"
  (let ((n (gf2-poly-deg p)))
    (cond ((< n 1) nil)
          ((= n 1) t)
          ((= (logand p 1) 0) nil)
          (t
           ;; Compute x^(2^k) mod p iteratively by repeated Frobenius squaring
           (let ((primes (gf2-prime-factors n))
                 (h 2)) ; x^(2^0) = x
             (loop for k from 1 to n do
               (setq h (gf2-poly-mod (gf2-sq-poly h) p))
               (dolist (q primes)
                 (when (= k (truncate n q))
                   (when (/= (gf2-poly-gcd (logxor h 2) p) 1)
                     (return-from gf2-poly-irreducible-p nil)))))
             (= h 2))))))

;;; ============================================================================
;;; 2. Binary extension fields GF(2^n): mul, sq, pow, inv, Barrett & Montgomery
;;; ============================================================================

(defun gf2n-mul (a b n poly)
  "exact field product (A * B) mod POLY in GF(2^N)"
  (let ((mask (gf2-bitmask n)))
    (gf2-poly-mod (gf2-clmul (logand a mask) (logand b mask)) poly)))

(defun gf2n-sq (a n poly)
  "exact Frobenius square A^2 mod POLY in GF(2^N)"
  (gf2-poly-mod (gf2-sq-poly (logand a (gf2-bitmask n))) poly))

(defun gf2n-pow (a e n poly)
  "exact exponentiation A^E mod POLY in GF(2^N) for non-negative integer E"
  (let ((res 1)
        (base (logand a (gf2-bitmask n)))
        (k e))
    (loop while (> k 0) do
      (when (= (logand k 1) 1)
        (setq res (gf2n-mul res base n poly)))
      (setq k (ash k -1))
      (when (> k 0)
        (setq base (gf2n-sq base n poly))))
    res))

(defun gf2n-inv (a n poly &key (zero-to-zero nil))
  "exact multiplicative inverse A^-1 mod POLY in GF(2^N) via extended Euclidean algorithm.
   Returns 0 for A=0 when ZERO-TO-ZERO is true, else NIL when A is not invertible mod POLY."
  (let ((va (logand a (gf2-bitmask n))))
    (if (= va 0)
        (if zero-to-zero 0 nil)
        (multiple-value-bind (g u v) (gf2-poly-ext-gcd va poly)
          (declare (ignore v))
          (when (= g 1)
            (gf2-poly-mod u poly))))))

(defun gf2n-div (a b n poly)
  "exact quotient A * B^-1 mod POLY in GF(2^N), or NIL if B is not invertible"
  (let ((bi (gf2n-inv b n poly)))
    (when bi (gf2n-mul a bi n poly))))

(defun gf2n-barrett-mu (n poly)
  "Barrett carryless reduction constant mu = floor(x^(2N) / POLY) in GF(2)[x] (degree N)"
  (multiple-value-bind (q r) (gf2-poly-divmod (ash 1 (* 2 n)) poly)
    (declare (ignore r))
    q))

(defun gf2n-barrett-reduce (t-val n poly &optional mu)
  "exact Barrett carryless reduction of a <2N-bit polynomial T-VAL modulo degree-N POLY:
     q = floor(clmul(floor(t / x^N), mu) / x^N)
     r = (t ^ clmul(q, POLY)) mod x^N"
  (let* ((m (or mu (gf2n-barrett-mu n poly)))
         (mask (gf2-bitmask n))
         (q (ash (gf2-clmul (ash t-val (- n)) m) (- n))))
    (logand (logxor t-val (gf2-clmul q (logand poly mask))) mask)))

(defun gf2n-mont-pinv (n poly)
  "polynomial Hensel inverse P^-1 mod x^N in GF(2)[x] (requires oddp POLY)"
  (unless (= (logand poly 1) 1)
    (error "gf2n-mont-pinv: polynomial ~X has zero constant term" poly))
  (let ((mask (gf2-bitmask n))
        (p0 (logand poly (gf2-bitmask n)))
        (x 1)
        (bits 1))
    (loop while (< bits n) do
      (setq x (logand (gf2-clmul x (logand (gf2-clmul p0 x) mask)) mask)
            bits (ash bits 1)))
    x))

(defun gf2n-mont-params (n poly)
  "compute Montgomery reduction parameters for GF(2^N) modulo POLY (with R = x^N):
   returns plist (:n N :poly POLY :pinv P^-1_mod_x^N :r-mod x^N_mod_P :r2 x^(2N)_mod_P)"
  (let ((pinv (gf2n-mont-pinv n poly))
        (rmod (gf2-poly-mod (ash 1 n) poly))
        (r2 (gf2-poly-mod (ash 1 (* 2 n)) poly)))
    (list :n n :poly poly :pinv pinv :r-mod rmod :r2 r2)))

(defun gf2n-mont-reduce (t-val n poly pinv)
  "exact Montgomery reduction t * x^(-N) mod POLY in GF(2)[x] using two carryless multiplies"
  (let* ((mask (gf2-bitmask n))
         (m (logand (gf2-clmul (logand t-val mask) pinv) mask)))
    (ash (logxor t-val (gf2-clmul m poly)) (- n))))

(defun gf2n-mont-mul (a-bar b-bar n poly pinv)
  "Montgomery field product (A-BAR * B-BAR * x^(-N)) mod POLY in GF(2^N)"
  (gf2n-mont-reduce (gf2-clmul (logand a-bar (gf2-bitmask n)) (logand b-bar (gf2-bitmask n)))
                    n poly pinv))

(defun gf2n-reduce-strategy (n poly &key context (prefer nil))
  "choose a GF(2^N) reduction strategy (:barrett-clmul, :montgomery-clmul, or :shift-xor)
   derived from structured contextual facts CONTEXT (:has-clmul, :width) and degree/polynomial."
  (let* ((ctx (alg-ctx-coerce context))
         (has-clmul (and ctx (alg-ctx-has-clmul ctx)))
         (mode (or prefer (if has-clmul :barrett-clmul :shift-xor))))
    (ecase mode
      (:barrett-clmul
       (list :strategy :barrett-clmul :n n :poly poly
             :mu (gf2n-barrett-mu n poly)))
      (:montgomery-clmul
       (list* :strategy :montgomery-clmul (gf2n-mont-params n poly)))
      (:shift-xor
       (list :strategy :shift-xor :n n :poly poly
             :poly-lo (logand poly (gf2-bitmask n)))))))

;;; ============================================================================
;;; 3. GF(2) Linear & Affine bit-matrices (y = M*x ^ b)
;;; ============================================================================
;;;
;;; An M x N matrix over GF(2) is represented as a list of M non-negative integer
;;; row bitmasks, where bit J (LSB-0) of row I is entry M[I, J].

(defun gf2-mat-make (rows cols)
  "ROWS x COLS zero matrix over GF(2)"
  (declare (ignore cols))
  (loop repeat rows collect 0))

(defun gf2-mat-identity (n)
  "N x N identity matrix over GF(2)"
  (loop for i below n collect (ash 1 i)))

(defun gf2-mat-perm (perm)
  "N x N bit-permutation matrix where output bit I takes input bit (nth I PERM)"
  (loop for src in perm collect (ash 1 src)))

(defun gf2-mat-apply (mat x)
  "apply M x N GF(2) bit-matrix MAT to bitvector X -> M-bit integer"
  (let ((out 0))
    (loop for row in mat for i from 0 do
      (when (= (logand (logcount (logand row x)) 1) 1)
        (setq out (logior out (ash 1 i)))))
    out))

(defun gf2-mat-transpose (mat cols)
  "transpose an M x COLS GF(2) matrix into a COLS x M matrix"
  (loop for j below cols collect
        (let ((r 0))
          (loop for row in mat for i from 0 do
            (when (logbitp j row)
              (setq r (logior r (ash 1 i)))))
          r)))

(defun gf2-mat-mul (a b inner-cols)
  "exact GF(2) matrix product A * B where A is M x INNER-COLS and B is INNER-COLS x N"
  (let* ((bt (gf2-mat-transpose b (if (null b) 0
                                      (max inner-cols
                                           (loop for r in b maximize (integer-length r))))))
         (ncols (length bt)))
    (declare (ignore ncols))
    (loop for ra in a collect
          (let ((out 0))
            (loop for cb in bt for j from 0 do
              (when (= (logand (logcount (logand ra cb)) 1) 1)
                (setq out (logior out (ash 1 j)))))
            out))))

(defun gf2-mat-rank (mat cols)
  "exact rank of M x COLS GF(2) matrix MAT via Gaussian elimination"
  (let* ((m (length mat))
         (rows (make-array m :initial-contents mat))
         (rank 0))
    (loop for c below cols do
      (let ((piv nil))
        (loop for r from rank below m do
          (when (logbitp c (aref rows r))
            (setq piv r)
            (return)))
        (when piv
          (let ((tmp (aref rows rank)))
            (setf (aref rows rank) (aref rows piv)
                  (aref rows piv) tmp))
          (let ((prow (aref rows rank)))
            (loop for r from (1+ rank) below m do
              (when (logbitp c (aref rows r))
                (setf (aref rows r) (logxor (aref rows r) prow)))))
          (incf rank))))
    rank))

(defun gf2-mat-inverse (mat)
  "exact Gauss-Jordan inverse of square N x N GF(2) matrix MAT, or NIL if singular"
  (let* ((n (length mat))
         (lhs (make-array n :initial-contents mat))
         (rhs (make-array n)))
    (dotimes (i n) (setf (aref rhs i) (ash 1 i)))
    (dotimes (c n)
      (let ((piv nil))
        (loop for r from c below n do
          (when (logbitp c (aref lhs r))
            (setq piv r)
            (return)))
        (unless piv (return-from gf2-mat-inverse nil))
        (when (/= piv c)
          (let ((tl (aref lhs c)) (tr (aref rhs c)))
            (setf (aref lhs c) (aref lhs piv) (aref lhs piv) tl
                  (aref rhs c) (aref rhs piv) (aref rhs piv) tr)))
        (let ((pl (aref lhs c)) (pr (aref rhs c)))
          (dotimes (r n)
            (when (and (/= r c) (logbitp c (aref lhs r)))
              (setf (aref lhs r) (logxor (aref lhs r) pl)
                    (aref rhs r) (logxor (aref rhs r) pr)))))))
    (loop for i below n collect (aref rhs i))))

(defun gf2-mat-pow (mat k)
  "K-th power MAT^K of square N x N GF(2) matrix MAT via O(log K) binary exponentiation"
  (let* ((n (length mat))
         (res (gf2-mat-identity n))
         (base mat)
         (e k))
    (loop while (> e 0) do
      (when (= (logand e 1) 1)
        (setq res (gf2-mat-mul res base n)))
      (setq e (ash e -1))
      (when (> e 0)
        (setq base (gf2-mat-mul base base n))))
    res))

(defun gf2-aff-make (mat bias)
  "construct GF(2) affine bit-transform y = MAT*x ^ BIAS"
  (cons mat (logand bias (gf2-bitmask (length mat)))))

(defun gf2-aff-mat (af) (car af))
(defun gf2-aff-bias (af) (cdr af))

(defun gf2-aff-apply (af x)
  "apply GF(2) affine transform AF to bitvector X: M*x ^ b"
  (logxor (gf2-mat-apply (car af) x) (cdr af)))

(defun gf2-aff-compose (af1 af2)
  "compose GF(2) affine transforms: (AF1 o AF2)(x) = (M1*M2)*x ^ (M1*b2 ^ b1)"
  (let* ((m1 (car af1)) (b1 (cdr af1))
         (m2 (car af2)) (b2 (cdr af2))
         (n (length m2)))
    (gf2-aff-make (gf2-mat-mul m1 m2 n)
                  (logxor (gf2-mat-apply m1 b2) b1))))

(defun gf2-aff-inverse (af)
  "exact inverse of invertible square GF(2) affine transform AF: (M^-1, M^-1 * b), or NIL"
  (let ((minv (gf2-mat-inverse (car af))))
    (when minv
      (gf2-aff-make minv (gf2-mat-apply minv (cdr af))))))

(defun gf2-aff-identity-p (af)
  "is GF(2) affine transform AF the identity map?"
  (and (= (cdr af) 0)
       (equal (car af) (gf2-mat-identity (length (car af))))))

;;; Constant GF(2^n) multiplier decomposition (matrix & IR)

(defun gf2n-const-mul-matrix (c n poly)
  "exact N x N GF(2) linear bit-matrix M_C such that (gf2-mat-apply M_C v) == (gf2n-mul C v N POLY)
   for every N-bit vector v"
  ;; Column j is gf2n-mul(c, 2^j, n, poly); transpose columns into rows
  (let ((cols (loop for j below n collect (gf2n-mul c (ash 1 j) n poly))))
    (gf2-mat-transpose cols n)))

(defun gf2-mat-to-expr (mat var &key (in-bits nil))
  "lower an M x N GF(2) linear bit-matrix MAT applied to VAR into core IR (decomposes by
   input bit columns or detects identity/zero/circulant bit-rotations)"
  (let* ((m (length mat))
         (n (or in-bits m)))
    (cond
      ((every #'zerop mat) 0)
      ((and (= m n) (equal mat (gf2-mat-identity n))) `(wrap ,n ,var))
      (t
       ;; Check if MAT is a circulant matrix (XOR of bit-rotations of VAR, e.g. AES affine layer!)
       (let ((circ-p (= m n)))
         (when circ-p
           (let ((r0 (first mat)))
             (loop for row in mat for i from 0 do
               (let ((rot (logand (logior (ash r0 i) (ash r0 (- i n))) (gf2-bitmask n))))
                 (unless (= row rot) (setq circ-p nil) (return))))))
         (if circ-p
             ;; Row 0 bit j means output bit i depends on input bit (i + j) mod n = rotr(var, j)
             (let ((r0 (first mat)) (terms nil))
               (dotimes (j n)
                 (when (logbitp j r0)
                   (push (if (= j 0) `(wrap ,n ,var) `(rotr ,n ,var ,j)) terms)))
               (setq terms (nreverse terms))
               (cond ((null terms) 0)
                     ((null (cdr terms)) (car terms))
                     (t (let ((acc (car terms)))
                          (dolist (tm (cdr terms) acc) (setq acc `(logxor ,acc ,tm)))))))
             ;; General linear map: XOR over input columns j with non-zero column mask col_j
             (let ((cols (gf2-mat-transpose mat n))
                   (terms nil))
               (loop for col in cols for j from 0 do
                 (when (/= col 0)
                   (push `(if (= (bit-at ,var ,j) 1) ,col 0) terms)))
               (setq terms (nreverse terms))
               (cond ((null terms) 0)
                     ((null (cdr terms)) (car terms))
                     (t (let ((acc (car terms)))
                          (dolist (tm (cdr terms) acc) (setq acc `(logxor ,acc ,tm)))))))))))))

(defun gf2-aff-to-expr (af var &key (in-bits nil))
  "lower GF(2) affine transform AF = (M . b) applied to VAR into core IR"
  (let ((lin (gf2-mat-to-expr (car af) var :in-bits in-bits))
        (b (cdr af)))
    (cond ((= b 0) lin)
          ((eql lin 0) b)
          (t `(logxor ,lin ,b)))))

(defun gf2n-const-mul-form (c var n poly)
  "decompose multiplication by constant C in GF(2^N) mod POLY into shift-XOR / linear IR"
  (let ((c0 (logand c (gf2-bitmask n))))
    (cond ((= c0 0) 0)
          ((= c0 1) `(wrap ,n ,var))
          ((= c0 2)
           (let ((plo (logand poly (gf2-bitmask n))))
             `(logxor (wrap ,n (ash ,var 1)) (if (= (bit-at ,var ,(1- n)) 1) ,plo 0))))
          (t
           ;; Decompose C into sum of powers of x (x^k * var mod poly) using minimal XOR chain
           ;; or bit-matrix form when denser
           (let ((terms nil)
                 (cur `(wrap ,n ,var))
                 (plo (logand poly (gf2-bitmask n))))
             (if (<= (logcount c0) 3)
                 (progn
                   (dotimes (k n)
                     (when (logbitp k c0)
                       (push cur terms))
                     (when (< k (1- n))
                       (setq cur `(logxor (wrap ,n (ash ,cur 1))
                                          (if (= (bit-at ,cur ,(1- n)) 1) ,plo 0)))))
                   (setq terms (nreverse terms))
                   (let ((acc (car terms)))
                     (dolist (tm (cdr terms) acc) (setq acc `(logxor ,acc ,tm)))))
                 (gf2-mat-to-expr (gf2n-const-mul-matrix c0 n poly) var :in-bits n)))))))

;;; ============================================================================
;;; 4. General prime-power finite fields GF(p^n) over GF(p)[x]
;;; ============================================================================
;;;
;;; Polynomials in GF(p)[x] are coefficient lists (c_0 c_1 ... c_d) with 0 <= c_i < p
;;; and leading coefficient c_d /= 0 (NIL represents the zero polynomial).

(defun gfp-mod-inv (a p)
  "multiplicative inverse of non-zero A in prime field GF(P), or NIL"
  (let ((a0 (mod a p)))
    (when (/= a0 0)
      (affine-mod-inv-m a0 p))))

(defun gfp-poly-norm (a p)
  "reduce coefficients of A mod P and trim trailing zeros"
  (let ((rev (reverse (mapcar (lambda (c) (mod c p)) a))))
    (loop while (and rev (= (car rev) 0)) do (pop rev))
    (nreverse rev)))

(defun gfp-poly-deg (a)
  "degree of normalised polynomial A in GF(p)[x] (-1 for NIL)"
  (1- (length a)))

(defun gfp-poly-add (a b p)
  "sum A + B in GF(p)[x]"
  (let ((out nil))
    (loop while (or a b) do
      (push (mod (+ (or (car a) 0) (or (car b) 0)) p) out)
      (setq a (cdr a) b (cdr b)))
    (gfp-poly-norm (nreverse out) p)))

(defun gfp-poly-neg (a p)
  "additive inverse -A in GF(p)[x]"
  (gfp-poly-norm (mapcar (lambda (c) (mod (- c) p)) a) p))

(defun gfp-poly-sub (a b p)
  "difference A - B in GF(p)[x]"
  (gfp-poly-add a (gfp-poly-neg b p) p))

(defun gfp-poly-scale (a s p)
  "scalar multiple S * A in GF(p)[x]"
  (let ((s0 (mod s p)))
    (if (= s0 0) nil (gfp-poly-norm (mapcar (lambda (c) (mod (* c s0) p)) a) p))))

(defun gfp-poly-mul (a b p)
  "polynomial product A * B in GF(p)[x]"
  (when (or (null a) (null b)) (return-from gfp-poly-mul nil))
  (let* ((la (length a)) (lb (length b))
         (arr (make-array (+ la lb -1) :initial-element 0)))
    (loop for ca in a for i from 0 do
      (when (/= ca 0)
        (loop for cb in b for j from 0 do
          (setf (aref arr (+ i j))
                (mod (+ (aref arr (+ i j)) (* ca cb)) p)))))
    (gfp-poly-norm (loop for k below (length arr) collect (aref arr k)) p)))

(defun gfp-poly-divmod (a b p)
  "Euclidean division in GF(p)[x]: returns (values q r) with A = q*B + r, deg(r) < deg(B)"
  (let ((bn (gfp-poly-norm b p)))
    (when (null bn) (error "gfp-poly-divmod: division by zero polynomial"))
    (let* ((r (gfp-poly-norm a p))
           (db (gfp-poly-deg bn))
           (lb-inv (gfp-mod-inv (nth db bn) p))
           (qlen (max 0 (1+ (- (gfp-poly-deg r) db))))
           (qarr (make-array qlen :initial-element 0)))
      (loop for dr = (gfp-poly-deg r)
            while (>= dr db) do
              (let* ((shift (- dr db))
                     (coef (mod (* (nth dr r) lb-inv) p))
                     (sub (append (loop repeat shift collect 0)
                                  (gfp-poly-scale bn coef p))))
                (setf (aref qarr shift) coef)
                (setq r (gfp-poly-sub r sub p))))
      (values (gfp-poly-norm (loop for k below qlen collect (aref qarr k)) p) r))))

(defun gfp-poly-mod (a mod-poly p)
  "polynomial remainder A mod MOD-POLY in GF(p)[x]"
  (multiple-value-bind (q r) (gfp-poly-divmod a mod-poly p)
    (declare (ignore q))
    r))

(defun gfp-poly-ext-gcd (a b p)
  "extended Euclidean algorithm in GF(p)[x]: returns (values g u v) with monic g and u*A + v*B = g"
  (let ((old-r (gfp-poly-norm a p)) (r (gfp-poly-norm b p))
        (old-s (list 1)) (s nil)
        (old-t nil) (t0 (list 1)))
    (loop while r do
      (multiple-value-bind (q rem) (gfp-poly-divmod old-r r p)
        (setq old-r r r rem)
        (let ((ns (gfp-poly-sub old-s (gfp-poly-mul q s p) p))
              (nt (gfp-poly-sub old-t (gfp-poly-mul q t0 p) p)))
          (setq old-s s s ns
                old-t t0 t0 nt))))
    (if (null old-r)
        (values nil nil nil)
        (let ((inv (gfp-mod-inv (car (last old-r)) p)))
          (values (gfp-poly-scale old-r inv p)
                  (gfp-poly-scale old-s inv p)
                  (gfp-poly-scale old-t inv p))))))

(defun gfpn-mul (a b p mod-poly)
  "field multiplication (A * B) mod MOD-POLY in GF(p^n)"
  (gfp-poly-mod (gfp-poly-mul a b p) mod-poly p))

(defun gfpn-inv (a p mod-poly)
  "multiplicative inverse A^-1 mod MOD-POLY in GF(p^n), or NIL if not invertible"
  (let ((an (gfp-poly-norm a p)))
    (when an
      (multiple-value-bind (g u v) (gfp-poly-ext-gcd an mod-poly p)
        (declare (ignore v))
        (when (equal g '(1))
          (gfp-poly-mod u mod-poly p))))))

(defun gfpn-pow (a e p mod-poly)
  "exponentiation A^E mod MOD-POLY in GF(p^n) for non-negative integer E"
  (let ((res (list 1))
        (base (gfp-poly-mod a mod-poly p))
        (k e))
    (loop while (> k 0) do
      (when (= (logand k 1) 1)
        (setq res (gfpn-mul res base p mod-poly)))
      (setq k (ash k -1))
      (when (> k 0)
        (setq base (gfpn-mul base base p mod-poly))))
    res))

(defun gfpn-frobenius (a p mod-poly)
  "Frobenius endomorphism A^P mod MOD-POLY in GF(p^n) (additive: (a+b)^p = a^p + b^p)"
  (gfpn-pow a p p mod-poly))

) ; end eval-when

;;; ============================================================================
;;; 5. Static-subset runtime macros for GF(2^n)
;;; ============================================================================

;; Single xtime step (multiply by x modulo degree-N POLY) in static subset
(defmacro gf2n-xtime (n poly x)
  (let ((v (gensym "V"))
        (plo (logand poly (1- (ash 1 n)))))
    `(let ((,v (wrap ,n ,x)))
       (logxor (wrap ,n (ash ,v 1))
               (if (= (bit-at ,v ,(1- n)) 1) ,plo 0)))))

;; Static-subset runtime GF(2^N) field multiplication
(defmacro gf2n-mul-rt (n poly a b)
  (let ((va (gensym "A")) (vb (gensym "B")) (p (gensym "P")) (k (gensym "K"))
        (plo (logand poly (1- (ash 1 n)))))
    `(let ((,va (wrap ,n ,a)) (,vb (wrap ,n ,b)) (,p 0))
       (declare (type (unsigned-byte ,n) ,va ,vb ,p))
       (dotimes (,k ,n ,p)
         (when (/= (logand ,vb 1) 0)
           (setq ,p (logxor ,p ,va)))
         (setq ,va (logxor (wrap ,n (ash ,va 1))
                           (if (= (bit-at ,va ,(1- n)) 1) ,plo 0))
               ,vb (ash ,vb -1))))))

;; Static-subset runtime Barrett carryless reduction of a 2N-bit value T-VAL mod degree-N POLY
(defmacro gf2n-barrett-reduce-rt (n poly t-val)
  (let* ((tv (gensym "T")) (q (gensym "Q"))
         (mu (gf2n-barrett-mu n poly))
         (plo (logand poly (1- (ash 1 n)))))
    `(let* ((,tv ,t-val)
            (,q (ash (clmul ,(1+ n) (ash ,tv ,(- n)) ,mu) ,(- n))))
       (wrap ,n (logxor ,tv (clmul ,n ,q ,plo))))))

;;; ============================================================================
;;; 6. Live core:rules integration (:gf rewrite hook)
;;; ============================================================================

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *gf-hook-heads* '(clmul gf2n-mul gf2n-sq gf2n-inv gf2-aff-apply))

  (defun gf-try-rewrite-impl (expr &key context)
    "O(1)/bounded-cost exact finite-field algebraic rewrite hook (accepts optional ALG-CONTEXT CONTEXT):
     1. Carryless multiply identities: clmul by 0 -> 0, by 1 -> (wrap w x), constant fold,
        and char-2 Frobenius squaring (clmul w (logxor a b) (logxor a b)) -> (logxor (clmul w a a) (clmul w b b));
     2. GF(2^n) field identities: mul by 0/1, self-mul -> sq, Frobenius sq linearity over logxor,
        and double-inverse cancellation (using CONTEXT :gf-deg/:gf-poly when implicit);
     3. GF(2) affine composition & identity elimination."
    (let ((ctx (alg-ctx-coerce context)))
      (when (consp expr)
        (case (car expr)
          (clmul
           (when (and (= (length expr) 4) (integerp (second expr)) (> (second expr) 0))
             (let ((w (second expr)) (a (third expr)) (b (fourth expr)))
               (cond
                 ((or (eql a 0) (eql b 0)) 0)
                 ((eql a 1) `(wrap ,w ,b))
                 ((eql b 1) `(wrap ,w ,a))
                 ((and (integerp a) (integerp b))
                  (gf2-clmul (logand a (gf2-bitmask w)) (logand b (gf2-bitmask w))))
                 ;; Frobenius in GF(2)[x]: (a ^ b)^2 == a^2 ^ b^2
                 ((and (equal a b) (consp a) (eq (car a) 'logxor) (= (length a) 3))
                  `(logxor (clmul ,w ,(second a) ,(second a))
                           (clmul ,w ,(third a) ,(third a))))))))
          (gf2n-mul
           (let ((a (second expr)) (b (third expr))
                 (n (or (fourth expr) (and ctx (alg-ctx-gf-deg ctx))))
                 (poly (or (fifth expr) (and ctx (alg-ctx-gf-poly ctx)))))
             (when (and (member (length expr) '(3 5)) n poly)
               (cond
                 ((or (eql a 0) (eql b 0)) 0)
                 ((and (integerp n) (eql a 1)) `(wrap ,n ,b))
                 ((and (integerp n) (eql b 1)) `(wrap ,n ,a))
                 ((and (integerp a) (integerp b) (integerp n) (integerp poly))
                  (gf2n-mul a b n poly))
                 ((equal a b) `(gf2n-sq ,a ,n ,poly))))))
          (gf2n-sq
           (let ((a (second expr))
                 (n (or (third expr) (and ctx (alg-ctx-gf-deg ctx))))
                 (poly (or (fourth expr) (and ctx (alg-ctx-gf-poly ctx)))))
             (when (and (member (length expr) '(2 4)) n poly)
               (cond
                 ((eql a 0) 0)
                 ((eql a 1) 1)
                 ((and (integerp a) (integerp n) (integerp poly))
                  (gf2n-sq a n poly))
                 ;; Frobenius linearity in characteristic 2: (a ^ b)^2 = a^2 ^ b^2
                 ((and (consp a) (eq (car a) 'logxor) (= (length a) 3))
                  `(logxor (gf2n-sq ,(second a) ,n ,poly)
                           (gf2n-sq ,(third a) ,n ,poly)))))))
          (gf2n-inv
           (when (and (>= (length expr) 4) (consp (second expr)) (eq (car (second expr)) 'gf2n-inv)
                      (eql (third expr) (third (second expr)))
                      (eql (fourth expr) (fourth (second expr))))
             `(wrap ,(third expr) ,(second (second expr)))))
          (gf2-aff-apply
           (when (= (length expr) 3)
             (let ((af1 (second expr)) (arg (third expr)))
               (cond
                 ((and (consp af1) (eq (car af1) 'quote) (consp (second af1))
                       (gf2-aff-identity-p (second af1)))
                  arg)
                 ((and (consp af1) (eq (car af1) 'quote) (consp (second af1))
                       (consp arg) (eq (car arg) 'gf2-aff-apply) (= (length arg) 3)
                       (consp (second arg)) (eq (car (second arg)) 'quote) (consp (second (second arg))))
                  (let ((comp (gf2-aff-compose (second af1) (second (second arg)))))
                    (if (gf2-aff-identity-p comp)
                        (third arg)
                        `(gf2-aff-apply ',comp ,(third arg)))))))))))))

  ;; Wire live into src/core/rules.lisp
  (setq *gf-rewrite-fn* #'gf-try-rewrite-impl)
  (register-identity-rewrite-hook :gf *gf-hook-heads* #'gf-try-rewrite-impl)

) ; end eval-when

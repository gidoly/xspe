;;;; dioph.lisp - arch-neutral algebraic solver: polynomial normal forms (Z, Z/2^w Z, GF(2)),
;;;;              Diophantine integer interpolation synthesis (BCn/ASTC/fixed-point/audio), and
;;;;              IEEE 754 float bit-hack equivalences.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Three complementary equivalence engines over core's normalized vocabulary, with zero
;;;; architecture or host dependencies:
;;;;
;;;;   1. Multivariate polynomials over Z (:int), modular bitvectors Z/2^w Z ((:mod w)),
;;;;      carry-less GF(2)[x] (:gf2, logxor/clmul), and Boolean Algebraic Normal Form
;;;;      GF(2)[x]/(x^2 - x) (:gf2-bool, logxor/logand/logior/lognot):
;;;;      - Canonical sorted monomial normal form, term collection, inverse cancellation,
;;;;        Horner factoring, and power-of-2 strength reduction;
;;;;      - Exact equivalence proving (DIOPH-POLY-EQUIV-P), including multivariate Newton-box
;;;;        forward-difference zero-testing over Z/2^w Z (exact decision procedure for
;;;;        vanishing bitvector polynomials such as 2^(w-1)*x*(x-1) == 0 mod 2^w).
;;;;
;;;;   2. Diophantine integer representations for rational / weighted linear combinations
;;;;      floor((w0*x + w1*y + bias) / d) and floor((a*x + b) / d):
;;;;      - Exact minimal-shift multiplier+bias synthesis (DIOPH-SYNTH-DIV, DIOPH-SYNTH-AFFINE,
;;;;        DIOPH-SYNTH-INTERP) and exact (2^k - 1) recursive shift-add synthesis
;;;;        (DIOPH-SYNTH-MERSENNE-DIV), verified across the entire bounded domain;
;;;;      - Domain-exact IR equivalence checker (DIOPH-DOMAIN-EQUIV-P) and built-in catalog
;;;;        for BC1 (1/3, 2/3), BC3/BC4 (1/7..6/7, 1/5..4/5), ASTC (1/64, 3/64, unorm16->8),
;;;;        exact x/255, overflow-free floor/ceil averages, RGB5/6->8, and Q15 audio scaling.
;;;;
;;;;   3. Domain-tagged IEEE 754 float bit-hack equivalences (:f32 and :f64):
;;;;      - Sign/magnitude identities (fneg, fabs, fcopysign, sign-of-product), exact zero/sign
;;;;        comparisons as single integer bit-checks (valid even across -0.0, Inf, and NaN
;;;;        under :exact, plus tighter :no-nan forms);
;;;;      - Biased exponent/mantissa extraction and power-of-2 ldexp/scalbn via biased-exponent
;;;;        integer addition;
;;;;      - Magic-constant (1.5*2^p and 1.0*2^p) float<->int rounding and range-clamped UNORM
;;;;        conversion equivalences, plus sign-magnitude<->two's-complement total-order keys;
;;;;      - Rules-compatible rewrite and cover hooks (*FLOAT-BITHACK-IDENTITIES*,
;;;;        FLOAT-BITHACK-REWRITE, FLOAT-BITHACK-SIMPLIFY, FLOAT-BITHACK-COVER-REWRITES).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

;;; ============================================================================
;;; 1. Exact integer & bitvector arithmetic helpers
;;; ============================================================================

(defun dioph-mask (w)
  "unsigned bitmask of W ones: 2^W - 1"
  (1- (ash 1 w)))

(defun dioph-mod-2w (n w)
  "N reduced modulo 2^W into [0, 2^W - 1]"
  (logand n (dioph-mask w)))

(defun dioph-sext (w n)
  "N sign-extended from W bits into a signed Lisp integer"
  (let ((v (dioph-mod-2w n w))
        (sign (ash 1 (1- w))))
    (if (>= v sign) (- v (ash 1 w)) v)))

(defun dioph-pow2-exp (n)
  "if integer N = 2^k (N > 0), return k; else nil"
  (when (and (integerp n) (> n 0) (= (logand n (1- n)) 0))
    (loop for k from 0
          for v = n then (ash v -1)
          when (= v 1) return k)))

(defun dioph-floor-div (a d)
  "exact floor(A / D) for integer A and positive integer D"
  (multiple-value-bind (q r) (truncate a d)
    (if (and (< r 0) (< a 0)) (1- q) q)))

(defun dioph-ceil-div (a d)
  "exact ceil(A / D) for integer A and positive integer D"
  (multiple-value-bind (q r) (truncate a d)
    (if (> r 0) (1+ q) q)))

;;; ============================================================================
;;; 2. Multivariate polynomials over Z, Z/2^w Z, GF(2), and GF(2)-Boolean (ANF)
;;; ============================================================================
;;;
;;; Representation:
;;;   ring     ::= :int | (:mod w) | :gf2 | :gf2-bool
;;;   monomial ::= sorted list of (var . exp) with exp >= 1 (nil = constant 1)
;;;   poly     ::= sorted list of (monomial . coeff) with non-zero reduced coeff

(defun dioph-ring-spec (ring width)
  "normalize (RING, WIDTH) into :int, (:mod w), :gf2, or :gf2-bool"
  (cond ((and (integerp ring) (> ring 0)) (list :mod ring))
        ((and (consp ring) (eq (car ring) :mod)) ring)
        ((and width (integerp width) (> width 0) (eq ring :int)) (list :mod width))
        ((member ring '(:int :gf2 :gf2-bool)) ring)
        (t (error "dioph: unsupported ring ~S (width ~S)" ring width))))

(defun dioph-ring-width (rspec)
  "bitwidth W when RSPEC is (:mod W), else nil"
  (and (consp rspec) (eq (car rspec) :mod) (second rspec)))

(defun dioph-coeff-norm (c rspec)
  "reduce integer coefficient C into ring RSPEC"
  (cond ((eq rspec :int) c)
        ((member rspec '(:gf2 :gf2-bool)) (logand c 1))
        ((and (consp rspec) (eq (car rspec) :mod)) (dioph-mod-2w c (second rspec)))
        (t (error "dioph: bad ring ~S" rspec))))

(defun dioph-term-tag (x)
  "type precedence rank for total ordering of polynomial indeterminates"
  (cond ((null x) 0)
        ((integerp x) 1)
        ((symbolp x) 2)
        ((consp x) 3)
        (t 4)))

(defun dioph-term-< (a b)
  "deterministic strict total order on Lisp terms used as polynomial indeterminates"
  (cond ((equal a b) nil)
        (t (let ((ta (dioph-term-tag a)) (tb (dioph-term-tag b)))
             (cond ((/= ta tb) (< ta tb))
                   ((integerp a) (< a b))
                   ((symbolp a)
                    (let ((na (symbol-name a)) (nb (symbol-name b)))
                      (cond ((string< na nb) t)
                            ((string< nb na) nil)
                            (t (let ((pa (symbol-package a)) (pb (symbol-package b)))
                                 (string< (if pa (package-name pa) "")
                                          (if pb (package-name pb) "")))))))
                   ((consp a)
                    (cond ((dioph-term-< (car a) (car b)) t)
                          ((dioph-term-< (car b) (car a)) nil)
                          (t (dioph-term-< (cdr a) (cdr b)))))
                   (t (string< (format nil "~S" a) (format nil "~S" b))))))))

(defun dioph-mono-deg (m)
  "total degree of monomial M"
  (loop for pair in m sum (cdr pair)))

(defun dioph-mono-< (m1 m2)
  "graded lexicographic strict order on canonical monomials (constant NIL is smallest)"
  (let ((d1 (dioph-mono-deg m1)) (d2 (dioph-mono-deg m2)))
    (cond ((/= d1 d2) (< d1 d2))
          (t (loop for p1 in m1 for p2 in m2 do
                     (cond ((dioph-term-< (car p1) (car p2)) (return t))
                           ((dioph-term-< (car p2) (car p1)) (return nil))
                           ((/= (cdr p1) (cdr p2)) (return (< (cdr p1) (cdr p2)))))
                   finally (return (< (length m1) (length m2))))))))

(defun dioph-mono-mul (m1 m2 bool-p)
  "multiply two sorted canonical monomials; clamp exponents to 1 when BOOL-P (:gf2-bool)"
  (let ((out nil))
    (loop while (and m1 m2) do
      (let ((p1 (car m1)) (p2 (car m2)))
        (cond ((equal (car p1) (car p2))
               (push (cons (car p1) (if bool-p 1 (+ (cdr p1) (cdr p2)))) out)
               (setq m1 (cdr m1) m2 (cdr m2)))
              ((dioph-term-< (car p1) (car p2))
               (push p1 out)
               (setq m1 (cdr m1)))
              (t
               (push p2 out)
               (setq m2 (cdr m2))))))
    (loop while m1 do (push (car m1) out) (setq m1 (cdr m1)))
    (loop while m2 do (push (car m2) out) (setq m2 (cdr m2)))
    (nreverse out)))

(defun dioph-poly-zero () "the additive identity polynomial 0" nil)
(defun dioph-poly-zero-p (p) "is canonical polynomial P identically 0?" (null p))

(defun dioph-poly-const (c &key (ring :int) width)
  "constant polynomial C in RING"
  (let* ((rspec (dioph-ring-spec ring width))
         (v (dioph-coeff-norm c rspec)))
    (if (= v 0) nil (list (cons nil v)))))

(defun dioph-poly-var (v &key (ring :int) width)
  "indeterminate polynomial V (with coefficient 1) in RING"
  (declare (ignore ring width))
  (list (cons (list (cons v 1)) 1)))

(defun dioph-poly-const-p (p)
  "if canonical polynomial P is a constant, return its integer value; else nil"
  (cond ((null p) 0)
        ((and (null (cdr p)) (null (caar p))) (cdar p))
        (t nil)))

(defun dioph-poly-add (p1 p2 &key (ring :int) width)
  "sum of two canonical polynomials P1 and P2 in RING"
  (let ((rspec (dioph-ring-spec ring width))
        (out nil))
    (loop while (and p1 p2) do
      (let ((t1 (car p1)) (t2 (car p2)))
        (cond ((equal (car t1) (car t2))
               (let ((c (dioph-coeff-norm (+ (cdr t1) (cdr t2)) rspec)))
                 (when (/= c 0) (push (cons (car t1) c) out)))
               (setq p1 (cdr p1) p2 (cdr p2)))
              ((dioph-mono-< (car t1) (car t2))
               (push t1 out)
               (setq p1 (cdr p1)))
              (t
               (push t2 out)
               (setq p2 (cdr p2))))))
    (loop while p1 do (push (car p1) out) (setq p1 (cdr p1)))
    (loop while p2 do (push (car p2) out) (setq p2 (cdr p2)))
    (nreverse out)))

(defun dioph-poly-scale (p k &key (ring :int) width)
  "multiply canonical polynomial P by integer scalar K in RING"
  (let* ((rspec (dioph-ring-spec ring width))
         (kn (dioph-coeff-norm k rspec)))
    (if (= kn 0)
        nil
        (let ((out nil))
          (dolist (term p (nreverse out))
            (let ((c (dioph-coeff-norm (* (cdr term) kn) rspec)))
              (when (/= c 0) (push (cons (car term) c) out))))))))

(defun dioph-poly-neg (p &key (ring :int) width)
  "additive inverse -P in RING (identity in GF(2))"
  (dioph-poly-scale p -1 :ring ring :width width))

(defun dioph-poly-sub (p1 p2 &key (ring :int) width)
  "difference P1 - P2 in RING (same as XOR in GF(2))"
  (dioph-poly-add p1 (dioph-poly-neg p2 :ring ring :width width) :ring ring :width width))

(defun dioph-poly-mul (p1 p2 &key (ring :int) width)
  "product of two canonical polynomials P1 and P2 in RING"
  (let* ((rspec (dioph-ring-spec ring width))
         (bool-p (eq rspec :gf2-bool))
         (acc nil))
    (when (or (null p1) (null p2))
      (return-from dioph-poly-mul nil))
    (dolist (t1 p1 acc)
      (let ((partial nil))
        (dolist (t2 p2)
          (let ((c (dioph-coeff-norm (* (cdr t1) (cdr t2)) rspec)))
            (when (/= c 0)
              (push (cons (dioph-mono-mul (car t1) (car t2) bool-p) c) partial))))
        ;; sort partial terms and merge duplicate monomials (possible when bool-p clamps exponents)
        (let ((sorted (sort partial #'dioph-mono-< :key #'car))
              (clean nil))
          (dolist (pt sorted)
            (if (and clean (equal (caar clean) (car pt)))
                (let ((nc (dioph-coeff-norm (+ (cdar clean) (cdr pt)) rspec)))
                  (if (= nc 0)
                      (pop clean)
                      (setf (cdar clean) nc)))
                (push pt clean)))
          (setq acc (dioph-poly-add acc (nreverse clean) :ring rspec)))))))

(defun dioph-poly-pow (p e &key (ring :int) width)
  "raise canonical polynomial P to non-negative integer power E in RING"
  (let ((rspec (dioph-ring-spec ring width)))
    (cond ((= e 0) (dioph-poly-const 1 :ring rspec))
          ((and (eq rspec :gf2-bool) (> e 1))
           ;; in GF(2)-bool, (p)^2 == p for all polynomials p (Frobenius + x^2 = x)
           p)
          (t (let ((res (dioph-poly-const 1 :ring rspec))
                   (base p)
                   (k e))
               (loop while (> k 0) do
                 (when (= (logand k 1) 1)
                   (setq res (dioph-poly-mul res base :ring rspec)))
                 (setq k (ash k -1))
                 (when (> k 0)
                   (setq base (dioph-poly-mul base base :ring rspec))))
               res)))))

(defun dioph-poly-eval (p env &key (ring :int) width)
  "evaluate canonical polynomial P at alist ENV ((var . val) ...) in RING"
  (let ((rspec (dioph-ring-spec ring width))
        (sum 0))
    (dolist (term p (dioph-coeff-norm sum rspec))
      (let ((prod (cdr term)))
        (dolist (vp (car term))
          (let ((entry (assoc (car vp) env :test #'equal)))
            (unless entry (error "dioph-poly-eval: unbound variable ~S" (car vp)))
            (let ((v (cdr entry)))
              (dotimes (i (cdr vp))
                (setq prod (dioph-coeff-norm (* prod v) rspec))))))
        (setq sum (dioph-coeff-norm (+ sum prod) rspec))))))

(defun dioph-poly-vars (p)
  "sorted list of distinct variables appearing in canonical polynomial P"
  (let ((vs nil))
    (dolist (term p)
      (dolist (vp (car term))
        (unless (member (car vp) vs :test #'equal)
          (push (car vp) vs))))
    (sort vs #'dioph-term-<)))

(defun dioph-poly-var-degrees (p)
  "alist ((var . max-deg) ...) for every variable appearing in P"
  (let ((degs nil))
    (dolist (term p)
      (dolist (vp (car term))
        (let ((e (assoc (car vp) degs :test #'equal)))
          (if e
              (when (> (cdr vp) (cdr e)) (setf (cdr e) (cdr vp)))
              (push (cons (car vp) (cdr vp)) degs)))))
    (sort degs #'dioph-term-< :key #'car)))

(defun dioph-poly-from-expr (expr &key (ring :int) width)
  "lift an xspe IR expression EXPR into canonical polynomial normal form over RING.
   Non-polynomial sub-expressions are preserved as opaque atomic indeterminates."
  (let* ((expr (desugar-1-step expr))
         (rspec (dioph-ring-spec ring width))
         (w (dioph-ring-width rspec)))
    (labels ((lift (e)
               (cond
                 ((integerp e) (dioph-poly-const e :ring rspec))
                 ((symbolp e) (dioph-poly-var e :ring rspec))
                 ((atom e) (dioph-poly-var e :ring rspec))
                 ;; Boolean Algebraic Normal Form: GF(2)[x]/(x^2 - x)
                 ((eq rspec :gf2-bool)
                  (case (car e)
                    (logxor
                     (let ((acc (dioph-poly-zero)))
                       (dolist (a (cdr e) acc)
                         (setq acc (dioph-poly-add acc (lift a) :ring :gf2-bool)))))
                    (logand
                     (let ((acc (dioph-poly-const 1 :ring :gf2-bool)))
                       (dolist (a (cdr e) acc)
                         (setq acc (dioph-poly-mul acc (lift a) :ring :gf2-bool)))))
                    (logior
                     ;; a | b == a ^ b ^ (a & b)
                     (let ((acc (dioph-poly-zero)))
                       (dolist (a (cdr e) acc)
                         (let ((pa (lift a)))
                           (setq acc (dioph-poly-add (dioph-poly-add acc pa :ring :gf2-bool)
                                               (dioph-poly-mul acc pa :ring :gf2-bool)
                                               :ring :gf2-bool))))))
                    (lognot
                     (dioph-poly-add (dioph-poly-const 1 :ring :gf2-bool) (lift (second e)) :ring :gf2-bool))
                    (wrap
                     (if (eql (second e) 1) (lift (third e)) (dioph-poly-var e :ring :gf2-bool)))
                    (t (dioph-poly-var e :ring :gf2-bool))))
                 ;; Carry-less GF(2)[x] algebra: logxor = +, clmul/* = *
                 ((eq rspec :gf2)
                  (case (car e)
                    ((logxor + -)
                     (let ((acc (dioph-poly-zero)))
                       (dolist (a (cdr e) acc)
                         (setq acc (dioph-poly-add acc (lift a) :ring :gf2)))))
                    ((clmul *)
                     (let ((acc (dioph-poly-const 1 :ring :gf2)))
                       (dolist (a (cdr e) acc)
                         (setq acc (dioph-poly-mul acc (lift a) :ring :gf2)))))
                    (t (dioph-poly-var e :ring :gf2))))
                 ;; Integer Z and modular bitvector Z/2^w Z
                 (t
                  (case (car e)
                    (+
                     (let ((acc (dioph-poly-zero)))
                       (dolist (a (cdr e) acc)
                         (setq acc (dioph-poly-add acc (lift a) :ring rspec)))))
                    (-
                     (cond ((null (cddr e))
                            (dioph-poly-neg (lift (second e)) :ring rspec))
                           (t (let ((acc (lift (second e))))
                                (dolist (a (cddr e) acc)
                                  (setq acc (dioph-poly-sub acc (lift a) :ring rspec)))))))
                    (*
                     (let ((acc (dioph-poly-const 1 :ring rspec)))
                       (dolist (a (cdr e) acc)
                         (setq acc (dioph-poly-mul acc (lift a) :ring rspec)))))
                    (ash
                     (if (and (= (length e) 3) (integerp (third e)) (>= (third e) 0))
                         (dioph-poly-scale (lift (second e)) (ash 1 (third e)) :ring rspec)
                         (dioph-poly-var e :ring rspec)))
                    (wrap
                     (if (and w (= (length e) 3) (integerp (second e)) (>= (second e) w))
                         (lift (third e))
                         (dioph-poly-var e :ring rspec)))
                    (logand
                     (cond ((and w (= (length e) 3) (integerp (third e)) (= (third e) (dioph-mask w)))
                            (lift (second e)))
                           ((and w (= (length e) 3) (integerp (second e)) (= (second e) (dioph-mask w)))
                            (lift (third e)))
                           (t (dioph-poly-var e :ring rspec))))
                    (lognot
                     ;; ~x == -x - 1 in Z and Z/2^w Z
                     (if (= (length e) 2)
                         (dioph-poly-sub (dioph-poly-neg (lift (second e)) :ring rspec)
                                   (dioph-poly-const 1 :ring rspec) :ring rspec)
                         (dioph-poly-var e :ring rspec)))
                    (t (dioph-poly-var e :ring rspec)))))))
      (lift expr))))

(defun dioph-emit-scale (c expr rspec strength-reduce)
  "emit C * EXPR in ring RSPEC with optional power-of-2 strength reduction"
  (let* ((w (dioph-ring-width rspec))
         (sc (if (and w (>= c (ash 1 (1- w)))) (- c (ash 1 w)) c)))
    (cond
      ((= sc 1) expr)
      ((= sc -1) `(- ,expr))
      ((and strength-reduce (> sc 1) (dioph-pow2-exp sc))
       `(ash ,expr ,(dioph-pow2-exp sc)))
      ((and strength-reduce (> sc 2) (dioph-pow2-exp (1- sc)))
       `(+ (ash ,expr ,(dioph-pow2-exp (1- sc))) ,expr))
      ((and strength-reduce (> sc 2) (dioph-pow2-exp (1+ sc)))
       `(- (ash ,expr ,(dioph-pow2-exp (1+ sc))) ,expr))
      ((and strength-reduce (< sc -1) (dioph-pow2-exp (- sc)))
       `(- (ash ,expr ,(dioph-pow2-exp (- sc)))))
      (t `(* ,sc ,expr)))))

(defun dioph-emit-mono (m rspec)
  "emit canonical monomial M as an xspe IR product expression"
  (let ((mul-op (case rspec
                  (:gf2-bool 'logand)
                  (:gf2 'clmul)
                  (t '*)))
        (factors nil))
    (dolist (vp m)
      (dotimes (i (cdr vp))
        (push (car vp) factors)))
    (setq factors (nreverse factors))
    (cond ((null factors) 1)
          ((null (cdr factors)) (car factors))
          (t (let ((acc (car factors)))
               (dolist (f (cdr factors) acc)
                 (setq acc `(,mul-op ,acc ,f))))))))

(defun dioph-emit-horner-univar (p var rspec strength-reduce)
  "emit univariate polynomial P in VAR using nested Horner form"
  (let* ((deg (loop for term in p maximize (if (car term) (cdar (car term)) 0)))
         (coeffs (make-array (1+ deg) :initial-element 0)))
    (dolist (term p)
      (let ((k (if (car term) (cdar (car term)) 0)))
        (setf (aref coeffs k) (cdr term))))
    (let* ((add-op (if (member rspec '(:gf2 :gf2-bool)) 'logxor '+))
           (mul-op (case rspec
                     (:gf2-bool 'logand)
                     (:gf2 'clmul)
                     (t '*)))
           (c-hi (aref coeffs deg))
           (acc (if (= c-hi 1) var (dioph-emit-scale c-hi var rspec strength-reduce))))
      (loop for k from (1- deg) downto 0 do
        (let ((ck (aref coeffs k)))
          (when (/= ck 0)
            (let* ((w (dioph-ring-width rspec))
                   (sck (if (and w (>= ck (ash 1 (1- w)))) (- ck (ash 1 w)) ck)))
              (setq acc (if (and (eq add-op '+) (< sck 0))
                            `(- ,acc ,(- sck))
                            `(,add-op ,acc ,sck)))))
          (when (> k 0)
            (setq acc `(,mul-op ,acc ,var)))))
      acc)))

(defun dioph-poly-to-expr (p &key (ring :int) width (horner t) (strength-reduce t))
  "lower canonical polynomial P back to clean xspe IR in RING"
  (let* ((rspec (dioph-ring-spec ring width))
         (w (dioph-ring-width rspec)))
    (when (null p)
      (return-from dioph-poly-to-expr 0))
    (let ((cv (dioph-poly-const-p p)))
      (when cv
        (return-from dioph-poly-to-expr cv)))
    (let* ((vs (dioph-poly-vars p))
           (core
            (if (and horner (= (length vs) 1)
                     (> (loop for term in p maximize (dioph-mono-deg (car term))) 1))
                (dioph-emit-horner-univar p (car vs) rspec strength-reduce)
                (let ((add-op (if (member rspec '(:gf2 :gf2-bool)) 'logxor '+))
                      (parts nil))
                  (dolist (term p)
                    (let ((m (car term)) (c (cdr term)))
                      (push (if (null m)
                                (if (and w (>= c (ash 1 (1- w)))) (- c (ash 1 w)) c)
                                (dioph-emit-scale c (dioph-emit-mono m rspec) rspec strength-reduce))
                            parts)))
                  (setq parts (nreverse parts))
                  (let ((acc (car parts)))
                    (dolist (pt (cdr parts) acc)
                      (cond ((and (eq add-op '+) (integerp pt) (< pt 0))
                             (setq acc `(- ,acc ,(- pt))))
                            ((and (eq add-op '+) (consp pt) (eq (car pt) '-) (= (length pt) 2))
                             (setq acc `(- ,acc ,(second pt))))
                            (t (setq acc `(,add-op ,acc ,pt))))))))))
      (if w `(wrap ,w ,core) core))))

(defun dioph-poly-simplify (expr &key (ring :int) width (horner t) (strength-reduce t))
  "simplify xspe IR expression EXPR via canonical polynomial normal form over RING"
  (let ((rspec (dioph-ring-spec ring width)))
    (dioph-poly-to-expr (dioph-poly-from-expr expr :ring rspec)
                  :ring rspec :horner horner :strength-reduce strength-reduce)))

(defun dioph-poly-mod2w-vanishes-p (p w &key (max-points 4096))
  "exact multivariate Newton-box decision procedure: returns T iff polynomial P vanishes
   identically modulo 2^W for ALL integer inputs (x_1, ..., x_m) in (Z/2^w Z)^m.
   Proof: every polynomial of multidegree <= (d_1, ..., d_m) has a unique integer-basis
   Newton expansion sum c_k * prod C(x_i, k_i) where c_k = Delta^k p(0) is a Z-linear
   combination of p on [0..d_1] x ... x [0..d_m]. Thus p == 0 (mod 2^w) on all of Z^m
   iff p == 0 (mod 2^w) on that finite box."
  (when (null p) (return-from dioph-poly-mod2w-vanishes-p t))
  (let* ((degs (dioph-poly-var-degrees p))
         (box-size 1))
    (dolist (vd degs)
      (setq box-size (* box-size (1+ (cdr vd)))))
    (when (> box-size max-points)
      (return-from dioph-poly-mod2w-vanishes-p nil))
    (labels ((walk (rem env)
               (if (null rem)
                   (= (dioph-poly-eval p env :ring (list :mod w)) 0)
                   (let ((v (caar rem)) (d (cdar rem)))
                     (loop for j from 0 to d
                           always (walk (cdr rem) (acons v j env)))))))
      (walk degs nil))))

(defun dioph-poly-equiv-p (expr1 expr2 &key (ring :int) width)
  "return T iff EXPR1 and EXPR2 are algebraically identical over RING (:int, (:mod w),
   :gf2, or :gf2-bool). Over (:mod w), also proves vanishing-polynomial equivalences
   (e.g. 2^(w-1) * x * (x - 1) == 0 mod 2^w) via the multivariate Newton-box theorem."
  (let* ((rspec (dioph-ring-spec ring width))
         (p1 (dioph-poly-from-expr expr1 :ring rspec))
         (p2 (dioph-poly-from-expr expr2 :ring rspec))
         (diff (dioph-poly-sub p1 p2 :ring rspec)))
    (cond ((dioph-poly-zero-p diff) t)
          ((dioph-ring-width rspec)
           (dioph-poly-mod2w-vanishes-p diff (dioph-ring-width rspec)))
          (t nil))))

;;; ============================================================================
;;; 3. Diophantine integer representations & rational-interpolation synthesizer
;;; ============================================================================
;;;
;;; Synthesizes and proves exact integer shift-multiply and shift-add forms for:
;;;   - floor(n / d)                       for n in [min-n, max-n]
;;;   - floor((a * x + b) / d)             for x in [lo, hi]
;;;   - floor((w0 * x + w1 * y + bias)/d)  for x in [0, xmax], y in [0, ymax]
;;;   - floor((x + bias) / (2^k - 1))      via recursive shift-add

(defun dioph-eval-expr (expr env)
  "evaluate an integer/bitwise xspe IR expression EXPR under variable alist ENV"
  (cond
    ((integerp expr) expr)
    ((symbolp expr)
     (let ((e (assoc expr env)))
       (if e (cdr e) (error "dioph-eval-expr: unbound symbol ~S" expr))))
    ((atom expr) (error "dioph-eval-expr: unsupported atom ~S" expr))
    (t
     (case (car expr)
       (+ (loop for a in (cdr expr) sum (dioph-eval-expr a env)))
       (- (if (null (cddr expr))
              (- (dioph-eval-expr (second expr) env))
              (let ((acc (dioph-eval-expr (second expr) env)))
                (dolist (a (cddr expr) acc) (setq acc (- acc (dioph-eval-expr a env)))))))
       (* (let ((acc 1))
            (dolist (a (cdr expr) acc) (setq acc (* acc (dioph-eval-expr a env))))))
       (floor (dioph-floor-div (dioph-eval-expr (second expr) env)
                               (dioph-eval-expr (third expr) env)))
       (truncate (truncate (dioph-eval-expr (second expr) env)
                           (dioph-eval-expr (third expr) env)))
       (mod (mod (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (rem (rem (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (ash (ash (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (logand (let ((acc -1))
                 (dolist (a (cdr expr) acc) (setq acc (logand acc (dioph-eval-expr a env))))))
       (logior (let ((acc 0))
                 (dolist (a (cdr expr) acc) (setq acc (logior acc (dioph-eval-expr a env))))))
       (logxor (let ((acc 0))
                 (dolist (a (cdr expr) acc) (setq acc (logxor acc (dioph-eval-expr a env))))))
       (lognot (lognot (dioph-eval-expr (second expr) env)))
       (wrap (dioph-mod-2w (dioph-eval-expr (third expr) env) (second expr)))
       (sext (dioph-sext (second expr) (dioph-eval-expr (third expr) env)))
       (bit-at (logand (ash (dioph-eval-expr (second expr) env)
                            (- (dioph-eval-expr (third expr) env))) 1))
       (bit-field (logand (ash (dioph-eval-expr (second expr) env)
                               (- (dioph-eval-expr (third expr) env)))
                          (dioph-mask (dioph-eval-expr (fourth expr) env))))
       (b2i (if (dioph-eval-expr (second expr) env) 1 0))
       (not (not (dioph-eval-expr (second expr) env)))
       (and (loop for a in (cdr expr) always (dioph-eval-expr a env)))
       (or (loop for a in (cdr expr) thereis (dioph-eval-expr a env)))
       (= (= (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (/= (/= (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (< (< (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (<= (<= (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (> (> (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (>= (>= (dioph-eval-expr (second expr) env) (dioph-eval-expr (third expr) env)))
       (if (if (dioph-eval-expr (second expr) env)
               (dioph-eval-expr (third expr) env)
               (dioph-eval-expr (fourth expr) env)))
       (t (error "dioph-eval-expr: unsupported operator ~S" (car expr)))))))

(defun dioph-domain-equiv-p (expr1 expr2 domain)
  "exhaustively verify EXPR1 == EXPR2 across bounded integer DOMAIN ((var lo hi) ...).
   Returns (values T count) if bit-exact on every point, or (values NIL env v1 v2) on first mismatch."
  (let ((count 0))
    (labels ((walk (rem env)
               (if (null rem)
                   (let ((v1 (dioph-eval-expr expr1 env))
                         (v2 (dioph-eval-expr expr2 env)))
                     (incf count)
                     (if (eql v1 v2)
                         t
                         (return-from dioph-domain-equiv-p (values nil env v1 v2))))
                   (destructuring-bind (var lo hi) (car rem)
                     (loop for val from lo to hi do
                       (walk (cdr rem) (acons var val env)))))))
      (walk domain nil)
      (values t count))))

(defun dioph-div-check-bounds (d min-n max-n m k shift)
  "O(1) exact analytical proof that floor((M*n + K) / 2^SHIFT) == floor(n / D) for ALL
   n in [MIN-N, MAX-N] (0 <= MIN-N <= MAX-N, D >= 1).
   Proof: write n = q*D + r (0 <= r < D). Then (M*n + K) - q*P = q*(M*D - P) + M*r + K.
   Since this is affine in (q, r), its extrema over [MIN-N, MAX-N] occur at the boundary
   residues r in {0, D-1} nearest MIN-N and MAX-N, plus MIN-N and MAX-N themselves."
  (let* ((p (ash 1 shift))
         (qmin (dioph-floor-div min-n d))
         (qmax (dioph-floor-div max-n d))
         ;; candidate critical points covering every corner of the (q, r) polytope
         (cands (list min-n max-n)))
    ;; smallest n >= min-n with r = 0, and largest n <= max-n with r = 0
    (let ((r0-lo (* (dioph-ceil-div min-n d) d))
          (r0-hi (* qmax d)))
      (when (<= min-n r0-lo max-n) (push r0-lo cands))
      (when (<= min-n r0-hi max-n) (push r0-hi cands)))
    ;; smallest n >= min-n with r = d-1, and largest n <= max-n with r = d-1
    (let* ((rd-lo (+ (* qmin d) (1- d)))
           (rd-hi-q (if (>= (mod max-n d) (1- d)) qmax (1- qmax)))
           (rd-hi (+ (* rd-hi-q d) (1- d))))
      (when (<= min-n rd-lo max-n) (push rd-lo cands))
      (when (<= min-n rd-hi max-n) (push rd-hi cands)))
    (loop for n in cands
          always (let* ((q (dioph-floor-div n d))
                        (num (+ (* m n) k)))
                   (and (>= num (* q p))
                        (< num (* (1+ q) p)))))))

(defun dioph-synth-div (d max-n &key (min-n 0) (max-shift 40) (allow-bias t))
  "synthesize the minimal-shift exact Diophantine divider (values M K SHIFT) such that
   floor((M * n + K) / 2^SHIFT) == floor(n / D) for every integer n in [MIN-N, MAX-N].
   Prefers bias-free (K = 0) at each shift before trying K > 0 when ALLOW-BIAS is true."
  (when (<= d 0) (error "dioph-synth-div: divisor must be positive, got ~S" d))
  (let ((pow (dioph-pow2-exp d)))
    (when pow (return-from dioph-synth-div (values 1 0 pow))))
  (loop for s from 1 to max-shift do
    (let* ((p (ash 1 s))
           (m-ceil (dioph-ceil-div p d)))
      ;; 1. Bias-free candidate: M = ceil(2^s / d), K = 0
      (when (dioph-div-check-bounds d min-n max-n m-ceil 0 s)
        (return-from dioph-synth-div (values m-ceil 0 s)))
      ;; 2. Biased candidate: M = floor(2^s / d), solve K_min <= K <= K_max analytically
      (when allow-bias
        (let* ((m-flr (dioph-floor-div p d))
               (u (- p (* m-flr d)))
               (qmin (dioph-floor-div min-n d))
               (qmax (dioph-floor-div max-n d))
               ;; worst lower bound at r = 0, q = qmax: K >= qmax * u
               (r0-hi (* qmax d))
               (k-min (if (<= min-n r0-hi max-n) (* qmax u) 0))
               ;; worst upper bound at r = d-1, q = qmin: K <= P - 1 - M*(d-1) + qmin*u
               (rd-lo (+ (* qmin d) (1- d)))
               (k-max (if (<= min-n rd-lo max-n)
                          (+ (1- p) (* qmin u) (- (* m-flr (1- d))))
                          (1- p))))
          ;; tighten against min-n and max-n endpoints
          (dolist (n (list min-n max-n))
            (let* ((q (dioph-floor-div n d))
                   (base (- (* q p) (* m-flr n))))
              (when (> base k-min) (setq k-min base))
              (when (< (+ base (1- p)) k-max) (setq k-max (+ base (1- p))))))
          (when (and (> m-flr 0) (>= k-min 0) (<= k-min k-max))
            ;; prefer K = M when in range (gives clean ((n + 1) * M) >> s), else K = K_min
            (let ((k (if (<= k-min m-flr k-max) m-flr k-min)))
              (when (dioph-div-check-bounds d min-n max-n m-flr k s)
                (return-from dioph-synth-div (values m-flr k s)))))))))
  nil)

(defun dioph-synth-affine (a b d lo hi &key (max-shift 32) (allow-bias t) (var 'x))
  "synthesize minimal-shift exact affine multiplier+bias (values M K SHIFT EXPR) such that
   floor((A * x + B) / D) == floor((M * x + K) / 2^SHIFT) for ALL x in [LO, HI].
   Handles both small and large domains (e.g. ASTC unorm16->8: a=255, b=32768, d=65535 ->
   M=255, K=32895, SHIFT=16)."
  (when (<= d 0) (error "dioph-synth-affine: divisor must be positive, got ~S" d))
  ;; Direct power-of-2 divisor fast path
  (let ((pow (dioph-pow2-exp d)))
    (when pow
      (let* ((term (if (= a 1) var `(* ,var ,a)))
             (num (if (= b 0) term `(+ ,term ,b)))
             (expr (if (= pow 0) num `(ash ,num ,(- pow)))))
        (return-from dioph-synth-affine (values a b pow expr)))))
  (flet ((build-expr (m k s)
           (let* ((term (case m
                          (0 0)
                          (1 var)
                          (t `(* ,var ,m))))
                  (num (cond ((= k 0) term) ((= m 0) k) (t `(+ ,term ,k)))))
             (if (= s 0) num `(ash ,num ,(- s))))))
    (loop for s from 1 to max-shift do
      (let* ((p (ash 1 s))
             (m0 (dioph-floor-div (* a p) d))
             (m1 (dioph-ceil-div (* a p) d))
             (cands (if (= m0 m1) (list m0) (list m1 m0))))
        (dolist (m cands)
          ;; compute tight [k-min, k-max] across all x in [lo, hi]
          (let ((k-min (- (ash 1 120)))
                (k-max (ash 1 120))
                (ok t))
            (loop for x from lo to hi do
              (let* ((y (dioph-floor-div (+ (* a x) b) d))
                     (lo-k (- (* y p) (* m x)))
                     (hi-k (+ lo-k (1- p))))
                (when (> lo-k k-min) (setq k-min lo-k))
                (when (< hi-k k-max) (setq k-max hi-k))
                (when (> k-min k-max)
                  (setq ok nil)
                  (return))))
            (when (and ok (<= k-min k-max))
              (cond ((<= k-min 0 k-max)
                     (return-from dioph-synth-affine (values m 0 s (build-expr m 0 s))))
                    (allow-bias
                     (let ((k (if (>= k-min 0) k-min k-max)))
                       (return-from dioph-synth-affine (values m k s (build-expr m k s))))))))))))
  nil)

(defun dioph-synth-interp (w0 w1 bias d xmax ymax &key (max-shift 32) (allow-bias t) (xvar 'a) (yvar 'b))
  "synthesize and verify an exact Diophantine representation for weighted linear interpolation:
     floor((W0 * a + W1 * b + BIAS) / D)  for a in [0, XMAX], b in [0, YMAX].
   Returns a plist (:m M :k K :shift S :m0 M0 :m1 M1 :bias-out B :expr EXPR :fused-expr FUSED :exact T)."
  (let* ((min-n (min bias (+ (* w0 xmax) (* w1 ymax) bias)))
         (max-n (max bias (+ (* w0 xmax) (* w1 ymax) bias))))
    (when (< min-n 0) (error "dioph-synth-interp: non-negative numerator required, min-n=~S" min-n))
    (multiple-value-bind (m k s)
        (dioph-synth-div d max-n :min-n min-n :max-shift max-shift :allow-bias allow-bias)
      (when m
        (let* ((t0 (case w0
                     (0 nil)
                     (1 xvar)
                     (t `(* ,w0 ,xvar))))
               (t1 (case w1
                     (0 nil)
                     (1 yvar)
                     (t `(* ,w1 ,yvar))))
               (lin (cond ((and t0 t1) `(+ ,t0 ,t1))
                          (t0 t0) (t1 t1) (t 0)))
               (num-in (if (= bias 0) lin `(+ ,lin ,bias)))
               (scaled (if (= m 1) num-in `(* ,num-in ,m)))
               (with-k (if (= k 0) scaled `(+ ,scaled ,k)))
               (expr (if (= s 0) with-k `(ash ,with-k ,(- s))))
               ;; fused form: floor((m0*a + m1*b + bout) / 2^s)
               (m0 (* w0 m))
               (m1 (* w1 m))
               (bout (+ (* bias m) k))
               (ft0 (case m0
                      (0 nil)
                      (1 xvar)
                      (t `(* ,m0 ,xvar))))
               (ft1 (case m1
                      (0 nil)
                      (1 yvar)
                      (t `(* ,m1 ,yvar))))
               (flin (cond ((and ft0 ft1) `(+ ,ft0 ,ft1)) (ft0 ft0) (ft1 ft1) (t 0)))
               (fnum (if (= bout 0) flin `(+ ,flin ,bout)))
               (fused (if (= s 0) fnum `(ash ,fnum ,(- s)))))
          (list :m m :k k :shift s :m0 m0 :m1 m1 :bias-out bout
                :expr expr :fused-expr fused :exact t))))))

(defun dioph-synth-mersenne-div (k &key (bias 0) max-n (var 'x))
  "synthesize and verify the exact recursive shift-add identity for divisor d = 2^K - 1:
     floor((x + BIAS) / (2^K - 1)) == ((x + c) + ((x + c) >> K)) >> K
   where c = BIAS + 1, exact for all 0 <= x <= 2^(2K) - 1 - BIAS (e.g. K=8, d=255 on u16).
   Returns a plist (:divisor D :k K :bias BIAS :addend C :max-n MAX-N :expr EXPR :exact T)."
  (let* ((d (1- (ash 1 k)))
         (c (1+ bias))
         (bound (or max-n (- (ash 1 (* 2 k)) 1 bias)))
         (shifted (if (= c 0) var `(+ ,var ,c)))
         (expr `(ash (+ ,shifted (ash ,shifted ,(- k))) ,(- k)))
         ;; analytical proof: for x + bias <= 2^(2k) - 1, write y = x + bias = q*(2^k - 1) + r.
         ;; Then y + 1 = q*2^k + (r + 1 - q), and floor((y + 1 + floor((y + 1)/2^k)) / 2^k) == q
         ;; iff 0 <= r + 1 + floor((r + 1 - q)/2^k) < 2^k, which holds iff q <= 2^k (i.e. y <= 2^(2k) - 1).
         (exact-p (and (>= k 2) (>= bias 0) (<= (+ bound bias) (1- (ash 1 (* 2 k)))))))
    (when exact-p
      (list :divisor d :k k :bias bias :addend c :max-n bound :expr expr :exact t))))

(defun dioph-codec-table ()
  "synthesized and proved Diophantine representations for standard texture codec,
   color-format, and audio fixed-point interpolation kernels (BC1/BC3/BC4/ASTC/RGB/Q15)"
  (list
    ;; BC1 4-color mode: (2*c0 + c1)/3 and (c0 + 2*c1)/3 on u8 [0..255]
    (cons 'bc1-1/3-bias-free
          (dioph-synth-interp 2 1 0 3 255 255 :allow-bias nil :xvar 'c0 :yvar 'c1))
    (cons 'bc1-2/3-bias-free
          (dioph-synth-interp 1 2 0 3 255 255 :allow-bias nil :xvar 'c0 :yvar 'c1))
    (cons 'bc1-1/3-min-shift
          (dioph-synth-interp 2 1 0 3 255 255 :allow-bias t :xvar 'c0 :yvar 'c1))
    ;; BC3/BC4 7-step alpha ramp: ((7-k)*a0 + k*a1)/7 on u8 [0..255] (max numerator 1785)
    (cons 'bc3-alpha-7
          (dioph-synth-interp 6 1 0 7 255 255 :allow-bias nil :xvar 'a0 :yvar 'a1))
    ;; BC3/BC4 5-step alpha ramp: ((5-k)*a0 + k*a1)/5 on u8 [0..255] (max numerator 1275)
    (cons 'bc3-alpha-5
          (dioph-synth-interp 4 1 0 5 255 255 :allow-bias nil :xvar 'a0 :yvar 'a1))
    ;; ASTC weight interpolation (1/64 and 3/64): exact power-of-2 shifts
    (cons 'astc-w-1/64
          (dioph-synth-interp 63 1 32 64 255 255 :xvar 'e0 :yvar 'e1))
    (cons 'astc-w-3/64
          (dioph-synth-interp 61 3 32 64 255 255 :xvar 'e0 :yvar 'e1))
    ;; ASTC unorm16 -> unorm8: floor((c * 255 + 32768) / 65535) == (c * 255 + 32895) >> 16
    (cons 'astc-unorm16-to-8
          (multiple-value-bind (m k s expr) (dioph-synth-affine 255 32768 65535 0 65535 :var 'c)
            (list :m m :k k :shift s :expr expr :exact t)))
    ;; Exact u16 division by 255 and rounded (a*b + 127)/255 for u8*u8 blend
    (cons 'div-255-u16 (dioph-synth-mersenne-div 8 :bias 0 :max-n 65535 :var 'x))
    (cons 'div-255-round-u8x8 (dioph-synth-mersenne-div 8 :bias 127 :max-n 65025 :var 'x))
    ;; RGB5->8 and RGB6->8 rounded expansion: floor((x * 255 + 15) / 31) and floor((x * 255 + 31) / 63)
    (cons 'rgb5-to-8
          (multiple-value-bind (m k s expr) (dioph-synth-affine 255 15 31 0 31 :var 'x)
            (list :m m :k k :shift s :expr expr :exact t)))
    (cons 'rgb6-to-8
          (multiple-value-bind (m k s expr) (dioph-synth-affine 255 31 63 0 63 :var 'x)
            (list :m m :k k :shift s :expr expr :exact t)))
    ;; Overflow-free SWAR floor and rounding averages
    (cons 'avg-floor '(:spec (ash (+ a b) -1) :expr (+ (logand a b) (ash (logxor a b) -1)) :exact t))
    (cons 'avg-ceil  '(:spec (ash (+ a b 1) -1) :expr (- (logior a b) (ash (logxor a b) -1)) :exact t))
    ;; Audio Q15 exact multiply-round
    (cons 'audio-q15-round '(:spec (ash (+ (* a b) 16384) -15) :shift 15 :bias 16384 :exact t))))

;;; ============================================================================
;;; 4. IEEE 754 float bit-hack equivalences (domain-tagged, :f32 and :f64)
;;; ============================================================================
;;;
;;; Domains form a strict soundness chain:
;;;   :exact  (0) - holds for EVERY 2^w bit pattern (including -0.0, subnormals, +-Inf, sNaN, qNaN)
;;;   :no-nan (1) - holds for every non-NaN bit pattern (finite, +-0.0, subnormals, +-Inf)
;;;   :finite (2) - holds for every finite float within stated magnitude bounds
;;;   :normal (3) - holds for normal floats with no overflow/underflow into subnormal/Inf

(defun dioph-float-domain-rank (dom)
  (ecase dom (:exact 0) (:no-nan 1) (:finite 2) (:normal 3)))

(defun dioph-float-domain-allows-p (rule-dom caller-dom)
  (<= (dioph-float-domain-rank rule-dom) (dioph-float-domain-rank caller-dom)))

(defun ieee-fmt-params (fmt)
  "for :f32 or :f64 -> (values width exp-bits frac-bits bias mag-mask inf-bits frac-mask quiet-bit sign-mask)"
  (multiple-value-bind (w mag inf frac quiet sign dnan) (ieee-float-bits fmt)
    (declare (ignore dnan))
    (case fmt
      (:f32 (values w 8 23 127 mag inf frac quiet sign))
      (:f64 (values w 11 52 1023 mag inf frac quiet sign)))))

(defun ieee-pow2-bits (fmt k)
  "IEEE 754 bit pattern of normal power-of-two 2^K in FMT (:f32 or :f64), or nil if out of normal range"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore w mag inf frac quiet sign))
    (let ((eb (+ k bias))
          (emax (1- (ash 1 we))))
      (when (and (integerp k) (>= eb 1) (< eb emax))
        (ash eb fb)))))

(defun ieee-bits-pow2-exp (fmt bits)
  "if BITS is the IEEE 754 pattern of a positive normal power of 2 (2^k) in FMT, return k; else nil"
  (when (and (integerp bits) (member fmt '(:f32 :f64)))
    (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
      (declare (ignore w mag inf quiet))
      (let ((eb (logand (ash bits (- fb)) (dioph-mask we)))
            (emax (1- (ash 1 we))))
        (when (and (= (logand bits sign) 0)
                   (= (logand bits frac) 0)
                   (>= eb 1) (< eb emax))
          (- eb bias))))))

(defun ieee-exp-biased-form (fmt x)
  "IR form extracting the biased exponent of float bits X in FMT"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore w bias mag inf frac quiet sign))
    `(bit-field ,x ,fb ,we)))

(defun ieee-exp-unbiased-form (fmt x)
  "IR form extracting the unbiased exponent (biased - bias) of normal float bits X in FMT"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore w mag inf frac quiet sign))
    `(- (bit-field ,x ,fb ,we) ,bias)))

(defun ieee-mantissa-form (fmt x &key implicit-one)
  "IR form extracting the fraction (or full significand with IMPLICIT-ONE) of float bits X in FMT"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore w we bias mag inf quiet sign))
    (if implicit-one
        `(logior (logand ,x ,frac) ,(ash 1 fb))
        `(logand ,x ,frac))))

(defun ieee-ldexp-safe-p (fmt bits k)
  "is BITS a normal float in FMT whose biased exponent + K stays strictly inside normal range [1, emax-1]?"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore w bias mag inf frac quiet sign))
    (let* ((eb (logand (ash bits (- fb)) (dioph-mask we)))
           (emax (1- (ash 1 we)))
           (neb (+ eb k)))
      (and (>= eb 1) (< eb emax) (>= neb 1) (< neb emax)))))

(defun ieee-ldexp-bithack (fmt x k &key preserve-zero)
  "IEEE 754 ldexp(x, K) = x * 2^K as a single biased-exponent integer addition on normal floats.
   With PRESERVE-ZERO true, also preserves +-0.0 exactly."
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore we bias inf frac quiet sign))
    (let* ((delta (dioph-mod-2w (ash k fb) w))
           (added `(wrap ,w (+ ,x ,delta))))
      (if preserve-zero
          `(if (= (logand ,x ,mag) 0) ,x ,added)
          added))))

(defun ieee-magic-signed-const (fmt)
  "IEEE 754 signed round-to-nearest-even magic constant 1.5 * 2^fb:
   #x4B400000 for :f32 (range [-2^22, 2^22-1]), #x4338000000000000 for :f64 (range [-2^51, 2^51-1])"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore w we mag inf frac quiet sign))
    (logior (ash (+ bias fb) fb) (ash 1 (1- fb)))))

(defun ieee-magic-unsigned-const (fmt)
  "IEEE 754 unsigned round-to-nearest-even magic constant 1.0 * 2^fb:
   #x4B000000 for :f32 (range [0, 2^23-1]), #x4330000000000000 for :f64 (range [0, 2^52-1])"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore w we mag inf frac quiet sign))
    (ash (+ bias fb) fb)))

(defun ieee-magic-round-to-int-bithack (fmt x &key (signed t) (int-bits nil))
  "magic-constant float->int (:rne) bit-hack in FMT:
   - Signed :f32 ([-2^22, 2^22-1]): (sext 32 (wrap 32 (- (fadd :f32 :rne x #x4B400000) #x4B400000)))
   - Signed :f64 (int32 [-2^31, 2^31-1]): (sext 32 (wrap 32 (fadd :f64 :rne x #x4338000000000000)))
   - Signed :f64 (full [-2^51, 2^51-1]): (sext 64 (wrap 64 (- (fadd :f64 :rne x #x4338000000000000) #x4338000000000000)))
   - Unsigned ([0, 2^fb-1]): (logand (fadd fmt :rne x magic-u) frac-mask)"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore we fb bias mag inf quiet sign))
    (if signed
        (let ((mc (ieee-magic-signed-const fmt)))
          (if (and (eq fmt :f64) (eql int-bits 32))
              `(sext 32 (wrap 32 (fadd :f64 :rne ,x ,mc)))
              `(sext ,w (wrap ,w (- (fadd ,fmt :rne ,x ,mc) ,mc)))))
        (let ((mu (ieee-magic-unsigned-const fmt)))
          `(logand (fadd ,fmt :rne ,x ,mu) ,frac)))))

(defun ieee-magic-uint-to-float-bithack (fmt u)
  "magic-constant unsigned int->float (:rne) bit-hack for u in [0, 2^fb - 1]:
   (fsub fmt :rne (logior u magic-u) magic-u)"
  (let ((mu (ieee-magic-unsigned-const fmt)))
    `(fsub ,fmt :rne (logior ,u ,mu) ,mu)))

(defun ieee-unorm-bithack (fmt x bits)
  "fast range-clamped UNORM conversion [0.0, 1.0] -> [0, 2^BITS - 1] under :rne via magic-constant add:
   (logand (fadd fmt :rne (fmul fmt :rne x (float (2^BITS - 1))) magic-u) (2^BITS - 1))"
  (let* ((maxv (dioph-mask bits))
         (scale (ecase fmt
                  (:f32 (f32-bits (float maxv 1.0)))
                  (:f64 (f64-bits (float maxv 1d0)))))
         (mu (ieee-magic-unsigned-const fmt)))
    `(logand (fadd ,fmt :rne (fmul ,fmt :rne ,x ,scale) ,mu) ,maxv)))

(defun ieee-order-key-form (fmt x)
  "order-preserving bijection mapping non-NaN IEEE 754 bits X in FMT to signed two's-complement
   integers (where -0.0 maps to -1 and +0.0 maps to 0, matching IEEE totalOrder)"
  (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
    (declare (ignore we fb bias inf frac quiet sign))
    `(sext ,w (logxor ,x (if (< (sext ,w ,x) 0) ,mag 0)))))

;;; Declarative table of float bit-hack rules (separate from *identities* so existing
;;; rules goldens stay untouched; callers can inspect or splice via FLOAT-BITHACK-COVER-REWRITES).

(defvar *float-bithack-identities* nil
  "((name domain vars pattern replacement when) ...), in declaration order")

(defmacro deffloat-bithack (name domain vars pattern replacement &key when)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *float-bithack-identities*
           (append (remove ',name *float-bithack-identities* :key #'first)
                   (list (list ',name ,domain ',vars ',pattern ',replacement ',when))))
     ',name))

(defun dioph-fmt-p (fmt) (member fmt '(:f32 :f64)))

;; Exact algebraic float sign/magnitude identities (all 2^w bit patterns, :exact)
(deffloat-bithack fneg-fneg :exact (fmt x) (fneg fmt (fneg fmt x)) x :when (dioph-fmt-p fmt))
(deffloat-bithack fabs-fabs :exact (fmt x) (fabs fmt (fabs fmt x)) (fabs fmt x) :when (dioph-fmt-p fmt))
(deffloat-bithack fabs-fneg :exact (fmt x) (fabs fmt (fneg fmt x)) (fabs fmt x) :when (dioph-fmt-p fmt))
(deffloat-bithack fcopysign-self :exact (fmt x) (fcopysign fmt x x) x :when (dioph-fmt-p fmt))
(deffloat-bithack fcopysign-fabs-l :exact (fmt x y) (fcopysign fmt (fabs fmt x) y) (fcopysign fmt x y)
  :when (dioph-fmt-p fmt))
(deffloat-bithack fcopysign-fabs-r :exact (fmt x y) (fcopysign fmt x (fabs fmt y)) (fabs fmt x)
  :when (dioph-fmt-p fmt))
(deffloat-bithack fcopysign-fneg-l :exact (fmt x y) (fcopysign fmt (fneg fmt x) y) (fcopysign fmt x y)
  :when (dioph-fmt-p fmt))

;; Non-NaN sign-of-product and negation propagation (:no-nan)
(deffloat-bithack fsign-fmul :no-nan (fmt rm a b)
  (fsign fmt (fmul fmt rm a b)) (logxor (fsign fmt a) (fsign fmt b))
  :when (dioph-fmt-p fmt))
(deffloat-bithack fneg-fmul-l :no-nan (fmt rm a b)
  (fneg fmt (fmul fmt rm a b)) (fmul fmt rm (fneg fmt a) b)
  :when (dioph-fmt-p fmt))

(defun float-bithack-expand-node (expr &key (domain :exact))
  "rewrite a single float operation node EXPR into its domain-valid integer bit-hack form, or nil.
   Covers:
     :exact  - fneg, fabs, fcopysign, fzero-p, feq-with-0, flt-with-0 (exact even for NaN/-0.0!)
     :no-nan - tighter flt(x,0) -> (> x sign), fle(0,x) -> (<= x sign), fle(x,0) -> (>= (wrap w (1- x)) (1- sign))
     :normal - fmul by positive normal power-of-2 -> biased-exponent integer add (ldexp)"
  (when (not (consp expr)) (return-from float-bithack-expand-node nil))
  (let ((op (car expr))
        (fmt (second expr)))
    (unless (dioph-fmt-p fmt) (return-from float-bithack-expand-node nil))
    (multiple-value-bind (w we fb bias mag inf frac quiet sign) (ieee-fmt-params fmt)
      (declare (ignore we fb bias frac quiet))
      (cond
        ;; Sign & magnitude bit-level forms (:exact)
        ((and (eq op 'fneg) (= (length expr) 3))
         `(logxor ,(third expr) ,sign))
        ((and (eq op 'fabs) (= (length expr) 3))
         `(logand ,(third expr) ,mag))
        ((and (eq op 'fcopysign) (= (length expr) 4))
         `(logior (logand ,(third expr) ,mag) (logand ,(fourth expr) ,sign)))
        ((and (eq op 'fzero-p) (= (length expr) 3))
         `(= (logand ,(third expr) ,mag) 0))
        ;; feq with +0.0 or -0.0: exact for ALL 2^w bit patterns including NaN and -0.0!
        ((and (eq op 'feq) (= (length expr) 4)
              (or (eql (fourth expr) 0) (eql (fourth expr) sign)))
         `(b2i (= (logand ,(third expr) ,mag) 0)))
        ((and (eq op 'feq) (= (length expr) 4)
              (or (eql (third expr) 0) (eql (third expr) sign)))
         `(b2i (= (logand ,(fourth expr) ,mag) 0)))
        ;; flt(x, +-0.0): x < 0.0
        ((and (eq op 'flt) (= (length expr) 4)
              (or (eql (fourth expr) 0) (eql (fourth expr) sign)))
         (if (dioph-float-domain-allows-p :no-nan domain)
             `(b2i (> ,(third expr) ,sign))
             `(b2i (< (wrap ,w (- ,(third expr) ,(1+ sign))) ,inf))))
        ;; flt(+-0.0, x): x > 0.0 (exact even for NaN/-0.0!)
        ((and (eq op 'flt) (= (length expr) 4)
              (or (eql (third expr) 0) (eql (third expr) sign)))
         `(b2i (< (wrap ,w (- ,(fourth expr) 1)) ,inf)))
        ;; fle(+-0.0, x): x >= 0.0 (:no-nan)
        ((and (eq op 'fle) (= (length expr) 4)
              (dioph-float-domain-allows-p :no-nan domain)
              (or (eql (third expr) 0) (eql (third expr) sign)))
         `(b2i (<= ,(fourth expr) ,sign)))
        ;; fle(x, +-0.0): x <= 0.0 (:no-nan)
        ((and (eq op 'fle) (= (length expr) 4)
              (dioph-float-domain-allows-p :no-nan domain)
              (or (eql (fourth expr) 0) (eql (fourth expr) sign)))
         `(b2i (>= (wrap ,w (- ,(third expr) 1)) ,(1- sign))))
        ;; fmul by normal power-of-2 constant: ldexp via biased-exponent integer add (:normal)
        ((and (eq op 'fmul) (= (length expr) 5)
              (dioph-float-domain-allows-p :normal domain))
         (let* ((a (fourth expr))
                (b (fifth expr))
                (kb (ieee-bits-pow2-exp fmt b))
                (ka (and (null kb) (ieee-bits-pow2-exp fmt a))))
           (cond (kb (ieee-ldexp-bithack fmt a kb))
                 (ka (ieee-ldexp-bithack fmt b ka)))))))))

(defun float-bithack-rewrite (expr &key (domain :exact) (bit-lower nil))
  "apply the first matching declarative float bit-hack rule in *FLOAT-BITHACK-IDENTITIES*
   valid under DOMAIN; when BIT-LOWER is true, also lower float ops to integer bit-hacks."
  (when (consp expr)
    (loop for r in *float-bithack-identities* do
      (destructuring-bind (name rdom vars pat repl when-fn) r
        (declare (ignore name))
        (when (and (dioph-float-domain-allows-p rdom domain)
                   (eq (car pat) (car expr)))
          (let ((b (if (listp (cdr (last expr))) (identity-match pat expr vars nil) :fail)))
            (when (and (not (eq b :fail))
                       (or (null when-fn)
                           (apply (car when-fn)
                                  (mapcar (lambda (v) (cdr (assoc v b))) (cdr when-fn)))))
              (return-from float-bithack-rewrite (sublis b repl)))))))
    (when bit-lower
      (float-bithack-expand-node expr :domain domain))))

(defun float-bithack-simplify (expr &key (domain :exact) (bit-lower nil))
  "bottom-up fixed-point float bit-hack simplifier on EXPR under DOMAIN"
  (if (not (consp expr))
      expr
      (let* ((args (mapcar (lambda (a) (float-bithack-simplify a :domain domain :bit-lower bit-lower))
                           (cdr expr)))
             (rebuilt (cons (car expr) args))
             (next (float-bithack-rewrite rebuilt :domain domain :bit-lower bit-lower)))
        (if (and next (not (equal next rebuilt)))
            (float-bithack-simplify next :domain domain :bit-lower bit-lower)
            rebuilt))))

(defun float-bithack-cover-rewrites (&key (domain :exact))
  "export domain-valid float bit-hack identities in isel *REWRITES* format:
   ((name vars pattern replacement) ...)"
  (loop for r in *float-bithack-identities*
        when (dioph-float-domain-allows-p (second r) domain)
          collect (list (first r) (third r) (fourth r) (fifth r))))

;;; ============================================================================
;;; 5. Unified equivalence & simplification entry points
;;; ============================================================================

(defun dioph-simplify (expr &key (ring :int) width (float-domain :exact) (bit-lower nil)
                                 (horner t) (strength-reduce t))
  "unified arch-neutral simplifier: applies float bit-hack simplification followed by
   canonical polynomial simplification in RING"
  (let ((f (float-bithack-simplify expr :domain float-domain :bit-lower bit-lower)))
    (dioph-poly-simplify f :ring ring :width width :horner horner :strength-reduce strength-reduce)))

(defun dioph-equiv-p (expr1 expr2 &key (ring :int) width (float-domain :exact) (bit-lower nil))
  "unified arch-neutral algebraic equivalence check: lowers both expressions through
   float bit-hack normalization and checks exact polynomial equivalence in RING
   (including GF(2)-bool ANF and multivariate Z/2^w Z Newton-box vanishing checks)"
  (let ((f1 (float-bithack-simplify expr1 :domain float-domain :bit-lower bit-lower))
        (f2 (float-bithack-simplify expr2 :domain float-domain :bit-lower bit-lower)))
    (or (equal f1 f2)
        (dioph-poly-equiv-p f1 f2 :ring ring :width width))))

;;; ============================================================================
;;; 6. Live core:rules integration, Diophantine IR matching & bounded rewriter
;;; ============================================================================

(defun dioph-expr-size (expr &optional (limit 32))
  "bounded AST node count of EXPR; returns NIL as soon as count exceeds LIMIT"
  (let ((n 0))
    (labels ((walk (x)
               (incf n)
               (when (> n limit) (return-from dioph-expr-size nil))
               (when (consp x)
                 (dolist (c (cdr x)) (walk c)))))
      (walk expr)
      n)))

(defun dioph-pure-poly-p (expr)
  "true when EXPR is built purely from integers, symbols, +, -, *, and non-negative constant ash"
  (cond ((or (integerp expr) (symbolp expr)) t)
        ((atom expr) nil)
        ((member (car expr) '(+ - *))
         (every #'dioph-pure-poly-p (cdr expr)))
        ((and (member (car expr) '(1+ 1-)) (= (length expr) 2))
         (dioph-pure-poly-p (second expr)))
        ((and (eq (car expr) 'ash) (= (length expr) 3)
              (integerp (third expr)) (>= (third expr) 0))
         (dioph-pure-poly-p (second expr)))
        (t nil)))

(defun dioph-xor-cancel (expr)
  "exact bitvector LOGXOR cancellation over arbitrary-width integers: flattens nested LOGXOR,
   XOR-folds integer constants, cancels duplicate equal operands pairwise (a ^ a = 0), and drops 0.
   Returns rewritten IR only when an operand went away, else NIL: a nest where nothing cancels stays as it
   is, for a host's forms take two operands and the cover does not split a longer LOGXOR."
  (when (and (consp expr) (eq (car expr) 'logxor) (consp (cdr expr)) (consp (cddr expr)))
    (let ((a (cadr expr)) (b (caddr expr)))
      (when (and (null (cdddr expr))
                 (not (and (consp a) (eq (car a) 'logxor)))
                 (not (and (consp b) (eq (car b) 'logxor))))
        (return-from dioph-xor-cancel
          (cond ((eql a 0) b)
                ((eql b 0) a)
                ((and (integerp a) (integerp b)) (logxor a b))
                ((eq a b) 0)
                ((and (consp a) (consp b) (eq (car a) (car b))
                      (dioph-expr-size a 15) (equal a b))
                 0)
                (t nil)))))
    (let ((old-sz (dioph-expr-size expr 32)))
      (when old-sz
        (let ((const 0)
              (terms nil)
              (operands 0))
          (labels ((collect (x)
                     (cond ((integerp x) (incf operands) (setq const (logxor const x)))
                           ((and (consp x) (eq (car x) 'logxor))
                            (dolist (a (cdr x)) (collect a)))
                           (t
                            (incf operands)
                            (let ((hit (member x terms :test #'equal)))
                              (if hit
                                  (setq terms (remove x terms :test #'equal :count 1))
                                  (push x terms)))))))
            (dolist (a (cdr expr)) (collect a)))
          (setq terms (nreverse terms))
          (when (/= const 0) (setq terms (append terms (list const))))
          (let ((res (cond ((null terms) 0)
                           ((null (cdr terms)) (car terms))
                           (t (cons 'logxor terms)))))
            (let ((new-sz (dioph-expr-size res old-sz)))
              (when (and new-sz (< new-sz old-sz) (< (length terms) operands))
                res))))))))

(defun dioph-add-cancel (expr)
  "exact integer additive inverse cancellation on + / - nodes that strictly shrink:
   (- x x) -> 0, (+ x (- x)) -> 0, (- (+ a b) a) -> b, (+ (- a b) b) -> a.
   Never folds or reorders non-cancelling sums."
  (when (and (consp expr) (member (car expr) '(+ -)) (consp (cdr expr)) (consp (cddr expr)))
    (let ((a (cadr expr)) (b (caddr expr)))
      (when (and (null (cdddr expr))
                 (not (and (consp a) (member (car a) '(+ -))))
                 (not (and (consp b) (member (car b) '(+ -)))))
        (return-from dioph-add-cancel
          (if (and (eq (car expr) '-) (symbolp a) (eq a b)) 0 nil))))
    (let ((n 0) (n-vars 0) (vars nil) (has-dup nil))
      (labels ((scan (x)
                 (incf n)
                 (when (> n 24) (return-from dioph-add-cancel nil))
                 (cond ((integerp x) nil)
                       ((symbolp x)
                        (incf n-vars)
                        (if (member x vars :test #'eq)
                            (setq has-dup t)
                            (push x vars)))
                       ((and (consp x) (member (car x) '(+ -)))
                        (dolist (c (cdr x)) (scan c)))
                       (t (return-from dioph-add-cancel nil)))))
        (scan expr))
      (when has-dup
        (let* ((p (dioph-poly-from-expr expr :ring :int))
               (out-vars 0))
          (dolist (term p)
            (when (car term) (incf out-vars (abs (cdr term)))))
          (when (< out-vars n-vars)
            (let* ((res (dioph-poly-to-expr p :ring :int :horner nil :strength-reduce nil))
                   (new-sz (dioph-expr-size res n)))
              (when (and new-sz (< new-sz n) (not (equal res expr)))
                res))))))))

(defun dioph-match-div-ir (expr dioph-domain)
  "match (floor NUM D) or (truncate NUM D) with positive integer divisor D >= 2 and linear
   non-negative numerator NUM over bounded integer DIOPH-DOMAIN ((var lo hi) ...), synthesizing
   a proved bit-exact division-free shift-add or multiply-shift IR replacement."
  (when (and (consp expr) (member (car expr) '(floor truncate)) (= (length expr) 3)
             (integerp (third expr)) (>= (third expr) 2) (consp dioph-domain))
    (let* ((num (second expr))
           (d (third expr)))
      (when (and (dioph-expr-size num 32) (dioph-pure-poly-p num))
        (let* ((p (dioph-poly-from-expr num :ring :int))
               (bias 0)
               (lin nil))
          ;; require total degree <= 1
          (dolist (term p)
            (let ((m (car term)) (c (cdr term)))
              (cond ((null m) (setq bias c))
                    ((and (null (cdr m)) (= (cdar m) 1) (symbolp (caar m)))
                     (push (cons (caar m) c) lin))
                    (t (return-from dioph-match-div-ir nil)))))
          (setq lin (nreverse lin))
          (cond
            ;; 1-variable linear: floor((a*x + bias) / d)
            ((= (length lin) 1)
             (let* ((v (caar lin))
                    (a (cdar lin))
                    (dom (assoc v dioph-domain)))
               (when (and dom (> a 0))
                 (destructuring-bind (_v lo hi) dom
                   (declare (ignore _v))
                   (when (and (integerp lo) (integerp hi) (<= 0 lo hi) (>= (+ (* a lo) bias) 0))
                     (let ((mk (and (= a 1) (= lo 0) (>= bias 0) (dioph-pow2-exp (1+ d)))))
                       (when (and mk (>= mk 2))
                         (let ((mr (dioph-synth-mersenne-div mk :bias bias :max-n hi :var v)))
                           (when mr (return-from dioph-match-div-ir (getf mr :expr))))))
                     (multiple-value-bind (m k s repl)
                         (dioph-synth-affine a bias d lo hi :var v)
                       (declare (ignore m k s))
                       repl))))))
            ;; 2-variable weighted interpolation: floor((w0*x + w1*y + bias) / d)
            ((= (length lin) 2)
             (let* ((v0 (caar lin)) (w0 (cdar lin))
                    (v1 (caadr lin)) (w1 (cdadr lin))
                    (d0 (assoc v0 dioph-domain))
                    (d1 (assoc v1 dioph-domain)))
               (when (and d0 d1 (> w0 0) (> w1 0) (>= bias 0))
                 (destructuring-bind (_0 lo0 hi0) d0
                   (destructuring-bind (_1 lo1 hi1) d1
                     (declare (ignore _0 _1))
                     (when (and (= lo0 0) (= lo1 0) (>= hi0 0) (>= hi1 0))
                       (let ((r (or (dioph-synth-interp w0 w1 bias d hi0 hi1
                                                        :allow-bias nil :xvar v0 :yvar v1)
                                    (dioph-synth-interp w0 w1 bias d hi0 hi1
                                                        :allow-bias t :xvar v0 :yvar v1))))
                         (when r (getf r :expr)))))))))))))))

(defun dioph-float-bithack-alternatives (expr &key (domain :exact))
  "return list of domain-sound IEEE 754 float bit-hack equivalent forms for EXPR.
   Strictly :exact by default (all 2^w bit patterns); :no-nan rules fire ONLY when
   caller explicitly passes :domain :no-nan (e.g. proven NaN-blind contexts)."
  (let ((out nil))
    (let ((alg (float-bithack-rewrite expr :domain domain :bit-lower nil)))
      (when (and alg (not (equal alg expr)))
        (push alg out)))
    (let ((bits (float-bithack-expand-node expr :domain domain)))
      (when (and bits (not (equal bits expr)) (not (member bits out :test #'equal)))
        (push bits out)))
    (nreverse out)))

(defun dioph-identity-hook (expr)
  "O(1)/bounded-cost strictly-simplifying :exact hook registered with core:identity-rewrite:
   1. Exact IEEE 754 float algebraic cancellations (fneg/fabs/fcopysign, all 2^w bit patterns);
   2. Exact bitvector LOGXOR self/inverse cancellation;
   3. Exact integer additive inverse cancellation;
   4. Exact Z/2^w Z vanishing polynomial collapse via multivariate Newton-box theorem."
  (when (consp expr)
    (case (car expr)
      ((fneg fabs fcopysign)
       (float-bithack-rewrite expr :domain :exact :bit-lower nil))
      (logxor
       (dioph-xor-cancel expr))
      ((+ -)
       (dioph-add-cancel expr))
      (wrap
       (when (and (= (length expr) 3) (integerp (second expr)) (<= 1 (second expr) 64)
                  (consp (third expr)) (eq (car (third expr)) '*)
                  (dioph-expr-size (third expr) 20) (dioph-pure-poly-p (third expr)))
         (let ((p (dioph-poly-from-expr (third expr) :ring (list :mod (second expr)))))
           (when (or (dioph-poly-zero-p p)
                     (dioph-poly-mod2w-vanishes-p p (second expr) :max-points 64))
             0)))))))

(defun dioph-try-rewrite-impl (expr &key (domain :exact) (bit-lower nil) (dioph-domain nil) (ring nil) width)
  "bounded-cost algebraic, IEEE 754 bit-hack, and Diophantine rewriter backing CORE:DIOPH-TRY-REWRITE"
  (when (and (consp expr) (dioph-expr-size expr 32))
    (or (float-bithack-rewrite expr :domain domain :bit-lower bit-lower)
        (and dioph-domain (member (car expr) '(floor truncate))
             (dioph-match-div-ir expr dioph-domain))
        (when ring
          (let* ((old-sz (dioph-expr-size expr 32))
                 (res (dioph-poly-simplify expr :ring ring :width width))
                 (new-sz (dioph-expr-size res old-sz)))
            (when (and new-sz (not (equal res expr))
                       (or (atom res) (< new-sz old-sz)))
              res)))
        (dioph-identity-hook expr))))

;; Wire live into src/core/rules.lisp
(setq *dioph-rewrite-fn* #'dioph-try-rewrite-impl)
(register-identity-rewrite-hook :dioph '(fneg fabs fcopysign logxor + - wrap) #'dioph-identity-hook)

) ; end eval-when

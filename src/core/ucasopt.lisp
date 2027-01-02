;;;; ucasopt.lisp - arch-neutral algebraic & dataflow optimization passes over core's normalized IR:
;;;;   1. Matrix-form linear / GF(2) affine bit-transform composition, inversion, equivalence & lowering
;;;;   2. WORM (write-once-read-many) constant table lifecycle analysis, periodicity/symmetry reduction
;;;;      and cost-guided lookup promotion
;;;;   3. Partial-const k * n strength reduction (factored + CSD shift-add/sub chains via cost model)
;;;;   4. perm-select lane-permutation + select fusion and subgroup/vector butterfly-select lowering
;;;;   5. Exact < 2^24 integer representation in f32 (and f16/f64) bounds, IEEE -0.0-sound identities
;;;;      and exact magic-bias lowering
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Nothing in this file names any CPU or GPU architecture, vendor, or opcode.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(;; 1. Matrix-form GF(2) affine bit-transform engine
            gf2-affine make-gf2-affine gf2-affine-p copy-gf2-affine
            gf2a-width gf2a-rows gf2a-bias
            gf2-affine-make gf2-affine-identity gf2-affine-zero gf2-affine-const
            gf2-affine-mask gf2-affine-shift gf2-affine-rotl gf2-affine-rotr
            gf2-affine-bswap gf2-affine-clmul-const
            gf2-affine-eval gf2-affine-equal-p gf2-affine-identity-p gf2-affine-const-p
            gf2-affine-xor gf2-affine-not gf2-affine-compose gf2-affine-invert
            gf2-affine-rank gf2-affine-disjoint-p gf2-affine-diagonals
            gf2-affine-from-expr gf2-affine-to-ir ucas-gf2-simplify ucas-gf2-equiv-p
            ;; 2. WORM (write-once-read-many) constant tables & lookup optimization
            worm-table make-worm-table worm-table-p copy-worm-table
            wt-id wt-len wt-status wt-values wt-written wt-reads wt-writes wt-violation
            worm-read ucas-worm-analyze ucas-worm-period ucas-worm-palindrome-p
            ucas-worm-promote ucas-worm-rewrite-ir
            ;; 3. Partial-const k * n strength reduction via cost model
            ucas-mul-cost-profile ucas-mul-csd ucas-mul-dag-coeff ucas-mul-eval-ir
            ucas-synth-const-mul ucas-mul-rewrite
            ;; 4. perm-select lane-permutation + select fusion & butterfly-select lowering
            vselect ucas-perm-select-fuse ucas-perm-select-profile
            ucas-perm-select-eval-plan ucas-perm-select-lower
            ;; 5. Exact < 2^24 integer representation in f32 (and f16/f64)
            ucas-float-exact-int-limit ucas-int-exact-in-float-p
            ucas-int-range-of ucas-f32int-rewrite ucas-f32int-eval-ir
            ;; 6. Unified arch-neutral optimization driver
            ucas-opt-simplify))

  (defconstant +ucas-eps+ 1.0d-9)

  (defun ucas-expr-ops (expr)
    "Count operator nodes in IR expression EXPR."
    (cond
      ((or (atom expr) (eq (car expr) 'quote)) 0)
      ((eq (car expr) 'let)
       (+ (loop for b in (second expr) sum (ucas-expr-ops (second b)))
          (loop for f in (cddr expr) sum (ucas-expr-ops f))))
      ((eq (car expr) 'wrap) (ucas-expr-ops (third expr)))
      (t (+ 1 (loop for a in (cdr expr) sum (ucas-expr-ops a))))))

  (defun ucas-pow2-p (n)
    (and (integerp n) (> n 0) (= (logand n (1- n)) 0)))

  (defun ucas-ilog2 (n)
    (1- (integer-length n)))

  ;;; ============================================================================
  ;;; 1. Matrix-form linear / GF(2) affine bit-transform rewrites
  ;;; ============================================================================
  ;;; Represents y = A * x XOR b over GF(2)^W, where row i of A is a W-bit integer
  ;;; mask whose bit j is 1 iff input bit j contributes to output bit i.

  (defstruct (gf2-affine (:conc-name gf2a-))
    (width 32 :type integer)
    (rows #() :type simple-vector)
    (bias 0 :type integer))

  (defun gf2-mask (w)
    (1- (ash 1 w)))

  (defun gf2-parity (u)
    (logand (logcount u) 1))

  (defun gf2-affine-make (width rows &optional (bias 0))
    "Create a canonical W-bit GF(2) affine map from ROWS (sequence of W bitmasks) and BIAS."
    (unless (and (integerp width) (>= width 1) (<= width 128))
      (error "gf2-affine: invalid width ~S" width))
    (unless (= (length rows) width)
      (error "gf2-affine: expected ~D rows, got ~D" width (length rows)))
    (let ((m (gf2-mask width))
          (v (make-array width :initial-element 0)))
      (if (listp rows)
          (let ((i 0))
            (dolist (r rows)
              (setf (svref v i) (logand r m))
              (incf i)))
          (dotimes (i width)
            (setf (svref v i) (logand (aref rows i) m))))
      (make-gf2-affine :width width :rows v :bias (logand bias m))))

  (defun gf2-affine-identity (width)
    (let ((v (make-array width :initial-element 0)))
      (dotimes (i width) (setf (svref v i) (ash 1 i)))
      (make-gf2-affine :width width :rows v :bias 0)))

  (defun gf2-affine-zero (width)
    (make-gf2-affine :width width :rows (make-array width :initial-element 0) :bias 0))

  (defun gf2-affine-const (width c)
    (make-gf2-affine :width width :rows (make-array width :initial-element 0)
                     :bias (logand c (gf2-mask width))))

  (defun gf2-affine-mask (width mask)
    (let ((v (make-array width :initial-element 0))
          (m (logand mask (gf2-mask width))))
      (dotimes (i width)
        (when (logbitp i m) (setf (svref v i) (ash 1 i))))
      (make-gf2-affine :width width :rows v :bias 0)))

  (defun gf2-affine-shift (width k)
    "Logical shift by K bits (>0 left, <0 right) on W-bit unsigned vectors."
    (let ((v (make-array width :initial-element 0)))
      (dotimes (i width)
        (let ((src (- i k)))
          (when (and (>= src 0) (< src width))
            (setf (svref v i) (ash 1 src)))))
      (make-gf2-affine :width width :rows v :bias 0)))

  (defun gf2-affine-rotl (width k)
    "Rotate left by K mod W bits on W-bit vectors."
    (let ((v (make-array width :initial-element 0))
          (s (mod k width)))
      (dotimes (i width)
        (setf (svref v i) (ash 1 (mod (- i s) width))))
      (make-gf2-affine :width width :rows v :bias 0)))

  (defun gf2-affine-rotr (width k)
    (gf2-affine-rotl width (- k)))

  (defun gf2-affine-bswap (width)
    "Byte-reversal permutation matrix for W-bit vectors (W a positive multiple of 8)."
    (unless (and (> width 0) (= (mod width 8) 0))
      (error "gf2-affine-bswap: width ~D not a multiple of 8" width))
    (let ((v (make-array width :initial-element 0))
          (nb (floor width 8)))
      (dotimes (b nb)
        (let ((sb (- nb 1 b)))
          (dotimes (j 8)
            (setf (svref v (+ (* 8 b) j)) (ash 1 (+ (* 8 sb) j))))))
      (make-gf2-affine :width width :rows v :bias 0)))

  (defun gf2-affine-clmul-const (width c)
    "Carry-less multiplication (GF(2)[x] product truncated to W bits) by constant C."
    (let ((v (make-array width :initial-element 0))
          (cm (logand c (gf2-mask width))))
      (dotimes (i width)
        (let ((row 0))
          (dotimes (j (1+ i))
            (when (logbitp (- i j) cm)
              (setq row (logior row (ash 1 j)))))
          (setf (svref v i) row)))
      (make-gf2-affine :width width :rows v :bias 0)))

  (defun gf2-affine-eval (f x)
    "Evaluate GF(2) affine map F on integer X (low W bits)."
    (let* ((w (gf2a-width f))
           (rows (gf2a-rows f))
           (xv (logand x (gf2-mask w)))
           (out (gf2a-bias f)))
      (dotimes (i w out)
        (when (= (gf2-parity (logand (svref rows i) xv)) 1)
          (setq out (logxor out (ash 1 i)))))))

  (defun gf2-affine-equal-p (f g)
    "Exact decision procedure for equivalence across all 2^W inputs."
    (and (gf2-affine-p f) (gf2-affine-p g)
         (= (gf2a-width f) (gf2a-width g))
         (= (gf2a-bias f) (gf2a-bias g))
         (let ((rf (gf2a-rows f)) (rg (gf2a-rows g)))
           (dotimes (i (gf2a-width f) t)
             (unless (= (svref rf i) (svref rg i))
               (return nil))))))

  (defun gf2-affine-identity-p (f)
    (and (= (gf2a-bias f) 0)
         (let ((rows (gf2a-rows f)))
           (dotimes (i (gf2a-width f) t)
             (unless (= (svref rows i) (ash 1 i))
               (return nil))))))

  (defun gf2-affine-const-p (f)
    (let ((rows (gf2a-rows f)))
      (dotimes (i (gf2a-width f) t)
        (unless (= (svref rows i) 0)
          (return nil)))))

  (defun gf2-affine-xor (f g)
    "Pointwise XOR of two W-bit GF(2) affine maps."
    (unless (= (gf2a-width f) (gf2a-width g))
      (error "gf2-affine-xor: width mismatch ~D vs ~D" (gf2a-width f) (gf2a-width g)))
    (let* ((w (gf2a-width f))
           (rf (gf2a-rows f))
           (rg (gf2a-rows g))
           (v (make-array w :initial-element 0)))
      (dotimes (i w)
        (setf (svref v i) (logxor (svref rf i) (svref rg i))))
      (make-gf2-affine :width w :rows v :bias (logxor (gf2a-bias f) (gf2a-bias g)))))

  (defun gf2-affine-not (f)
    "Bitwise complement of W-bit GF(2) affine map F."
    (let* ((w (gf2a-width f))
           (v (copy-seq (gf2a-rows f))))
      (make-gf2-affine :width w :rows v :bias (logxor (gf2a-bias f) (gf2-mask w)))))

  (defun gf2-affine-and-const (f mask)
    "Pointwise AND of GF(2) affine map F with constant MASK."
    (let* ((w (gf2a-width f))
           (m (logand mask (gf2-mask w)))
           (rf (gf2a-rows f))
           (v (make-array w :initial-element 0)))
      (dotimes (i w)
        (when (logbitp i m)
          (setf (svref v i) (svref rf i))))
      (make-gf2-affine :width w :rows v :bias (logand (gf2a-bias f) m))))

  (defun gf2-affine-disjoint-p (f g)
    "True when for every output bit i, at least one of F or G is identically 0 at bit i
     (so LOGIOR of F and G is bit-exact LOGXOR)."
    (and (= (gf2a-width f) (gf2a-width g))
         (let ((rf (gf2a-rows f)) (rg (gf2a-rows g))
               (bf (gf2a-bias f)) (bg (gf2a-bias g)))
           (dotimes (i (gf2a-width f) t)
             (let ((f-nz (or (/= (svref rf i) 0) (logbitp i bf)))
                   (g-nz (or (/= (svref rg i) 0) (logbitp i bg))))
               (when (and f-nz g-nz)
                 (return nil)))))))

  (defun gf2-affine-compose (f g)
    "Exact composition F(G(x)) = (A_f * A_g) x XOR (A_f * b_g XOR b_f)."
    (unless (= (gf2a-width f) (gf2a-width g))
      (error "gf2-affine-compose: width mismatch ~D vs ~D" (gf2a-width f) (gf2a-width g)))
    (let* ((w (gf2a-width f))
           (rf (gf2a-rows f))
           (rg (gf2a-rows g))
           (bg (gf2a-bias g))
           (out-rows (make-array w :initial-element 0))
           (out-bias (gf2a-bias f)))
      (dotimes (i w)
        (let ((ri (svref rf i))
              (acc 0))
          ;; Row i of A_f * A_g is XOR of rows j of A_g where bit j of ri is 1.
          (loop while (/= ri 0) do
            (let* ((lsb (logand ri (- ri)))
                   (j (1- (integer-length lsb))))
              (setq acc (logxor acc (svref rg j)))
              (when (logbitp j bg)
                (setq out-bias (logxor out-bias (ash 1 i))))
              (setq ri (logxor ri lsb))))
          (setf (svref out-rows i) acc)))
      (make-gf2-affine :width w :rows out-rows :bias out-bias)))

  (defun gf2-affine-rank (f)
    "GF(2) rank of linear matrix A of F via Gaussian elimination."
    (let* ((w (gf2a-width f))
           (mat (copy-seq (gf2a-rows f)))
           (rank 0))
      (dotimes (col w rank)
        (let ((piv nil))
          (loop for r from rank below w
                when (logbitp col (svref mat r))
                do (setq piv r) (return))
          (when piv
            (let ((tmp (svref mat rank)))
              (setf (svref mat rank) (svref mat piv)
                    (svref mat piv) tmp))
            (let ((prow (svref mat rank)))
              (loop for r from (1+ rank) below w
                    when (logbitp col (svref mat r))
                    do (setf (svref mat r) (logxor (svref mat r) prow))))
            (incf rank))))))

  (defun gf2-affine-invert (f)
    "Exact inverse F^-1 of W-bit GF(2) affine map F via Gauss-Jordan elimination, or NIL if singular."
    (let* ((w (gf2a-width f))
           (mat (copy-seq (gf2a-rows f)))
           (inv (make-array w :initial-element 0)))
      (dotimes (i w) (setf (svref inv i) (ash 1 i)))
      (dotimes (col w)
        (let ((piv nil))
          (loop for r from col below w
                when (logbitp col (svref mat r))
                do (setq piv r) (return))
          (unless piv (return-from gf2-affine-invert nil))
          (when (/= piv col)
            (let ((tm (svref mat col)) (ti (svref inv col)))
              (setf (svref mat col) (svref mat piv) (svref mat piv) tm
                    (svref inv col) (svref inv piv) (svref inv piv) ti)))
          (let ((pm (svref mat col)) (pi-row (svref inv col)))
            (dotimes (r w)
              (when (and (/= r col) (logbitp col (svref mat r)))
                (setf (svref mat r) (logxor (svref mat r) pm)
                      (svref inv r) (logxor (svref inv r) pi-row)))))))
      ;; F^-1(y) = A^-1 y XOR (A^-1 b)
      (let* ((lin-inv (make-gf2-affine :width w :rows inv :bias 0))
             (inv-bias (gf2-affine-eval lin-inv (gf2a-bias f))))
        (make-gf2-affine :width w :rows inv :bias inv-bias))))

  (defun gf2-affine-diagonals (f)
    "Decompose matrix A of F into non-zero shift diagonals: alist of (shift . dst-mask)
     where output bit i reads input bit (i - shift) iff bit i of dst-mask is 1."
    (let* ((w (gf2a-width f))
           (rows (gf2a-rows f))
           (ht (make-hash-table :test 'eql))
           (out nil))
      (dotimes (i w)
        (let ((ri (svref rows i)))
          (loop while (/= ri 0) do
            (let* ((lsb (logand ri (- ri)))
                   (j (1- (integer-length lsb)))
                   (d (- i j)))
              (setf (gethash d ht) (logior (or (gethash d ht) 0) (ash 1 i)))
              (setq ri (logxor ri lsb))))))
      (maphash (lambda (d mask) (push (cons d mask) out)) ht)
      (sort out #'< :key #'car)))

  (defun gf2-affine-from-expr (expr var width)
    "Extract exact W-bit GF(2) affine map for EXPR over indeterminate VAR, or NIL if non-linear."
    (let ((m (gf2-mask width)))
      (labels
          ((parse (e)
             (cond
               ((integerp e) (gf2-affine-const width e))
               ((equal e var) (gf2-affine-identity width))
               ((atom e) nil)
               ((eq (car e) 'wrap)
                (let ((w2 (second e)) (inner (parse (third e))))
                  (when (and inner (integerp w2) (> w2 0))
                    (if (>= w2 width) inner (gf2-affine-and-const inner (gf2-mask w2))))))
               ((eq (car e) 'lognot)
                (let ((inner (parse (second e))))
                  (and inner (gf2-affine-not inner))))
               ((eq (car e) 'logxor)
                (let ((acc (gf2-affine-zero width)))
                  (dolist (a (cdr e) acc)
                    (let ((p (parse a)))
                      (unless p (return nil))
                      (setq acc (gf2-affine-xor acc p))))))
               ((eq (car e) 'logand)
                (let ((mask m) (non-const nil))
                  (dolist (a (cdr e))
                    (if (integerp a)
                        (setq mask (logand mask (logand a m)))
                        (push a non-const)))
                  (cond
                    ((null non-const) (gf2-affine-const width mask))
                    ((= (length non-const) 1)
                     (let ((p (parse (first non-const))))
                       (and p (gf2-affine-and-const p mask))))
                    (t nil))))
               ((eq (car e) 'logior)
                ;; Exact when operands are pairwise bit-disjoint (or constant 1-bits over known-0 bits).
                (let ((acc (gf2-affine-zero width)))
                  (dolist (a (cdr e) acc)
                    (let ((p (parse a)))
                      (unless (and p (gf2-affine-disjoint-p acc p))
                        (return nil))
                      (setq acc (gf2-affine-xor acc p))))))
               ((and (eq (car e) 'ash) (= (length e) 3) (integerp (third e)))
                (let ((inner (parse (second e)))
                      (k (third e)))
                  (and inner (gf2-affine-compose (gf2-affine-shift width k) inner))))
               ((and (eq (car e) 'rotl) (= (length e) 4) (eql (second e) width) (integerp (fourth e)))
                (let ((inner (parse (third e))))
                  (and inner (gf2-affine-compose (gf2-affine-rotl width (fourth e)) inner))))
               ((and (eq (car e) 'rotr) (= (length e) 4) (eql (second e) width) (integerp (fourth e)))
                (let ((inner (parse (third e))))
                  (and inner (gf2-affine-compose (gf2-affine-rotr width (fourth e)) inner))))
               ((and (eq (car e) 'bswap) (= (length e) 3) (eql (second e) width))
                (let ((inner (parse (third e))))
                  (and inner (gf2-affine-compose (gf2-affine-bswap width) inner))))
               ((and (eq (car e) 'bit-field) (= (length e) 4)
                     (integerp (third e)) (integerp (fourth e)))
                (let ((inner (parse (second e)))
                      (pos (third e)) (bw (fourth e)))
                  (when (and inner (>= pos 0) (> bw 0))
                    (gf2-affine-and-const
                     (gf2-affine-compose (gf2-affine-shift width (- pos)) inner)
                     (gf2-mask (min bw width))))))
               ((and (eq (car e) 'bit-at) (= (length e) 3) (integerp (third e)))
                (let ((inner (parse (second e))) (pos (third e)))
                  (when (and inner (>= pos 0) (< pos width))
                    (gf2-affine-and-const
                     (gf2-affine-compose (gf2-affine-shift width (- pos)) inner)
                     1))))
               ((and (eq (car e) 'ldb) (= (length e) 3)
                     (consp (second e)) (eq (car (second e)) 'byte)
                     (integerp (second (second e))) (integerp (third (second e))))
                (let ((bw (second (second e)))
                      (pos (third (second e)))
                      (inner (parse (third e))))
                  (when (and inner (>= pos 0) (> bw 0))
                    (gf2-affine-and-const
                     (gf2-affine-compose (gf2-affine-shift width (- pos)) inner)
                     (gf2-mask (min bw width))))))
               ((and (eq (car e) 'clmul) (= (length e) 3))
                (cond
                  ((integerp (second e))
                   (let ((inner (parse (third e))))
                     (and inner (gf2-affine-compose (gf2-affine-clmul-const width (second e)) inner))))
                  ((integerp (third e))
                   (let ((inner (parse (second e))))
                     (and inner (gf2-affine-compose (gf2-affine-clmul-const width (third e)) inner))))
                  (t nil)))
               (t nil))))
        (parse expr))))

  (defun gf2-affine-to-ir (f var)
    "Lower GF(2) affine map F over VAR into compact canonical core IR (always proved exact)."
    (let* ((w (gf2a-width f))
           (m (gf2-mask w))
           (bias (gf2a-bias f))
           (diags (gf2-affine-diagonals f)))
      (cond
        ;; Constant
        ((null diags) bias)
        ;; Identity or complement or pure mask
        ((and (= (length diags) 1) (= (caar diags) 0))
         (let* ((dm (cdar diags))
                (base (if (= dm m) var `(logand ,var ,dm))))
           (cond
             ((= bias 0) base)
             ((and (= dm m) (= bias m)) `(wrap ,w (lognot ,var)))
             (t `(logxor ,base ,bias)))))
        ;; Exact bswap (optionally + bias)
        ((and (= (mod w 8) 0) (> w 8)
              (gf2-affine-equal-p (make-gf2-affine :width w :rows (gf2a-rows f) :bias 0)
                                  (gf2-affine-bswap w)))
         (let ((core-ir `(bswap ,w ,var)))
           (if (= bias 0) core-ir `(logxor ,core-ir ,bias))))
        ;; Combine complementary shift diagonals (d, d - w) into rotates when full-width
        (t
         (let ((terms nil)
               (used (make-hash-table :test 'eql))
               (diag-ht (make-hash-table :test 'eql)))
           (dolist (p diags) (setf (gethash (car p) diag-ht) (cdr p)))
           (dolist (p diags)
             (let ((d (car p)) (dm (cdr p)))
               (unless (gethash d used)
                 (let* ((partner (if (> d 0) (- d w) (+ d w)))
                        (pm (and (/= d 0) (gethash partner diag-ht))))
                   (cond
                     ;; Complementary full-width pair -> single ROTL!
                     ((and pm (= (logior dm pm) m) (= (logand dm pm) 0))
                      (setf (gethash d used) t (gethash partner used) t)
                      (let ((rot (mod d w)))
                        (push `(rotl ,w ,var ,rot) terms)))
                     ;; Single shift diagonal
                     (t
                      (setf (gethash d used) t)
                      (let* ((full-dst (if (>= d 0)
                                           (logand (ash m d) m)
                                           (ash m d)))
                             (sh-ir (cond
                                      ((= d 0) var)
                                      ((> d 0) `(wrap ,w (ash ,var ,d)))
                                      (t `(ash (wrap ,w ,var) ,d)))))
                        (push (if (= dm full-dst) sh-ir `(logand ,sh-ir ,dm)) terms))))))))
           (setq terms (nreverse terms))
           (when (/= bias 0)
             (setq terms (append terms (list bias))))
           (cond
             ((null terms) 0)
             ((= (length terms) 1) (first terms))
             (t (cons 'logxor terms))))))))

  (defun ucas-gf2-equiv-p (e1 e2 var width)
    "Exact decision procedure proving whether E1 and E2 define the same W-bit GF(2) affine map."
    (let ((f1 (gf2-affine-from-expr e1 var width))
          (f2 (gf2-affine-from-expr e2 var width)))
      (and f1 f2 (gf2-affine-equal-p f1 f2))))

  (defun ucas-gf2-simplify (expr var width)
    "Simplify W-bit GF(2) affine expression EXPR over VAR if strictly fewer ops (always proved exact)."
    (let ((f (gf2-affine-from-expr expr var width)))
      (when f
        (let* ((cand (gf2-affine-to-ir f var))
               (check (gf2-affine-from-expr cand var width)))
          (when (and check (gf2-affine-equal-p f check)
                     (< (ucas-expr-ops cand) (ucas-expr-ops expr)))
            cand)))))

  ;;; ============================================================================
  ;;; 2. WORM (write-once-read-many) constant tables & lookup optimization
  ;;; ============================================================================
  ;;; Proves a table is written at most once per index prior to any read (or sealed),
  ;;; shrinks periodic/palindromic WORM tables, and promotes lookups via core:consttab.

  (defstruct (worm-table (:conc-name wt-))
    (id nil)
    (len 0 :type integer)
    (status :open)            ; :open | :worm | :mutable
    (values #() :type simple-vector)
    (written #() :type simple-vector)
    (reads 0 :type integer)
    (writes 0 :type integer)
    (violation nil))

  (defun ucas-worm-analyze (ops &key (default 0))
    "Analyze an operation trace OPS of:
       (:init id len [default])
       (:write id idx val)
       (:read id idx)
       (:seal id)
     Returns an alist of (id . worm-table) with proven :worm or rejected :mutable status."
    (let ((tabs (make-hash-table :test 'equal))
          (order nil)
          (step 0))
      (labels ((mark-mut (wt reason)
                 (unless (eq (wt-status wt) :mutable)
                   (setf (wt-status wt) :mutable
                         (wt-violation wt) (list reason step)))))
        (dolist (op ops)
          (incf step)
          (let ((tag (first op)) (id (second op)))
            (case tag
              (:init
               (let* ((len (third op))
                      (def (if (cdddr op) (fourth op) default))
                      (wt (make-worm-table
                           :id id :len len :status :open
                           :values (make-array len :initial-element def)
                           :written (make-array len :initial-element 0))))
                 (setf (gethash id tabs) wt)
                 (push id order)))
              (:seal
               (let ((wt (gethash id tabs)))
                 (when (and wt (eq (wt-status wt) :open))
                   (setf (wt-status wt) :worm))))
              (:write
               (let ((wt (gethash id tabs))
                     (idx (third op))
                     (val (fourth op)))
                 (when wt
                   (incf (wt-writes wt))
                   (cond
                     ((eq (wt-status wt) :worm)
                      (mark-mut wt (if (> (wt-reads wt) 0) :write-after-read :write-after-seal)))
                     ((not (and (integerp idx) (integerp val)))
                      (mark-mut wt :non-const-write))
                     ((or (< idx 0) (>= idx (wt-len wt)))
                      (mark-mut wt :oob-write))
                     ((and (= (svref (wt-written wt) idx) 1)
                           (/= (svref (wt-values wt) idx) val))
                      (mark-mut wt :overwrite-conflict))
                     (t
                      (setf (svref (wt-values wt) idx) val
                            (svref (wt-written wt) idx) 1))))))
              (:read
               (let ((wt (gethash id tabs)))
                 (when wt
                   (incf (wt-reads wt))
                   (when (eq (wt-status wt) :open)
                     (setf (wt-status wt) :worm)))))))))
      ;; Any table that remained :open with writes and no violation is promotable as :worm too.
      (let ((res nil))
        (dolist (id (nreverse order) (nreverse res))
          (let ((wt (gethash id tabs)))
            (when (eq (wt-status wt) :open)
              (setf (wt-status wt) :worm))
            (push (cons id wt) res))))))

  (defun ucas-worm-period (vec)
    "Smallest power-of-2 period P dividing N = (length VEC) such that VEC[i] == VEC[i mod P]
     for all 0 <= i < N (returns N when aperiodic)."
    (let ((n (length vec)))
      (if (not (ucas-pow2-p n))
          n
          (loop for p = 1 then (ash p 1)
                while (< p n)
                when (loop for i from p below n
                           always (= (svref vec i) (svref vec (logand i (1- p)))))
                return p
                finally (return n)))))

  (defun ucas-worm-palindrome-p (vec)
    "True when N >= 4 is even and VEC[N - 1 - i] == VEC[i] for all i."
    (let ((n (length vec)))
      (and (>= n 4) (evenp n)
           (loop for i below (floor n 2)
                 always (= (svref vec i) (svref vec (- n 1 i)))))))

  (defun ucas-worm-eval-ir (ir var val)
    "Evaluate promoted WORM lookup IR over VAR=VAL (delegates to consttab-eval-ir + if/=)."
    (labels ((ev (e)
               (cond
                 ((integerp e) e)
                 ((equal e var) val)
                 ((and (consp e) (eq (car e) 'if))
                  (if (ev (second e)) (ev (third e)) (ev (fourth e))))
                 ((and (consp e) (eq (car e) '=))
                  (= (ev (second e)) (ev (third e))))
                 ((and (consp e) (eq (car e) '<))
                  (< (ev (second e)) (ev (third e))))
                 ((and (consp e) (eq (car e) 'logand))
                  (apply #'logand (mapcar #'ev (cdr e))))
                 ((and (consp e) (eq (car e) '-))
                  (if (= (length e) 2) (- (ev (second e))) (- (ev (second e)) (ev (third e)))))
                 (t (consttab-eval-ir e var val)))))
      (ev ir)))

  (defun ucas-worm-verify (ir var vec)
    (dotimes (i (length vec) t)
      (unless (= (ucas-worm-eval-ir ir var i) (svref vec i))
        (return nil))))

  (defun ucas-worm-promote (wt &key (index-expr 'x) model (width 64))
    "Synthesize and verify the cheapest lookup lowering for proved WORM table WT.
     Returns NIL if WT is not proved :worm, else a verified promotion plan plist."
    (unless (and (worm-table-p wt) (eq (wt-status wt) :worm) (> (wt-len wt) 0))
      (return-from ucas-worm-promote nil))
    (let* ((vec (wt-values wt))
           (n (wt-len wt))
           (mkey (if (cost-model-p model)
                     (intern (string-upcase (costm-name model)) :keyword)
                     model))
           (period (ucas-worm-period vec))
           (eff-vec (if (< period n)
                        (let ((v (make-array period)))
                          (dotimes (i period v) (setf (svref v i) (svref vec i))))
                        vec))
           (eff-idx (if (< period n)
                        (if (= period 1) 0 `(logand ,index-expr ,(1- period)))
                        index-expr))
           (base-plan (consttab-synthesize vec index-expr :model mkey :target-bits width))
           (best-ir (getf base-plan :ir))
           (best-strat (getf base-plan :strategy))
           (best-cost (float (getf base-plan :cost) 1.0d0))
           (table-load-cost (float (or (getf base-plan :baseline-cost) best-cost) 1.0d0)))
      ;; Candidate A: periodic reduction (shrinks N -> period, e.g. 64 -> 8)
      (when (< period n)
        (let* ((p-plan (consttab-synthesize eff-vec eff-idx :model mkey :target-bits width))
               (p-cost (+ (float (getf p-plan :cost) 1.0d0) (if (= period 1) 0.0d0 1.0d0)))
               (p-ir (getf p-plan :ir)))
          (when (and (< (+ p-cost +ucas-eps+) best-cost)
                     (ucas-worm-verify p-ir index-expr vec))
            (setq best-ir p-ir
                  best-strat (list :periodic period (getf p-plan :strategy))
                  best-cost p-cost))))
      ;; Candidate B: sparse single-exception from a constant majority value (<= 1 exception)
      (let ((counts (make-hash-table :test 'eql))
            (maj-val (svref vec 0)) (maj-cnt 0))
        (dotimes (i n)
          (let ((c (1+ (or (gethash (svref vec i) counts) 0))))
            (setf (gethash (svref vec i) counts) c)
            (when (> c maj-cnt) (setq maj-cnt c maj-val (svref vec i)))))
        (when (= (- n maj-cnt) 1)
          (let* ((exc-i (loop for i below n when (/= (svref vec i) maj-val) return i))
                 (exc-v (svref vec exc-i))
                 (cand-ir `(if (= ,index-expr ,exc-i) ,exc-v ,maj-val))
                 (cand-cost 2.0d0))
            (when (and (< (+ cand-cost +ucas-eps+) best-cost)
                       (ucas-worm-verify cand-ir index-expr vec))
              (setq best-ir cand-ir
                    best-strat :worm-single-exception
                    best-cost cand-cost)))))
      (let ((ok (ucas-worm-verify best-ir index-expr vec)))
        (unless ok (error "ucas-worm-promote: verification failed for ~S" (wt-id wt)))
        (list :id (wt-id wt)
              :len n
              :period period
              :palindrome-p (ucas-worm-palindrome-p vec)
              :strategy best-strat
              :ir best-ir
              :cost best-cost
              :baseline-cost table-load-cost
              :saved (max 0.0d0 (- table-load-cost best-cost))
              :verified t))))

  (defun ucas-worm-rewrite-ir (expr worm-env &key model (width 64))
    "Rewrite (worm-read TABLE-ID IDX-EXPR) nodes in EXPR using proved WORM promotions from WORM-ENV.
     WORM-ENV is an alist of (id . worm-table) as returned by UCAS-WORM-ANALYZE.
     Returns (values rewritten-expr stats-plist)."
    (let ((promoted 0) (skipped 0) (total-saved 0.0d0))
      (labels ((walk (e)
                 (cond
                   ((or (atom e) (eq (car e) 'quote)) e)
                   ((and (eq (car e) 'worm-read) (= (length e) 3))
                    (let* ((tid (second e))
                           (idx (walk (third e)))
                           (hit (assoc tid worm-env :test #'equal))
                           (wt (and hit (cdr hit))))
                      (if (and wt (eq (wt-status wt) :worm))
                          (let ((plan (ucas-worm-promote wt :index-expr idx :model model :width width)))
                            (if (and plan (not (eq (getf plan :strategy) :table-load)))
                                (progn
                                  (incf promoted)
                                  (incf total-saved (getf plan :saved))
                                  (getf plan :ir))
                                (progn
                                  (incf skipped)
                                  (list 'worm-read tid idx))))
                          (progn
                            (incf skipped)
                            (list 'worm-read tid idx)))))
                   (t (cons (car e) (mapcar #'walk (cdr e)))))))
        (let ((out (walk expr)))
          (values out (list :promoted promoted :skipped skipped :saved-cycles total-saved))))))

  ;;; ============================================================================
  ;;; 3. Partial-const k * n strength reduction (shift-add/sub chains via cost model)
  ;;; ============================================================================
  ;;; Synthesizes exact shift-add/sub chains (trivial, factored, CSD) priced against
  ;;; the target cost model's hardware multiply cost, proving exactness symbolically.

  (defun ucas-mul-cost-profile (&optional model)
    "Extract arch-neutral integer multiply/add/shift costs from MODEL (cost-model, model name, or plist)."
    (let ((cm (cond
                ((cost-model-p model) model)
                ((and model (or (symbolp model) (stringp model)) (not (eq model :generic)))
                 (find-cost-model model nil))
                (t nil))))
      (cond
        ((and (listp model) (keywordp (first model)))
         (list :mul-cost (float (or (getf model :mul-cost) 3.0d0) 1.0d0)
               :add-cost (float (or (getf model :add-cost) 1.0d0) 1.0d0)
               :sub-cost (float (or (getf model :sub-cost) 1.0d0) 1.0d0)
               :shift-cost (float (or (getf model :shift-cost) 1.0d0) 1.0d0)
               :shift-add-cost (float (or (getf model :shift-add-cost) 1.25d0) 1.0d0)
               :max-ops (or (getf model :max-ops) 4)))
        (cm
         (let* ((e-mul (cost-class-entry cm 'mul))
                (e-add (cost-class-entry cm 'alu))
                (e-sh  (cost-class-entry cm 'shift))
                (mul-c (float (if e-mul (max 1.0d0 (cost-lat e-mul)) 3.0d0) 1.0d0))
                (add-c (float (if e-add (max 0.5d0 (cost-lat e-add)) 1.0d0) 1.0d0))
                (sh-c  (float (if e-sh  (max 0.5d0 (cost-lat e-sh))  1.0d0) 1.0d0)))
           (list :mul-cost mul-c :add-cost add-c :sub-cost add-c
                 :shift-cost sh-c :shift-add-cost (+ add-c (* 0.25d0 sh-c)) :max-ops 4)))
        (t
         '(:mul-cost 3.0d0 :add-cost 1.0d0 :sub-cost 1.0d0
           :shift-cost 1.0d0 :shift-add-cost 1.25d0 :max-ops 4)))))

  (defun ucas-mul-csd (k)
    "Exact Canonical Signed Digit (non-adjacent form) of non-negative integer K.
     Returns list of (shift . sign) pairs with sign in {+1, -1} sorted ascending by shift."
    (unless (and (integerp k) (>= k 0))
      (error "ucas-mul-csd: expected non-negative integer, got ~S" k))
    (let ((n k) (s 0) (digits nil))
      (loop while (> n 0) do
        (if (logbitp 0 n)
            (let ((d (- 2 (logand n 3)))) ; +1 if n mod 4 == 1, -1 if n mod 4 == 3
              (push (cons s d) digits)
              (setq n (- n d)))
            nil)
        (setq n (ash n -1) s (1+ s)))
      (nreverse digits)))

  (defun ucas-mul-dag-coeff (expr var)
    "Symbolically evaluate linear expression EXPR as exact integer coefficient C where EXPR == C * VAR.
     Returns NIL if EXPR is non-linear or contains unknown symbols."
    (labels ((ev (e env)
               (cond
                 ((integerp e) (if (= e 0) 0 nil))
                 ((equal e var) 1)
                 ((symbolp e)
                  (let ((hit (assoc e env))) (and hit (cdr hit))))
                 ((atom e) nil)
                 ((eq (car e) 'wrap) (ev (third e) env))
                 ((eq (car e) 'let)
                  (let ((new-env env))
                    (dolist (b (second e))
                      (let ((v (ev (second b) new-env)))
                        (unless v (return-from ev nil))
                        (push (cons (first b) v) new-env)))
                    (ev (car (last (cddr e))) new-env)))
                 ((eq (car e) '+)
                  (let ((sum 0))
                    (dolist (a (cdr e) sum)
                      (let ((v (ev a env)))
                        (unless v (return nil))
                        (incf sum v)))))
                 ((eq (car e) '-)
                  (if (= (length e) 2)
                      (let ((v (ev (second e) env))) (and v (- v)))
                      (let ((a (ev (second e) env)) (b (ev (third e) env)))
                        (and a b (- a b)))))
                 ((and (eq (car e) 'ash) (= (length e) 3) (integerp (third e)) (>= (third e) 0))
                  (let ((v (ev (second e) env)))
                    (and v (ash v (third e)))))
                 ((and (eq (car e) '*) (= (length e) 3))
                  (cond
                    ((integerp (second e))
                     (let ((v (ev (third e) env))) (and v (* (second e) v))))
                    ((integerp (third e))
                     (let ((v (ev (second e) env))) (and v (* (third e) v))))
                    (t nil)))
                 (t nil))))
      (ev expr nil)))

  (defun ucas-mul-eval-ir (expr var val &optional width)
    "Evaluate synthesized integer IR EXPR at VAR=VAL (optionally modulo 2^WIDTH)."
    (labels ((ev (e env)
               (cond
                 ((integerp e) e)
                 ((equal e var) val)
                 ((symbolp e) (cdr (assoc e env)))
                 ((eq (car e) 'wrap) (dioph-mod-2w (ev (third e) env) (second e)))
                 ((eq (car e) 'let)
                  (let ((ne env))
                    (dolist (b (second e))
                      (push (cons (first b) (ev (second b) ne)) ne))
                    (ev (car (last (cddr e))) ne)))
                 ((eq (car e) '+) (apply #'+ (mapcar (lambda (a) (ev a env)) (cdr e))))
                 ((eq (car e) '-)
                  (if (= (length e) 2)
                      (- (ev (second e) env))
                      (- (ev (second e) env) (ev (third e) env))))
                 ((eq (car e) '*) (apply #'* (mapcar (lambda (a) (ev a env)) (cdr e))))
                 ((eq (car e) 'ash) (ash (ev (second e) env) (ev (third e) env)))
                 (t (error "ucas-mul-eval-ir: unsupported ~S" e)))))
      (let ((r (ev expr nil)))
        (if width (dioph-mod-2w r width) r))))

  (defun ucas-mul-price-ir (expr prof)
    "Price a shift-add/sub DAG IR under cost profile PROF (fusing (+ x (ash y s)) as shift-add)."
    (let ((add-c (getf prof :add-cost))
          (sub-c (getf prof :sub-cost))
          (sh-c  (getf prof :shift-cost))
          (sa-c  (getf prof :shift-add-cost)))
      (labels ((cost (e)
                 (cond
                   ((atom e) (values 0.0d0 0))
                   ((eq (car e) 'wrap) (cost (third e)))
                   ((eq (car e) 'let)
                    (let ((tc 0.0d0) (to 0))
                      (dolist (b (second e))
                        (multiple-value-bind (c o) (cost (second b))
                          (incf tc c) (incf to o)))
                      (multiple-value-bind (bc bo) (cost (car (last (cddr e))))
                        (values (+ tc bc) (+ to bo)))))
                   ((and (eq (car e) '+) (= (length e) 3))
                    (let ((a (second e)) (b (third e)))
                      (cond
                        ((and (consp b) (eq (car b) 'ash) (integerp (third b)) (<= 1 (third b) 3))
                         (multiple-value-bind (ca oa) (cost a)
                           (multiple-value-bind (cb ob) (cost (second b))
                             (values (+ ca cb sa-c) (+ oa ob 1)))))
                        ((and (consp a) (eq (car a) 'ash) (integerp (third a)) (<= 1 (third a) 3))
                         (multiple-value-bind (ca oa) (cost (second a))
                           (multiple-value-bind (cb ob) (cost b)
                             (values (+ ca cb sa-c) (+ oa ob 1)))))
                        (t
                         (multiple-value-bind (ca oa) (cost a)
                           (multiple-value-bind (cb ob) (cost b)
                             (values (+ ca cb add-c) (+ oa ob 1))))))))
                   ((and (eq (car e) '-) (= (length e) 3))
                    (multiple-value-bind (ca oa) (cost (second e))
                      (multiple-value-bind (cb ob) (cost (third e))
                        (values (+ ca cb sub-c) (+ oa ob 1)))))
                   ((and (eq (car e) '-) (= (length e) 2))
                    (multiple-value-bind (ca oa) (cost (second e))
                      (values (+ ca sub-c) (1+ oa))))
                   ((eq (car e) 'ash)
                    (multiple-value-bind (ca oa) (cost (second e))
                      (values (+ ca sh-c) (1+ oa))))
                   (t (values (getf prof :mul-cost) 1)))))
        (cost expr))))

  (defun ucas-mul-wrap-if (ir width)
    (if width `(wrap ,width ,ir) ir))

  (defun ucas-mul-emit-prim-factor (f x)
    "Emit 1-step IR for primitive factor F = 2^p +/- 1 (p >= 1) applied to X, else NIL."
    (cond
      ((= f 1) x)
      ((ucas-pow2-p (1- f)) `(+ (ash ,x ,(ucas-ilog2 (1- f))) ,x))
      ((ucas-pow2-p (1+ f)) `(- (ash ,x ,(ucas-ilog2 (1+ f))) ,x))
      (t nil)))

  (defun ucas-mul-odd-candidates (k-odd var)
    "Generate exact IR candidates for positive odd multiplier K-ODD * VAR."
    (let ((cands nil))
      (when (= k-odd 1)
        (return-from ucas-mul-odd-candidates (list (cons :identity var))))
      ;; 1. Single primitive factor 2^p +/- 1 (3, 5, 7, 9, 15, 17, 31, 33, 63, 65, 127, 255...)
      (let ((p1 (ucas-mul-emit-prim-factor k-odd var)))
        (when p1 (push (cons :shift-add-1 p1) cands)))
      ;; 2. 2-step factored chain: k = f1 * f2 (e.g. 15=3*5, 25=5*5, 27=3*9, 45=5*9, 81=9*9, 135=9*15)
      (dolist (f1 '(3 5 7 9 15 17 31 33 63 65 127 129 255 257))
        (when (and (> k-odd f1) (= (mod k-odd f1) 0))
          (let* ((f2 (floor k-odd f1))
                 (step1 (ucas-mul-emit-prim-factor f1 var))
                 (step2 (ucas-mul-emit-prim-factor f2 't1)))
            (when (and step1 step2)
              (push (cons :factored-2 `(let ((t1 ,step1)) ,step2)) cands)))))
      ;; 3. 2-step affine-factored chain: k = f1 * 2^s +/- 1 (e.g. 11=5*2+1, 13=3*4+1, 19=9*2+1, 21=5*4+1)
      (dolist (f1 '(3 5 7 9 15 17 31 33))
        (loop for s from 1 to 12 do
          (let ((base (ash f1 s)))
            (when (= (1+ base) k-odd)
              (push (cons :factored-aff
                          `(let ((t1 ,(ucas-mul-emit-prim-factor f1 var)))
                             (+ (ash t1 ,s) ,var)))
                    cands))
            (when (= (1- base) k-odd)
              (push (cons :factored-aff
                          `(let ((t1 ,(ucas-mul-emit-prim-factor f1 var)))
                             (- (ash t1 ,s) ,var)))
                    cands)))))
      ;; 4. 3-step factored chain: k = f1 * f2 * f3 (e.g. 75=3*5*5, 135=3*5*9, 225=5*5*9)
      (dolist (f1 '(3 5 7 9))
        (when (and (> k-odd f1) (= (mod k-odd f1) 0))
          (let ((rem1 (floor k-odd f1)))
            (dolist (f2 '(3 5 7 9 15 17))
              (when (and (> rem1 f2) (= (mod rem1 f2) 0))
                (let* ((f3 (floor rem1 f2))
                       (s1 (ucas-mul-emit-prim-factor f1 var))
                       (s2 (ucas-mul-emit-prim-factor f2 't1))
                       (s3 (ucas-mul-emit-prim-factor f3 't2)))
                  (when (and s1 s2 s3)
                    (push (cons :factored-3 `(let ((t1 ,s1)) (let ((t2 ,s2)) ,s3))) cands))))))))
      ;; 5. Exact CSD (Canonical Signed Digit) chain
      (let ((digits (ucas-mul-csd k-odd)))
        (when (<= (length digits) 5)
          ;; Build from highest positive digit downwards
          (let* ((rev (reverse digits))
                 (first-d (first rev))
                 (acc (if (= (car first-d) 0) var `(ash ,var ,(car first-d)))))
            (dolist (d (rest rev))
              (let ((term (if (= (car d) 0) var `(ash ,var ,(car d)))))
                (setq acc (if (> (cdr d) 0) `(+ ,acc ,term) `(- ,acc ,term)))))
            (push (cons :csd acc) cands))))
      cands))

  (defun ucas-synth-const-mul (k var &key width profile (max-ops nil))
    "Synthesize minimum-cost proved shift-add/sub IR for K * VAR under PROFILE.
     Only reduces when strictly cheaper than hardware multiply (:mul-cost) and ops <= max-ops."
    (let* ((prof (ucas-mul-cost-profile profile))
           (mul-cost (getf prof :mul-cost))
           (op-cap (or max-ops (getf prof :max-ops) 4))
           (ke (if width (dioph-sext width k) k))
           (fallback-ir (ucas-mul-wrap-if `(* ,k ,var) width)))
      ;; Trivial cases: 0, 1, -1, +/- 2^s
      (case ke
        (0
          (return-from ucas-synth-const-mul
            (list :reduced-p t :ir 0 :ops 0 :cost 0.0d0 :mul-cost mul-cost
                  :saved mul-cost :method :const-zero :verified t)))
        (1
          (return-from ucas-synth-const-mul
            (list :reduced-p t :ir (ucas-mul-wrap-if var width) :ops 0 :cost 0.0d0 :mul-cost mul-cost
                  :saved mul-cost :method :identity :verified t)))
        (-1
          (let ((c (getf prof :sub-cost)))
            (return-from ucas-synth-const-mul
              (list :reduced-p (< (+ c +ucas-eps+) mul-cost)
                    :ir (if (< (+ c +ucas-eps+) mul-cost) (ucas-mul-wrap-if `(- ,var) width) fallback-ir)
                    :ops 1 :cost (min c mul-cost) :mul-cost mul-cost
                    :saved (max 0.0d0 (- mul-cost c)) :method :negate :verified t)))))
      (let* ((neg-p (< ke 0))
             (ak (abs ke))
             (tz 0))
        (loop while (and (> ak 0) (not (logbitp 0 ak))) do
          (setq ak (ash ak -1) tz (1+ tz)))
        (let ((best-ir fallback-ir)
              (best-cost mul-cost)
              (best-ops 1)
              (best-method :mul)
              (reduced nil))
          (dolist (pair (ucas-mul-odd-candidates ak var))
            (let* ((meth (car pair))
                   (raw (cdr pair))
                   (shifted (if (= tz 0) raw `(ash ,raw ,tz)))
                   (signed-ir (if neg-p `(- ,shifted) shifted))
                   (cand (ucas-mul-wrap-if signed-ir width))
                   (sym-c (ucas-mul-dag-coeff cand var))
                   (exact-ok (and sym-c
                                  (if width
                                      (= (dioph-mod-2w sym-c width) (dioph-mod-2w k width))
                                      (= sym-c k)))))
              (when exact-ok
                (multiple-value-bind (c ops) (ucas-mul-price-ir cand prof)
                  (when (and (<= ops op-cap)
                             (< (+ c +ucas-eps+) best-cost))
                    (setq best-ir cand best-cost c best-ops ops
                          best-method meth reduced t))))))
          (list :reduced-p reduced
                :ir best-ir
                :ops best-ops
                :cost best-cost
                :mul-cost mul-cost
                :saved (max 0.0d0 (- mul-cost best-cost))
                :method best-method
                :verified t)))))

  (defun ucas-mul-rewrite (expr &key width profile)
    "Rewrite constant & partial-const multiplications in EXPR using cost-gated shift-add/sub chains."
    (labels ((extract-lin (e)
               ;; Match (* k x) or (* x k) -> (values k x); plain x -> (values 1 x)
               (cond
                 ((and (consp e) (eq (car e) '*) (= (length e) 3) (integerp (second e)))
                  (values (second e) (third e)))
                 ((and (consp e) (eq (car e) '*) (= (length e) 3) (integerp (third e)))
                  (values (third e) (second e)))
                 (t (values 1 e))))
             (do-mul (k x w)
               (cond
                 ;; Partial-const fold: (* k (+ x c)) -> (+ <k*x> (* k c))
                 ((and (consp x) (eq (car x) '+) (= (length x) 3) (integerp (third x)))
                  (let* ((plan (ucas-synth-const-mul k (second x) :width w :profile profile))
                         (base (if (getf plan :reduced-p) (getf plan :ir) `(* ,k ,(second x))))
                         (kc (* k (third x)))
                         (sum (if (= kc 0) base `(+ ,base ,kc))))
                    (if w `(wrap ,w ,sum) sum)))
                 ((and (consp x) (eq (car x) '-) (= (length x) 3) (integerp (third x)))
                  (let* ((plan (ucas-synth-const-mul k (second x) :width w :profile profile))
                         (base (if (getf plan :reduced-p) (getf plan :ir) `(* ,k ,(second x))))
                         (kc (* k (third x)))
                         (diff (if (= kc 0) base `(- ,base ,kc))))
                    (if w `(wrap ,w ,diff) diff)))
                 ;; (* k (ash x s)) -> <k*2^s * x>
                 ((and (consp x) (eq (car x) 'ash) (= (length x) 3)
                       (integerp (third x)) (>= (third x) 0))
                  (let ((plan (ucas-synth-const-mul (ash k (third x)) (second x)
                                                    :width w :profile profile)))
                    (if (getf plan :reduced-p) (getf plan :ir) nil)))
                 ;; (* k1 (* k2 x)) -> <(k1*k2) * x>
                 ((and (consp x) (eq (car x) '*) (= (length x) 3) (integerp (second x)))
                  (let ((plan (ucas-synth-const-mul (* k (second x)) (third x)
                                                    :width w :profile profile)))
                    (getf plan :ir)))
                 (t
                  (let ((plan (ucas-synth-const-mul k x :width w :profile profile)))
                    (if (getf plan :reduced-p) (getf plan :ir) nil))))))
      (cond
        ((atom expr) nil)
        ;; (wrap w (* k x))
        ((and (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr))
              (consp (third expr)) (eq (car (third expr)) '*) (= (length (third expr)) 3))
         (let ((w (second expr)) (m (third expr)))
           (cond
             ((integerp (second m)) (do-mul (second m) (third m) w))
             ((integerp (third m))  (do-mul (third m) (second m) w))
             (t nil))))
        ;; (* k x) or (* x k)
        ((and (eq (car expr) '*) (= (length expr) 3))
         (cond
           ((integerp (second expr)) (do-mul (second expr) (third expr) width))
           ((integerp (third expr))  (do-mul (third expr) (second expr) width))
           (t nil)))
        ;; (+ (* k1 x) (* k2 x)) or (- (* k1 x) (* k2 x)) combining like terms!
        ((and (member (car expr) '(+ -)) (= (length expr) 3))
         (multiple-value-bind (k1 x1) (extract-lin (second expr))
           (multiple-value-bind (k2 x2) (extract-lin (third expr))
             (when (and (equal x1 x2) (not (and (= k1 1) (= k2 1) (eq (car expr) '+))))
               (let* ((k-comb (if (eq (car expr) '+) (+ k1 k2) (- k1 k2)))
                      (plan (ucas-synth-const-mul k-comb x1 :width width :profile profile)))
                 (getf plan :ir))))))
        (t nil))))

  ;;; ============================================================================
  ;;; 4. perm-select: lane-permutation + select fusion & butterfly-select lowering
  ;;; ============================================================================
  ;;; Fuses vector selects (VSELECT) with lane permutations (core:lperm) and lowers
  ;;; subgroup/vector lane index maps into cheapest proved broadcast / XOR-exchange /
  ;;; quad-broadcast / XOR+lane-bit-select / general-shuffle sequences.

  (defun ucas-vselect-p (e)
    (and (consp e) (eq (car e) 'vselect) (= (length e) 6)
         (integerp (second e)) (integerp (third e))))

  (defun ucas-perm-select-fuse (expr)
    "Fuse lane-permutation (core:lperm IR) + VSELECT nodes:
       (vselect lane-bits count mask a b)
     Returns simplified/fused IR, or NIL if no fusion applies."
    (cond
      ((atom expr) nil)
      ;; Case 1: (vselect lane-bits n mask a b)
      ((ucas-vselect-p expr)
       (let* ((lb (second expr)) (n (third expr))
              (mask (fourth expr)) (a (fifth expr)) (b (sixth expr))
              (all-ones (1- (ash 1 n))))
         (cond
           ;; Identical arms -> eliminate select
           ((equal a b) a)
           ;; Constant static mask -> fuse with inner lperm nodes into 1 canonical lperm!
           ((integerp mask)
            (let ((m (logand mask all-ones)))
              (cond
                ((= m 0) a)
                ((= m all-ones) b)
                (t
                 (let ((fused (lperm-try-fuse `(vblend ,lb ,n ,m ,a ,b))))
                   (or fused `(vblend ,lb ,n ,m ,a ,b)))))))
           ;; Dynamic mask with identical unary permute on both arms -> hoist permute outside select!
           (t
            (multiple-value-bind (pa ins-a) (lperm-from-ir-node a)
              (multiple-value-bind (pb ins-b) (lperm-from-ir-node b)
                (when (and pa pb (= (length ins-a) 1) (= (length ins-b) 1)
                           (= (lperm-vec-bits pa) (* lb n))
                           (lperm-equal-p pa pb))
                  (lperm-to-ir pa (list `(vselect ,lb ,n ,mask ,(first ins-a) ,(first ins-b)))))))))))
      ;; Case 2: outer unary permute around a VSELECT: (perm (vselect lb n mask a b))
      (t
       (multiple-value-bind (p-out ins-out) (lperm-from-ir-node expr)
         (when (and p-out (= (length ins-out) 1) (ucas-vselect-p (first ins-out)))
           (let* ((sel (first ins-out))
                  (lb (second sel)) (n (third sel))
                  (mask (fourth sel)) (a (fifth sel)) (b (sixth sel))
                  (vbits (* lb n)))
             (when (= (lperm-vec-bits p-out) vbits)
               (cond
                 ;; Static mask inside outer permute -> compose directly via lperm!
                 ((integerp mask)
                  (let* ((blend (lperm-blend lb n (logand mask (1- (ash 1 n)))))
                         (comp (lperm-compose p-out blend))
                         (srcs (lperm-sources comp)))
                    (cond
                      ((null srcs) 0)
                      ((equal srcs '(0))
                       (lperm-to-ir (lperm-remap-sources comp '((0 . 0))) (list a)))
                      ((equal srcs '(1))
                       (lperm-to-ir (lperm-remap-sources comp '((1 . 0))) (list b)))
                      (t (lperm-to-ir comp (list a b))))))
                 ;; Dynamic mask: push P-OUT through VSELECT if it cancels inner permutes on A and B!
                 (t
                  (multiple-value-bind (pa ins-a) (lperm-from-ir-node a)
                    (multiple-value-bind (pb ins-b) (lperm-from-ir-node b)
                      (let* ((p-a (and pa (= (length ins-a) 1) (= (lperm-vec-bits pa) vbits)
                                       (lperm-compose p-out pa)))
                             (p-b (and pb (= (length ins-b) 1) (= (lperm-vec-bits pb) vbits)
                                       (lperm-compose p-out pb)))
                             (a-cancels (and p-a (lperm-identity-p p-a)))
                             (b-cancels (and p-b (lperm-identity-p p-b)))
                             ;; Broadcast mask is invariant under any bijective lane permute!
                             (mask-inv (and (consp mask) (eq (car mask) 'vbroadcast))))
                        (when (and a-cancels b-cancels)
                          (let ((new-mask (if mask-inv mask (lperm-to-ir p-out (list mask)))))
                            `(vselect ,lb ,n ,new-mask ,(first ins-a) ,(first ins-b))))))))))))))))

  (defun ucas-perm-select-profile (&optional model)
    "Arch-neutral subgroup/vector lane-exchange cost profile."
    (let ((cm (cond
                ((cost-model-p model) model)
                ((and model (or (symbolp model) (stringp model)) (not (eq model :generic)))
                 (find-cost-model model nil))
                (t nil))))
      (cond
        ((and (listp model) (keywordp (first model)))
         (list :broadcast-cost (float (or (getf model :broadcast-cost) 1.0d0) 1.0d0)
               :xor-cost       (float (or (getf model :xor-cost) 1.0d0) 1.0d0)
               :quad-cost      (float (or (getf model :quad-cost) 1.0d0) 1.0d0)
               :select-cost    (float (or (getf model :select-cost) 0.5d0) 1.0d0)
               :shuffle-cost   (float (or (getf model :shuffle-cost) 3.5d0) 1.0d0)))
        (cm
         (let* ((e-shuf (cost-class-entry cm 'vperm))
                (e-alu  (cost-class-entry cm 'alu))
                (alu-c  (float (if e-alu (max 0.5d0 (cost-lat e-alu)) 1.0d0) 1.0d0))
                (shuf-c (float (if e-shuf (max 1.5d0 (cost-lat e-shuf)) 3.5d0) 1.0d0)))
           (list :broadcast-cost alu-c :xor-cost alu-c :quad-cost alu-c
                 :select-cost (* 0.5d0 alu-c) :shuffle-cost shuf-c)))
        (t
         '(:broadcast-cost 1.0d0 :xor-cost 1.0d0 :quad-cost 1.0d0
           :select-cost 0.5d0 :shuffle-cost 3.5d0)))))

  (defun ucas-perm-select-eval-plan (plan lane)
    "Evaluate a lowered perm-select PLAN at LANE index -> source lane index."
    (ecase (first plan)
      (:identity lane)
      (:broadcast (second plan))
      (:xor-exchange (logxor lane (second plan)))
      (:quad-broadcast (logior (logand lane (lognot 3)) (second plan)))
      (:xor-bit-select
       ;; (:xor-bit-select bit m0 m1): if (logbitp bit lane) then (xor lane m1) else (xor lane m0)
       (let ((bit (second plan)) (m0 (third plan)) (m1 (fourth plan)))
         (logxor lane (if (logbitp bit lane) m1 m0))))
      (:xor-mask-select
       ;; (:xor-mask-select lane-mask m0 m1): if bit LANE of lane-mask is 1 then (xor lane m1) else (xor lane m0)
       (let ((lm (second plan)) (m0 (third plan)) (m1 (fourth plan)))
         (logxor lane (if (logbitp lane lm) m1 m0))))
      (:const-xor-select
       ;; (:const-xor-select lane-mask xor-m const-lane)
       (let ((lm (second plan)) (xm (third plan)) (cl (fourth plan)))
         (if (logbitp lane lm) cl (logxor lane xm))))
      (:general-shuffle
       (svref (second plan) lane))))

  (defun ucas-perm-select-plan-to-ir (plan)
    "Render a lowered perm-select PLAN as readable arch-neutral lane IR."
    (ecase (first plan)
      (:identity 'lane)
      (:broadcast (second plan))
      (:xor-exchange `(lane-xor lane ,(second plan)))
      (:quad-broadcast `(quad-broadcast lane ,(second plan)))
      (:xor-bit-select
       (let ((b (second plan)) (m0 (third plan)) (m1 (fourth plan)))
         `(if (= (bit-at lane ,b) 1)
              ,(if (= m1 0) 'lane `(lane-xor lane ,m1))
              ,(if (= m0 0) 'lane `(lane-xor lane ,m0)))))
      (:xor-mask-select
       (let ((lm (second plan)) (m0 (third plan)) (m1 (fourth plan)))
         `(if (= (bit-at ,lm lane) 1)
              ,(if (= m1 0) 'lane `(lane-xor lane ,m1))
              ,(if (= m0 0) 'lane `(lane-xor lane ,m0)))))
      (:const-xor-select
       (let ((lm (second plan)) (xm (third plan)) (cl (fourth plan)))
         `(if (= (bit-at ,lm lane) 1)
              ,cl
              ,(if (= xm 0) 'lane `(lane-xor lane ,xm)))))
      (:general-shuffle `(lane-shuffle lane ,(second plan)))))

  (defun ucas-perm-select-lower (lane-map &key profile)
    "Lower an N-lane index map LANE-MAP (sequence of N ints in [0, N-1], N a power of 2)
     into the provably cheapest exchange/select/broadcast/shuffle plan under PROFILE."
    (let* ((n (length lane-map))
           (v (make-array n :initial-element 0)))
      (unless (and (ucas-pow2-p n) (<= n 64))
        (error "ucas-perm-select-lower: lane count ~D must be a power of 2 <= 64" n))
      (if (listp lane-map)
          (let ((i 0))
            (dolist (e lane-map)
              (unless (and (integerp e) (>= e 0) (< e n))
                (error "ucas-perm-select-lower: lane ~S out of [0, ~D)" e n))
              (setf (svref v i) e)
              (incf i)))
          (dotimes (i n)
            (let ((e (aref lane-map i)))
              (unless (and (integerp e) (>= e 0) (< e n))
                (error "ucas-perm-select-lower: lane ~S out of [0, ~D)" e n))
              (setf (svref v i) e))))
      (let* ((prof (ucas-perm-select-profile profile))
             (bcast-c (getf prof :broadcast-cost))
             (xor-c   (getf prof :xor-cost))
             (quad-c  (getf prof :quad-cost))
             (sel-c   (getf prof :select-cost))
             (shuf-c  (getf prof :shuffle-cost))
             (best-plan (list :general-shuffle v))
             (best-cost shuf-c))
        (labels ((verify-and-consider (plan cost)
                   (when (< (+ cost +ucas-eps+) best-cost)
                     (when (loop for i below n
                                 always (= (ucas-perm-select-eval-plan plan i) (svref v i)))
                       (setq best-plan plan best-cost cost)))))
          ;; 1. Identity: f(i) = i (cost 0)
          (verify-and-consider '(:identity) 0.0d0)
          ;; 2. Broadcast: f(i) = c
          (verify-and-consider (list :broadcast (svref v 0)) bcast-c)
          ;; 3. Single XOR butterfly exchange: f(i) = i XOR m
          (let ((m0 (logxor 0 (svref v 0))))
            (verify-and-consider (list :xor-exchange m0) xor-c))
          ;; 4. Quad broadcast: f(i) = (i & ~3) | c (for N >= 4)
          (when (>= n 4)
            (let ((q0 (logand (svref v 0) 3)))
              (verify-and-consider (list :quad-broadcast q0) quad-c)))
          ;; 5. Two-mask XOR + lane-bit select (exact ucas lperm butterfly-select!)
          (let ((masks nil))
            (dotimes (i n)
              (let ((m (logxor i (svref v i))))
                (unless (member m masks) (push m masks))))
            (when (= (length masks) 2)
              (let* ((m0 (second masks)) (m1 (first masks))
                     (nxors (+ (if (= m0 0) 0 1) (if (= m1 0) 0 1)))
                     (cost-bit (+ (* nxors xor-c) sel-c))
                     (nbits (ucas-ilog2 n))
                     (found-bit nil))
                ;; Check if a single lane bit b cleanly separates m0 from m1
                (dotimes (b nbits)
                  (let ((ok01 t) (ok10 t))
                    (dotimes (i n)
                      (let ((mi (logxor i (svref v i)))
                            (bit (logbitp b i)))
                        (unless (= mi (if bit m1 m0)) (setq ok01 nil))
                        (unless (= mi (if bit m0 m1)) (setq ok10 nil))))
                    (when ok01
                      (setq found-bit t)
                      (verify-and-consider (list :xor-bit-select b m0 m1) cost-bit))
                    (when ok10
                      (setq found-bit t)
                      (verify-and-consider (list :xor-bit-select b m1 m0) cost-bit))))
                ;; General 2-mask XOR + lane-mask select
                (unless found-bit
                  (let ((lm 0))
                    (dotimes (i n)
                      (when (= (logxor i (svref v i)) m1)
                        (setq lm (logior lm (ash 1 i)))))
                    (verify-and-consider (list :xor-mask-select lm m0 m1)
                                         (+ (* nxors xor-c) sel-c 0.25d0)))))))
          ;; 6. Constant lane + single XOR/identity select
          (let ((freq (make-hash-table :test 'eql)) (top-c 0) (top-n 0))
            (dotimes (i n)
              (let ((c (1+ (or (gethash (svref v i) freq) 0))))
                (setf (gethash (svref v i) freq) c)
                (when (> c top-n) (setq top-n c top-c (svref v i)))))
            (when (>= top-n 2)
              (let ((rem-masks nil) (lm 0))
                (dotimes (i n)
                  (if (= (svref v i) top-c)
                      (setq lm (logior lm (ash 1 i)))
                      (let ((m (logxor i (svref v i))))
                        (unless (member m rem-masks) (push m rem-masks)))))
                (when (= (length rem-masks) 1)
                  (let* ((xm (first rem-masks))
                         (c (+ bcast-c (if (= xm 0) 0.0d0 xor-c) sel-c)))
                    (verify-and-consider (list :const-xor-select lm xm top-c) c))))))
          (list :kind (first best-plan)
                :plan best-plan
                :ir (ucas-perm-select-plan-to-ir best-plan)
                :cost best-cost
                :baseline-cost shuf-c
                :saved (max 0.0d0 (- shuf-c best-cost))
                :verified (loop for i below n
                                always (= (ucas-perm-select-eval-plan best-plan i) (svref v i))))))))

  ;;; ============================================================================
  ;;; 5. Exact < 2^24 integer representation in f32 (and f16 / f64)
  ;;; ============================================================================
  ;;; IEEE 754 binary32 has 24 bits of significand precision (2^24 = 16777216):
  ;;; every integer in [-2^24, 2^24] is exact in :f32 with zero rounding error.
  ;;; Every transformation below preserves IEEE 754 bit-exactness including -0.0!

  (defun ucas-float-exact-int-limit (fmt)
    "Maximum exact consecutive integer magnitude 2^p representable in IEEE format FMT."
    (case fmt
      (:f16 (ash 1 11))   ; 2048
      (:f32 (ash 1 24))   ; 16777216
      (:f64 (ash 1 53))   ; 9007199254740992
      (t nil)))

  (defun ucas-int-exact-in-float-p (lo hi &optional (fmt :f32))
    "True when every integer in closed interval [LO, HI] is bit-exact in IEEE format FMT."
    (let ((lim (ucas-float-exact-int-limit fmt)))
      (and lim (integerp lo) (integerp hi) (<= lo hi)
           (>= lo (- lim)) (<= hi lim))))

  (defun ucas-int-range-of (expr &optional range-env)
    "Sound closed integer interval (values lo hi) for core IR EXPR under RANGE-ENV
     (alist of (var . (lo . hi)) or (var lo hi)), or (values nil nil) if unbounded."
    (labels
        ((env-hit (e)
           (let ((h (assoc e range-env :test #'equal)))
             (when h
               (let ((v (cdr h)))
                 (cond
                   ((and (consp v) (integerp (car v)) (integerp (cdr v)))
                    (values (car v) (cdr v)))
                   ((and (consp v) (integerp (first v)) (integerp (second v)))
                    (values (first v) (second v)))
                   (t (values nil nil)))))))
         (infer (e)
           (cond
             ((integerp e) (values e e))
             ((atom e) (env-hit e))
             (t
              (multiple-value-bind (elo ehi) (env-hit e)
                (when elo (return-from infer (values elo ehi))))
              (case (car e)
                (wrap
                 (let ((w (second e)))
                   (if (and (integerp w) (> w 0) (<= w 64))
                       (multiple-value-bind (lo hi) (infer (third e))
                         (if (and lo (>= lo 0) (< hi (ash 1 w)))
                             (values lo hi)
                             (values 0 (1- (ash 1 w)))))
                       (values nil nil))))
                (sext
                 (let ((w (second e)))
                   (if (and (integerp w) (> w 0) (<= w 64))
                       (multiple-value-bind (lo hi) (infer (third e))
                         (let ((smin (- (ash 1 (1- w))))
                               (smax (1- (ash 1 (1- w)))))
                           (if (and lo (>= lo smin) (<= hi smax))
                               (values lo hi)
                               (values smin smax))))
                       (values nil nil))))
                (bit-field
                 (let ((w (fourth e)))
                   (if (and (integerp w) (> w 0) (<= w 64))
                       (values 0 (1- (ash 1 w)))
                       (values nil nil))))
                (bit-at (values 0 1))
                (b2i (values 0 1))
                (ldb
                 (if (and (consp (second e)) (eq (car (second e)) 'byte)
                          (integerp (second (second e))) (> (second (second e)) 0)
                          (<= (second (second e)) 64))
                     (values 0 (1- (ash 1 (second (second e)))))
                     (values nil nil)))
                (logand
                 (let ((const-mask nil))
                   (dolist (a (cdr e))
                     (when (and (integerp a) (>= a 0))
                       (setq const-mask (if const-mask (logand const-mask a) a))))
                   (if const-mask (values 0 const-mask) (values nil nil))))
                (saturate
                 (if (and (= (length e) 4) (integerp (second e)) (integerp (third e))
                          (<= (second e) (third e)))
                     (values (second e) (third e))
                     (values nil nil)))
                (sats
                 (let ((w (second e)))
                   (if (and (integerp w) (> w 0) (<= w 64))
                       (values (- (ash 1 (1- w))) (1- (ash 1 (1- w))))
                       (values nil nil))))
                (satu
                 (let ((w (second e)))
                   (if (and (integerp w) (> w 0) (<= w 64))
                       (values 0 (1- (ash 1 w)))
                       (values nil nil))))
                (+
                 (let ((lo 0) (hi 0))
                   (dolist (a (cdr e) (values lo hi))
                     (multiple-value-bind (al ah) (infer a)
                       (unless al (return (values nil nil)))
                       (incf lo al) (incf hi ah)))))
                (-
                 (if (= (length e) 2)
                     (multiple-value-bind (al ah) (infer (second e))
                       (if al (values (- ah) (- al)) (values nil nil)))
                     (multiple-value-bind (al ah) (infer (second e))
                       (multiple-value-bind (bl bh) (infer (third e))
                         (if (and al bl) (values (- al bh) (- ah bl)) (values nil nil))))))
                (*
                 (if (= (length e) 3)
                     (multiple-value-bind (al ah) (infer (second e))
                       (multiple-value-bind (bl bh) (infer (third e))
                         (if (and al bl)
                             (let ((p1 (* al bl)) (p2 (* al bh)) (p3 (* ah bl)) (p4 (* ah bh)))
                               (values (min p1 p2 p3 p4) (max p1 p2 p3 p4)))
                             (values nil nil))))
                     (values nil nil)))
                (ash
                 (if (and (= (length e) 3) (integerp (third e)))
                     (multiple-value-bind (al ah) (infer (second e))
                       (if al
                           (values (ash al (third e)) (ash ah (third e)))
                           (values nil nil)))
                     (values nil nil)))
                (min
                 (if (= (length e) 3)
                     (multiple-value-bind (al ah) (infer (second e))
                       (multiple-value-bind (bl bh) (infer (third e))
                         (if (and al bl) (values (min al bl) (min ah bh)) (values nil nil))))
                     (values nil nil)))
                (max
                 (if (= (length e) 3)
                     (multiple-value-bind (al ah) (infer (second e))
                       (multiple-value-bind (bl bh) (infer (third e))
                         (if (and al bl) (values (max al bl) (max ah bh)) (values nil nil))))
                     (values nil nil)))
                (if
                 (if (= (length e) 4)
                     (multiple-value-bind (tl th) (infer (third e))
                       (multiple-value-bind (el eh) (infer (fourth e))
                         (if (and tl el) (values (min tl el) (max th eh)) (values nil nil))))
                     (values nil nil)))
                (t (values nil nil)))))))
      (infer expr)))

  (defun ucas-int-to-f-parts (e fmt)
    "If E is (int-to-f FMT RM X), return (values X RM), else (values nil nil)."
    (if (and (consp e) (eq (car e) 'int-to-f) (= (length e) 4) (eq (second e) fmt))
        (values (fourth e) (third e))
        (values nil nil)))

  (defun ucas-range-contains-zero-p (lo hi)
    (and (<= lo 0) (>= hi 0)))

  (defun ucas-fadd-no-negzero-p (rm alo ahi blo bhi)
    "True when IEEE fadd(int-to-f(a), int-to-f(b)) under RM can never yield -0.0.
     Under IEEE 754, (+x)+(-x) yields -0.0 ONLY when RM = :rdn and x != 0."
    (or (not (eq rm :rdn))
        (and (>= alo 0) (>= blo 0))
        (and (<= ahi 0) (<= bhi 0))
        (not (ucas-range-contains-zero-p (+ alo blo) (+ ahi bhi)))))

  (defun ucas-fsub-no-negzero-p (rm alo ahi blo bhi)
    "True when IEEE fsub(int-to-f(a), int-to-f(b)) under RM can never yield -0.0."
    (or (not (eq rm :rdn))
        (not (ucas-range-contains-zero-p (- alo bhi) (- ahi blo)))))

  (defun ucas-fmul-no-negzero-p (alo ahi blo bhi)
    "True when IEEE fmul(int-to-f(a), int-to-f(b)) can never yield -0.0
     (i.e. cannot multiply 0 by a negative integer)."
    (or (and (>= alo 0) (>= blo 0))
        (and (not (ucas-range-contains-zero-p alo ahi))
             (not (ucas-range-contains-zero-p blo bhi)))))

  (defun ucas-f32int-rewrite (expr &key range-env (bit-lower nil))
    "Apply bit-exact < 2^24 (f32) / < 2^11 (f16) / < 2^53 (f64) integer-in-float identities
     to EXPR under RANGE-ENV. Returns rewritten IR or NIL."
    (unless (consp expr) (return-from ucas-f32int-rewrite nil))
    (case (car expr)
      ;; 1. Exact round-trip elimination: (fcvt-to-int fmt rm (int-to-f fmt rm2 x) lo hi)
      (fcvt-to-int
       (when (= (length expr) 6)
         (let ((fmt (second expr)) (rm (third expr)) (arg (fourth expr))
               (lo (fifth expr)) (hi (sixth expr)))
           (multiple-value-bind (x xrm) (ucas-int-to-f-parts arg fmt)
             (declare (ignore xrm))
             (cond
               (x
                (multiple-value-bind (xlo xhi) (ucas-int-range-of x range-env)
                  (when (and xlo (ucas-int-exact-in-float-p xlo xhi fmt)
                             (integerp lo) (integerp hi) (<= lo hi))
                    (if (and (>= xlo lo) (<= xhi hi))
                        x
                        `(saturate ,lo ,hi ,x)))))
               ;; Optional exact 2^23 magic-bias lowering for fcvt-to-int :f32 :rne on [-2^22, 2^22-1]
               ((and bit-lower (eq fmt :f32) (eq rm :rne)
                     (integerp lo) (integerp hi)
                     (<= lo (- (ash 1 22))) (>= hi (1- (ash 1 22))))
                (multiple-value-bind (flo fhi) (ucas-int-range-of arg range-env)
                  (when (and flo (>= flo (- (ash 1 22))) (<= fhi (1- (ash 1 22))))
                    `(sext 32 (wrap 32 (- (fadd :f32 :rne ,arg #x4B400000) #x4B400000)))))))))))

      ;; 2. Exact integral rounding no-op: (fround-int fmt rm (int-to-f fmt rm2 x))
      (fround-int
       (when (= (length expr) 4)
         (let ((fmt (second expr)))
           (multiple-value-bind (x xrm) (ucas-int-to-f-parts (fourth expr) fmt)
             (declare (ignore xrm))
             (when x
               (multiple-value-bind (xlo xhi) (ucas-int-range-of x range-env)
                 (when (and xlo (ucas-int-exact-in-float-p xlo xhi fmt))
                   `(int-to-f ,fmt :rne ,x))))))))

      ;; 3. Exact integer addition in float: (fadd fmt rm (int-to-f fmt _ a) (int-to-f fmt _ b))
      (fadd
       (when (= (length expr) 5)
         (let ((fmt (second expr)) (rm (third expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (fourth expr) fmt)
             (multiple-value-bind (b _2) (ucas-int-to-f-parts (fifth expr) fmt)
               (declare (ignore _1 _2))
               (when (and a b)
                 (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                   (multiple-value-bind (blo bhi) (ucas-int-range-of b range-env)
                     (when (and alo blo
                                (ucas-int-exact-in-float-p alo ahi fmt)
                                (ucas-int-exact-in-float-p blo bhi fmt)
                                (ucas-int-exact-in-float-p (+ alo blo) (+ ahi bhi) fmt)
                                (ucas-fadd-no-negzero-p rm alo ahi blo bhi))
                       `(int-to-f ,fmt :rne (+ ,a ,b)))))))))))

      ;; 4. Exact integer subtraction in float
      (fsub
       (when (= (length expr) 5)
         (let ((fmt (second expr)) (rm (third expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (fourth expr) fmt)
             (multiple-value-bind (b _2) (ucas-int-to-f-parts (fifth expr) fmt)
               (declare (ignore _1 _2))
               (when (and a b)
                 (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                   (multiple-value-bind (blo bhi) (ucas-int-range-of b range-env)
                     (when (and alo blo
                                (ucas-int-exact-in-float-p alo ahi fmt)
                                (ucas-int-exact-in-float-p blo bhi fmt)
                                (ucas-int-exact-in-float-p (- alo bhi) (- ahi blo) fmt)
                                (ucas-fsub-no-negzero-p rm alo ahi blo bhi))
                       `(int-to-f ,fmt :rne (- ,a ,b)))))))))))

      ;; 5. Exact integer multiply in float (strict -0.0 guard!)
      (fmul
       (when (= (length expr) 5)
         (let ((fmt (second expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (fourth expr) fmt)
             (multiple-value-bind (b _2) (ucas-int-to-f-parts (fifth expr) fmt)
               (declare (ignore _1 _2))
               (when (and a b)
                 (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                   (multiple-value-bind (blo bhi) (ucas-int-range-of b range-env)
                     (when (and alo blo
                                (ucas-int-exact-in-float-p alo ahi fmt)
                                (ucas-int-exact-in-float-p blo bhi fmt)
                                (ucas-fmul-no-negzero-p alo ahi blo bhi))
                       (let ((p1 (* alo blo)) (p2 (* alo bhi)) (p3 (* ahi blo)) (p4 (* ahi bhi)))
                         (when (ucas-int-exact-in-float-p (min p1 p2 p3 p4) (max p1 p2 p3 p4) fmt)
                           `(int-to-f ,fmt :rne (* ,a ,b)))))))))))))

      ;; 6. Exact integer FMA in float (single rounding: a*b + c only needs to fit in 2^p!)
      (ffma
       (when (= (length expr) 6)
         (let ((fmt (second expr)) (rm (third expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (fourth expr) fmt)
             (multiple-value-bind (b _2) (ucas-int-to-f-parts (fifth expr) fmt)
               (multiple-value-bind (c _3) (ucas-int-to-f-parts (sixth expr) fmt)
                 (declare (ignore _1 _2 _3))
                 (when (and a b c)
                   (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                     (multiple-value-bind (blo bhi) (ucas-int-range-of b range-env)
                       (multiple-value-bind (clo chi) (ucas-int-range-of c range-env)
                         (when (and alo blo clo
                                    (ucas-int-exact-in-float-p alo ahi fmt)
                                    (ucas-int-exact-in-float-p blo bhi fmt)
                                    (ucas-int-exact-in-float-p clo chi fmt)
                                    (ucas-fmul-no-negzero-p alo ahi blo bhi))
                           (let* ((p1 (* alo blo)) (p2 (* alo bhi)) (p3 (* ahi blo)) (p4 (* ahi bhi))
                                  (plo (min p1 p2 p3 p4)) (phi (max p1 p2 p3 p4)))
                             (when (and (ucas-int-exact-in-float-p (+ plo clo) (+ phi chi) fmt)
                                        (ucas-fadd-no-negzero-p rm plo phi clo chi))
                               `(int-to-f ,fmt :rne (+ (* ,a ,b) ,c)))))))))))))))

      ;; 7. Exact integer comparisons through float
      ((feq flt fle)
       (when (= (length expr) 4)
         (let ((fmt (second expr))
               (cmp (case (car expr) (feq '=) (flt '<) (fle '<=))))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (third expr) fmt)
             (multiple-value-bind (b _2) (ucas-int-to-f-parts (fourth expr) fmt)
               (declare (ignore _1 _2))
               (when (and a b)
                 (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                   (multiple-value-bind (blo bhi) (ucas-int-range-of b range-env)
                     (when (and alo blo
                                (ucas-int-exact-in-float-p alo ahi fmt)
                                (ucas-int-exact-in-float-p blo bhi fmt))
                       `(b2i (,cmp ,a ,b)))))))))))

      ;; 8. int-to-f never produces NaN -> funord is always 0
      (funord
       (when (= (length expr) 4)
         (let ((fmt (second expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (third expr) fmt)
             (multiple-value-bind (b _2) (ucas-int-to-f-parts (fourth expr) fmt)
               (declare (ignore _1 _2))
               (when (and a b) 0))))))

      ;; 9. Exact fmin / fmax / fabs / fneg on exact integer floats
      ((fmin fmax)
       (when (= (length expr) 4)
         (let ((fmt (second expr))
               (op (if (eq (car expr) 'fmin) '< '>)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (third expr) fmt)
             (multiple-value-bind (b _2) (ucas-int-to-f-parts (fourth expr) fmt)
               (declare (ignore _1 _2))
               (when (and a b)
                 (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                   (multiple-value-bind (blo bhi) (ucas-int-range-of b range-env)
                     (when (and alo blo
                                (ucas-int-exact-in-float-p alo ahi fmt)
                                (ucas-int-exact-in-float-p blo bhi fmt))
                       `(int-to-f ,fmt :rne (if (,op ,a ,b) ,a ,b)))))))))))

      (fabs
       (when (= (length expr) 3)
         (let ((fmt (second expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (third expr) fmt)
             (declare (ignore _1))
             (when a
               (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                 (when (and alo (ucas-int-exact-in-float-p alo ahi fmt))
                   (if (>= alo 0)
                       `(int-to-f ,fmt :rne ,a)
                       `(int-to-f ,fmt :rne (if (< ,a 0) (- ,a) ,a))))))))))

      (fneg
       (when (= (length expr) 3)
         (let ((fmt (second expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (third expr) fmt)
             (declare (ignore _1))
             (when a
               (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                 ;; Refuse when 0 is in range: fneg(+0.0) = -0.0 != int-to-f(0) = +0.0!
                 (when (and alo (not (ucas-range-contains-zero-p alo ahi))
                            (ucas-int-exact-in-float-p alo ahi fmt))
                   `(int-to-f ,fmt :rne (- ,a)))))))))

      ;; 10. Exact cross-format conversion (fcvt to from rm (int-to-f from _ a))
      (fcvt
       (when (= (length expr) 5)
         (let ((to-fmt (second expr)) (from-fmt (third expr)))
           (multiple-value-bind (a _1) (ucas-int-to-f-parts (fifth expr) from-fmt)
             (declare (ignore _1))
             (when (and a (ucas-float-exact-int-limit to-fmt) (ucas-float-exact-int-limit from-fmt))
               (multiple-value-bind (alo ahi) (ucas-int-range-of a range-env)
                 (when (and alo
                            (ucas-int-exact-in-float-p alo ahi from-fmt)
                            (ucas-int-exact-in-float-p alo ahi to-fmt))
                   `(int-to-f ,to-fmt :rne ,a))))))))

      ;; 11. Optional exact 2^23 magic-bias bit-hack lowering for (int-to-f :f32 rm x)
      (int-to-f
       (when (and bit-lower (= (length expr) 4) (eq (second expr) :f32))
         (let ((x (fourth expr)))
           (multiple-value-bind (lo hi) (ucas-int-range-of x range-env)
             (when lo
               (cond
                 ((and (>= lo 0) (< hi (ash 1 23)))
                  `(fsub :f32 :rne (logior #x4B000000 ,x) #x4B000000))
                 ((and (>= lo (- (ash 1 22))) (< hi (ash 1 22)))
                  `(fsub :f32 :rne (wrap 32 (+ #x4B400000 ,x)) #x4B400000))
                 (t nil)))))))

      (t nil)))

  (defun ucas-f32int-eval-ir (expr env)
    "Bit-exact reference evaluator over core's IEEE float & integer IR for verifying Pass 5 rewrites."
    (labels ((rm-code (rm)
               (if (integerp rm) rm (rounding-form rm)))
             (desc (fmt) (float-desc fmt))
             (ev (e)
               (cond
                 ((integerp e) e)
                 ((symbolp e) (cdr (assoc e env)))
                 ((atom e) e)
                 (t
                  (case (car e)
                    (wrap (dioph-mod-2w (ev (third e)) (second e)))
                    (sext (dioph-sext (second e) (ev (third e))))
                    (bit-field (ldb (byte (fourth e) (third e)) (ev (second e))))
                    (bit-at (ldb (byte 1 (third e)) (ev (second e))))
                    (b2i (if (ev (second e)) 1 0))
                    (saturate (max (second e) (min (third e) (ev (fourth e)))))
                    (logand (apply #'logand (mapcar #'ev (cdr e))))
                    (logior (apply #'logior (mapcar #'ev (cdr e))))
                    (logxor (apply #'logxor (mapcar #'ev (cdr e))))
                    (+ (apply #'+ (mapcar #'ev (cdr e))))
                    (- (if (= (length e) 2) (- (ev (second e))) (- (ev (second e)) (ev (third e)))))
                    (* (apply #'* (mapcar #'ev (cdr e))))
                    (ash (ash (ev (second e)) (ev (third e))))
                    (= (= (ev (second e)) (ev (third e))))
                    (< (< (ev (second e)) (ev (third e))))
                    (<= (<= (ev (second e)) (ev (third e))))
                    (> (> (ev (second e)) (ev (third e))))
                    (>= (>= (ev (second e)) (ev (third e))))
                    (if (if (ev (second e)) (ev (third e)) (ev (fourth e))))
                    (int-to-f
                     (ieee-from-int (desc (second e)) (rm-code (third e)) (ev (fourth e)) 0))
                    (fcvt-to-int
                     (ieee-to-int (desc (second e)) (rm-code (third e)) (ev (fourth e))
                                  (fifth e) (sixth e) 0))
                    (fround-int
                     (ieee-round-int (desc (second e)) (rm-code (third e)) (ev (fourth e)) 0))
                    (fadd
                     (ieee-add (desc (second e)) (rm-code (third e)) (ev (fourth e)) (ev (fifth e)) 0))
                    (fsub
                     (ieee-sub (desc (second e)) (rm-code (third e)) (ev (fourth e)) (ev (fifth e)) 0))
                    (fmul
                     (ieee-mul (desc (second e)) (rm-code (third e)) (ev (fourth e)) (ev (fifth e)) 0))
                    (ffma
                     (ieee-fma (desc (second e)) (rm-code (third e))
                               (ev (fourth e)) (ev (fifth e)) (ev (sixth e)) 0))
                    (feq (ieee-cmp (desc (second e)) (ev (third e)) (ev (fourth e)) 0))
                    (flt (ieee-cmp (desc (second e)) (ev (third e)) (ev (fourth e)) 1))
                    (fle (ieee-cmp (desc (second e)) (ev (third e)) (ev (fourth e)) 2))
                    (funord (ieee-cmp (desc (second e)) (ev (third e)) (ev (fourth e)) 3))
                    (fmin (ieee-minmax (desc (second e)) (ev (third e)) (ev (fourth e)) 0 0 0))
                    (fmax (ieee-minmax (desc (second e)) (ev (third e)) (ev (fourth e)) 1 0 0))
                    (fneg (logxor (ev (third e)) (float-sign-mask (second e))))
                    (fabs (logand (ev (third e)) (float-magnitude-mask (second e))))
                    (fcvt
                     (ieee-cvt (desc (second e)) (desc (third e)) (rm-code (fourth e)) (ev (fifth e)) 0))
                    (t (error "ucas-f32int-eval-ir: unsupported ~S" e)))))))
      (ev expr)))

  ;;; ============================================================================
  ;;; 6. Unified arch-neutral driver & live core:rules integration
  ;;; ============================================================================

  (defun ucas-opt-simplify (expr &key range-env worm-env model mul-profile
                                      gf2-var width (bit-lower nil))
    "Bottom-up fixed-point arch-neutral optimizer combining core-cas-simplify with all
     5 ucas-inspired passes: GF(2) affine matrix rewrites, WORM constant-table promotion,
     cost-gated k*n strength reduction, perm-select fusion, and exact <2^24 f32 int identities."
    (let ((mprof (or mul-profile (and model (ucas-mul-cost-profile model))))
          (cur (if worm-env
                   (nth-value 0 (ucas-worm-rewrite-ir expr worm-env :model model
                                                      :width (or width 64)))
                   expr)))
      (labels ((step-node (x depth)
                 (if (or (not (consp x)) (eq (car x) 'quote) (> depth 16))
                     x
                     (let* ((args (if (eq (car x) 'let)
                                      (cons (mapcar (lambda (b) (list (first b) (step-node (second b) 0)))
                                                    (second x))
                                            (mapcar (lambda (f) (step-node f 0)) (cddr x)))
                                      (mapcar (lambda (a) (step-node a 0)) (cdr x))))
                            (node (cons (car x) args))
                            (next (or (identity-rewrite node)
                                      (ucas-perm-select-fuse node)
                                      (ucas-f32int-rewrite node :range-env range-env :bit-lower bit-lower)
                                      (and gf2-var width (ucas-gf2-simplify node gf2-var width))
                                      (ucas-mul-rewrite node :width width :profile mprof)
                                      (lperm-try-fuse node))))
                       (if (and next (not (equal next node)))
                           (step-node next (1+ depth))
                           node)))))
        (step-node cur 0))))

  ;; Register strictly simplifying, zero-context-needed exact hooks in core:rules:
  ;;   - :ucas-perm-select on VSELECT (static-mask fusion, identical-arm & common-permute hoisting)
  ;;   - :ucas-f32int on FCVT-TO-INT / FROUND-INT / FUNORD (exact round-trip/rounding/NaN-free
  ;;     identities when bounds are directly provable from syntax, e.g. wrap/sext/bit-field)
  (defun ucas-rules-f32int-hook (expr)
    (ucas-f32int-rewrite expr :range-env nil :bit-lower nil))

  (register-identity-rewrite-hook :ucas-perm-select '(vselect) #'ucas-perm-select-fuse)
  (register-identity-rewrite-hook :ucas-f32int '(fcvt-to-int fround-int funord) #'ucas-rules-f32int-hook))

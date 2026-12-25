;;;; symreg.lisp - general architecture-independent symbolic regression engine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Discovers compact, interpretable core S-expression formulas from numerical
;;;; sample points (latency, throughput, power, cache/memory, or analytical
;;;; relationships across any architecture without naming any ISA or host).
;;;;
;;;; Core capabilities:
;;;;   1. Rich expression grammar over core arithmetic/bit/cost primitives:
;;;;      +, -, *, /, min, max, log2, ash, sq, sqrt, abs, neg, hinge (piecewise
;;;;      linear max(0, x - k)), powers, and affine combinations.
;;;;   2. Algebraic canonicalization, constant folding, commutative sorting,
;;;;      and structural deduplication modulo tunable constant slots.
;;;;   3. Hybrid constant optimization: exact ridge-stabilized OLS for linear
;;;;      and affine bases, damped Gauss-Newton / Levenberg-Marquardt for smooth
;;;;      nonlinear parameters, and AdamW (adamw.lisp) for non-smooth / global
;;;;      warm-starts (hinge/min/max knots).
;;;;   4. Multi-stage deterministic structural search (sparse feature library
;;;;      + enumerative beam + seeded evolutionary search) with exact Pareto
;;;;      front extraction (accuracy vs MDL / complexity).
;;;;   5. Clean core S-expression emission + static-subset C99-lowerable RPN
;;;;      runtime evaluator (SYMREG-RT-PROG, SYMREG-RT-EVAL) so discovered
;;;;      formulas can also execute at runtime with zero allocation.

(in-package :core)

;;; ---- Static-subset runtime bytecode evaluator (C99-lowerable) --------------

(defconstant +sr-max-ops+ 64 "Maximum RPN instructions in a static-subset SYMREG-RT-PROG.")
(defconstant +sr-max-consts+ 32 "Maximum double-float constants in a SYMREG-RT-PROG.")
(defconstant +sr-max-stack+ 32 "Maximum evaluation stack depth in SYMREG-RT-EVAL.")

(defconstant +sr-op-const+ 1 "Push consts[arg].")
(defconstant +sr-op-var+   2 "Push vars[arg].")
(defconstant +sr-op-add+   3 "Pop b, a; push a + b.")
(defconstant +sr-op-sub+   4 "Pop b, a; push a - b.")
(defconstant +sr-op-mul+   5 "Pop b, a; push a * b.")
(defconstant +sr-op-div+   6 "Pop b, a; push a / b (safe 0 when |b| < 1e-12).")
(defconstant +sr-op-min+   7 "Pop b, a; push min(a, b).")
(defconstant +sr-op-max+   8 "Pop b, a; push max(a, b).")
(defconstant +sr-op-neg+   9 "Pop a; push -a.")
(defconstant +sr-op-abs+  10 "Pop a; push |a|.")
(defconstant +sr-op-sq+   11 "Pop a; push a * a.")
(defconstant +sr-op-sqrt+ 12 "Pop a; push sqrt(max(0, a)).")
(defconstant +sr-op-log2+ 13 "Pop a; push log2(max(1e-12, a)).")
(defconstant +sr-op-ash+  14 "Pop b, a; push a * 2^b.")
(defconstant +sr-op-hinge+ 15 "Pop k, x; push max(0, x - k).")
(defconstant +sr-op-pow+  16 "Pop b, a; push a^b.")

(defstruct (symreg-rt-prog (:conc-name srp-))
  "Zero-allocation RPN bytecode program for evaluating a discovered formula at runtime."
  (nops 0 :type u32)
  (nconsts 0 :type u32)
  (nvars 0 :type u32)
  (code (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (64)))
  (arg (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0)
       :type (simple-array (unsigned-byte 8) (64)))
  (consts (make-array 32 :element-type 'double-float :initial-element 0.0d0)
          :type (simple-array double-float (32))))

(defun symreg-rt-eval (prog vars)
  "Evaluate compiled symbolic formula PROG on variable vector VARS (static subset, C99-lowerable)."
  (declare (type symreg-rt-prog prog)
           (type (simple-array double-float (32)) vars))
  (let ((stk (make-array 32 :element-type 'double-float :initial-element 0.0d0))
        (code (srp-code prog))
        (arg (srp-arg prog))
        (consts (srp-consts prog))
        (nops (srp-nops prog))
        (sp 0)
        (pc 0))
    (declare (type (simple-array double-float (32)) stk consts)
             (type (simple-array (unsigned-byte 8) (64)) code arg)
             (type u32 nops sp pc))
    (loop while (< pc nops) do
      (let ((op (aref code pc))
            (a (aref arg pc)))
        (declare (type u8 op a))
        (cond
          ((= op +sr-op-const+)
           (when (< sp +sr-max-stack+)
             (setf (aref stk sp) (aref consts a))
             (setq sp (+ sp 1))))
          ((= op +sr-op-var+)
           (when (< sp +sr-max-stack+)
             (setf (aref stk sp) (aref vars a))
             (setq sp (+ sp 1))))
          ((= op +sr-op-add+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (setf (aref stk (- sp 1)) (+ (aref stk (- sp 1)) (aref stk sp)))))
          ((= op +sr-op-sub+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (setf (aref stk (- sp 1)) (- (aref stk (- sp 1)) (aref stk sp)))))
          ((= op +sr-op-mul+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (setf (aref stk (- sp 1)) (* (aref stk (- sp 1)) (aref stk sp)))))
          ((= op +sr-op-div+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (let ((den (aref stk sp)))
               (declare (type f64 den))
               (setf (aref stk (- sp 1))
                     (if (< (abs den) 1.0d-12) 0.0d0 (/ (aref stk (- sp 1)) den))))))
          ((= op +sr-op-min+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (let ((x (aref stk (- sp 1))) (y (aref stk sp)))
               (declare (type f64 x y))
               (setf (aref stk (- sp 1)) (if (< x y) x y)))))
          ((= op +sr-op-max+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (let ((x (aref stk (- sp 1))) (y (aref stk sp)))
               (declare (type f64 x y))
               (setf (aref stk (- sp 1)) (if (> x y) x y)))))
          ((= op +sr-op-neg+)
           (when (>= sp 1)
             (setf (aref stk (- sp 1)) (- (aref stk (- sp 1))))))
          ((= op +sr-op-abs+)
           (when (>= sp 1)
             (setf (aref stk (- sp 1)) (abs (aref stk (- sp 1))))))
          ((= op +sr-op-sq+)
           (when (>= sp 1)
             (let ((x (aref stk (- sp 1))))
               (declare (type f64 x))
               (setf (aref stk (- sp 1)) (* x x)))))
          ((= op +sr-op-sqrt+)
           (when (>= sp 1)
             (let ((x (aref stk (- sp 1))))
               (declare (type f64 x))
               (setf (aref stk (- sp 1)) (if (> x 0.0d0) (sqrt x) 0.0d0)))))
          ((= op +sr-op-log2+)
           (when (>= sp 1)
             (let ((x (aref stk (- sp 1))))
               (declare (type f64 x))
               (setf (aref stk (- sp 1)) (log (if (> x 1.0d-12) x 1.0d-12) 2)))))
          ((= op +sr-op-ash+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (let ((x (aref stk (- sp 1))) (s (aref stk sp)))
               (declare (type f64 x s))
               (setf (aref stk (- sp 1)) (* x (expt 2.0d0 s))))))
          ((= op +sr-op-hinge+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (let ((d (- (aref stk (- sp 1)) (aref stk sp))))
               (declare (type f64 d))
               (setf (aref stk (- sp 1)) (if (> d 0.0d0) d 0.0d0)))))
          ((= op +sr-op-pow+)
           (when (>= sp 2)
             (setq sp (- sp 1))
             (let ((x (aref stk (- sp 1))) (e (aref stk sp)))
               (declare (type f64 x e))
               (setf (aref stk (- sp 1)) (if (> x 0.0d0) (expt x e) 0.0d0)))))))
      (setq pc (+ pc 1)))
    (if (> sp 0) (aref stk (- sp 1)) 0.0d0)))

;;; ---- Compile-time symbolic regression engine -------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *symreg-default-ops*
    '(+ - * / min max log2 sq sqrt hinge ash)
    "Default grammar operator set for symbolic regression.")

  (defparameter *symreg-op-costs*
    '((+ . 1) (- . 1) (min . 1) (max . 1) (neg . 1) (abs . 1)
      (* . 2) (sq . 2) (ash . 2) (hinge . 2)
      (/ . 3) (sqrt . 3) (log2 . 3) (expt . 3) (pow . 3))
    "Parsimony complexity cost per operator node.")

  (defun symreg-const-node-p (expr)
    "True when EXPR is a tunable constant slot (:const idx [init])."
    (and (consp expr) (eq (car expr) :const)))

  (defun symreg-finite-p (x)
    (and (numberp x)
         (let ((d (float x 1.0d0)))
           (and (= d d) (< (abs d) 1.0d100)))))

  (defun symreg-var-lookup (sym env)
    "Look up variable SYM in ENV (either an alist ((sym . val) ...) or (var-names . val-vec))."
    (cond
      ((and (consp env) (vectorp (cdr env)))
       (let ((pos (position sym (car env) :test #'eq)))
         (when pos (float (aref (cdr env) pos) 1.0d0))))
      (t
       (let ((hit (assoc sym env :test #'eq)))
         (when hit (float (cdr hit) 1.0d0))))))

  (defun symreg-eval (expr env &optional params)
    "Safely evaluate symbolic expression EXPR at variable binding ENV and optional PARAMS vector.
     Returns a finite double-float, or NIL if a domain error / overflow occurs."
    (cond
      ((numberp expr)
       (let ((v (float expr 1.0d0)))
         (and (symreg-finite-p v) v)))
      ((symreg-const-node-p expr)
       (let* ((idx (second expr))
              (v (if (and params (< idx (length params)))
                     (aref params idx)
                     (float (or (third expr) 1.0d0) 1.0d0))))
         (and (symreg-finite-p v) v)))
      ((symbolp expr)
       (let ((v (symreg-var-lookup expr env)))
         (and (symreg-finite-p v) v)))
      ((consp expr)
       (let ((op (car expr))
             (args (cdr expr)))
         (case op
           (+ (let ((acc 0.0d0))
                (dolist (a args (and (symreg-finite-p acc) acc))
                  (let ((v (symreg-eval a env params)))
                    (unless v (return nil))
                    (incf acc v)))))
           (- (cond
                ((null args) 0.0d0)
                ((null (cdr args))
                 (let ((v (symreg-eval (first args) env params)))
                   (and v (- v))))
                (t
                 (let ((acc (symreg-eval (first args) env params)))
                   (when acc
                     (dolist (a (cdr args) (and (symreg-finite-p acc) acc))
                       (let ((v (symreg-eval a env params)))
                         (unless v (return nil))
                         (decf acc v))))))))
           (* (let ((acc 1.0d0))
                (dolist (a args (and (symreg-finite-p acc) acc))
                  (let ((v (symreg-eval a env params)))
                    (unless v (return nil))
                    (setq acc (* acc v))))))
           (/ (let ((a (symreg-eval (first args) env params))
                    (b (symreg-eval (second args) env params)))
                (when (and a b (> (abs b) 1.0d-9))
                  (let ((r (/ a b)))
                    (and (symreg-finite-p r) r)))))
           (min (let ((a (symreg-eval (first args) env params))
                      (b (symreg-eval (second args) env params)))
                  (and a b (min a b))))
           (max (let ((a (symreg-eval (first args) env params))
                      (b (symreg-eval (second args) env params)))
                  (and a b (max a b))))
           (neg (let ((a (symreg-eval (first args) env params)))
                  (and a (- a))))
           (abs (let ((a (symreg-eval (first args) env params)))
                  (and a (abs a))))
           (sq (let ((a (symreg-eval (first args) env params)))
                 (when a
                   (let ((r (* a a)))
                     (and (symreg-finite-p r) r)))))
           (sqrt (let ((a (symreg-eval (first args) env params)))
                   (when (and a (>= a 0.0d0))
                     (sqrt a))))
           (log2 (let ((a (symreg-eval (first args) env params)))
                   (when (and a (> a 1.0d-12))
                     (let ((r (log a 2.0d0)))
                       (and (symreg-finite-p r) r)))))
           (log (let ((a (symreg-eval (first args) env params))
                      (b (if (cdr args) (symreg-eval (second args) env params) nil)))
                  (when (and a (> a 1.0d-12))
                    (let ((r (if b
                                 (when (and (> b 0.0d0) (/= b 1.0d0))
                                   (/ (log a) (log b)))
                                 (log a))))
                      (and r (symreg-finite-p r) r)))))
           (ash (let ((a (symreg-eval (first args) env params))
                      (s (symreg-eval (second args) env params)))
                  (when (and a s (<= (abs s) 30.0d0))
                    (let ((r (* a (expt 2.0d0 (float (round s) 1.0d0)))))
                      (and (symreg-finite-p r) r)))))
           (hinge (let ((x (symreg-eval (first args) env params))
                        (k (symreg-eval (second args) env params)))
                    (and x k (max 0.0d0 (- x k)))))
           ((expt pow)
            (let ((a (symreg-eval (first args) env params))
                  (e (symreg-eval (second args) env params)))
              (when (and a e (<= (abs e) 8.0d0))
                (let ((ie (round e)))
                  (cond
                    ((<= (abs (- e (float ie 1.0d0))) 1.0d-9)
                     (when (or (> (abs a) 1.0d-9) (>= ie 0))
                       (let ((r (expt a ie)))
                         (and (symreg-finite-p r) r))))
                    ((> a 0.0d0)
                     (let ((r (expt a e)))
                       (and (symreg-finite-p r) r)))
                    (t nil))))))
           (t nil))))
      (t nil)))

  (defun symreg-complexity (expr)
    "Compute parsimony complexity score of symbolic expression EXPR."
    (cond
      ((or (numberp expr) (symbolp expr) (symreg-const-node-p expr)) 1)
      ((consp expr)
       (let ((op-cost (or (cdr (assoc (car expr) *symreg-op-costs*)) 2))
             (sum 0))
         (dolist (a (cdr expr) (+ op-cost sum))
           (incf sum (symreg-complexity a)))))
      (t 1)))

  (defun symreg-expr< (a b)
    "Deterministic total order on canonicalized symbolic expression trees."
    (cond
      ((equal a b) nil)
      ((numberp a) (if (numberp b) (< a b) t))
      ((numberp b) nil)
      ((symreg-const-node-p a) (if (symreg-const-node-p b) (< (second a) (second b)) t))
      ((symreg-const-node-p b) nil)
      ((symbolp a) (if (symbolp b) (string< (symbol-name a) (symbol-name b)) t))
      ((symbolp b) nil)
      ((and (consp a) (consp b))
       (cond
         ((not (eq (car a) (car b)))
          (string< (symbol-name (car a)) (symbol-name (car b))))
         ((/= (length a) (length b))
          (< (length a) (length b)))
         (t
          (loop for x in (cdr a) for y in (cdr b) do
            (when (symreg-expr< x y) (return t))
            (when (symreg-expr< y x) (return nil))
            finally (return nil)))))
      (t nil)))

  (defun symreg-canonicalize (expr)
    "Algebraically simplify, constant-fold, and canonically order EXPR for deduplication."
    (cond
      ((or (numberp expr) (symbolp expr) (symreg-const-node-p expr)) expr)
      ((consp expr)
       (let ((op (car expr))
             (args (mapcar #'symreg-canonicalize (cdr expr))))
         (case op
           (+ (let ((flat nil) (csum 0.0d0) (has-c nil))
                (dolist (a args)
                  (cond
                    ((and (consp a) (eq (car a) '+))
                     (dolist (sub (cdr a))
                       (if (numberp sub)
                           (progn (incf csum (float sub 1.0d0)) (setq has-c t))
                           (push sub flat))))
                    ((numberp a)
                     (incf csum (float a 1.0d0)) (setq has-c t))
                    (t (push a flat))))
                ;; Merge multiple bare (:const ...) leaves into one
                (let ((seen-c nil) (kept nil))
                  (dolist (item flat)
                    (if (symreg-const-node-p item)
                        (unless seen-c (setq seen-c t) (push item kept))
                        (push item kept)))
                  (when (and has-c (not seen-c) (> (abs csum) 1.0d-12))
                    (push csum kept))
                  (setq kept (sort kept #'symreg-expr<))
                  (cond
                    ((null kept) 0.0d0)
                    ((null (cdr kept)) (first kept))
                    (t (cons '+ kept))))))
           (* (let ((flat nil) (cprod 1.0d0))
                (dolist (a args)
                  (cond
                    ((and (numberp a) (<= (abs (float a 1.0d0)) 1.0d-12))
                     (return-from symreg-canonicalize 0.0d0))
                    ((and (consp a) (eq (car a) '*))
                     (dolist (sub (cdr a))
                       (if (numberp sub)
                           (setq cprod (* cprod (float sub 1.0d0)))
                           (push sub flat))))
                    ((numberp a)
                     (setq cprod (* cprod (float a 1.0d0))))
                    (t (push a flat))))
                (when (<= (abs cprod) 1.0d-12)
                  (return-from symreg-canonicalize 0.0d0))
                ;; Collapse multiple (:const ...) factors into one
                (let ((seen-c nil) (kept nil))
                  (dolist (item flat)
                    (if (symreg-const-node-p item)
                        (unless seen-c (setq seen-c t) (push item kept))
                        (push item kept)))
                  (when (and (not seen-c) (> (abs (- cprod 1.0d0)) 1.0d-12))
                    (push cprod kept))
                  (setq kept (sort kept #'symreg-expr<))
                  (cond
                    ((null kept) cprod)
                    ((null (cdr kept)) (first kept))
                    (t (cons '* kept))))))
           (- (let ((a (first args)) (b (second args)))
                (cond
                  ((null (cdr args))
                   (cond ((numberp a) (- (float a 1.0d0)))
                         ((and (consp a) (eq (car a) 'neg)) (second a))
                         (t (list 'neg a))))
                  ((equal a b) 0.0d0)
                  ((and (numberp a) (numberp b)) (- (float a 1.0d0) (float b 1.0d0)))
                  ((and (numberp b) (<= (abs (float b 1.0d0)) 1.0d-12)) a)
                  (t (list '- a b)))))
           (/ (let ((a (first args)) (b (second args)))
                (cond
                  ((and (numberp a) (<= (abs (float a 1.0d0)) 1.0d-12)) 0.0d0)
                  ((and (numberp b) (<= (abs (- (float b 1.0d0) 1.0d0)) 1.0d-12)) a)
                  ((and (numberp a) (numberp b) (> (abs (float b 1.0d0)) 1.0d-12))
                   (/ (float a 1.0d0) (float b 1.0d0)))
                  ((equal a b) 1.0d0)
                  (t (list '/ a b)))))
           ((min max)
            (let ((a (first args)) (b (second args)))
              (cond
                ((equal a b) a)
                ((and (numberp a) (numberp b))
                 (if (eq op 'min) (min (float a 1.0d0) (float b 1.0d0))
                     (max (float a 1.0d0) (float b 1.0d0))))
                ((symreg-expr< b a) (list op b a))
                (t (list op a b)))))
           (neg (let ((a (first args)))
                  (cond ((numberp a) (- (float a 1.0d0)))
                        ((and (consp a) (eq (car a) 'neg)) (second a))
                        (t (list 'neg a)))))
           (abs (let ((a (first args)))
                  (cond ((numberp a) (abs (float a 1.0d0)))
                        ((and (consp a) (member (car a) '(abs sq sqrt))) a)
                        (t (list 'abs a)))))
           (sq (let ((a (first args)))
                 (if (numberp a) (* (float a 1.0d0) (float a 1.0d0)) (list 'sq a))))
           (sqrt (let ((a (first args)))
                   (if (and (numberp a) (>= (float a 1.0d0) 0.0d0))
                       (sqrt (float a 1.0d0))
                       (list 'sqrt a))))
           (log2 (let ((a (first args)))
                   (if (and (numberp a) (> (float a 1.0d0) 1.0d-12))
                       (log (float a 1.0d0) 2.0d0)
                       (list 'log2 a))))
           (ash (let ((a (first args)) (s (second args)))
                  (cond
                    ((and (numberp s) (<= (abs (float s 1.0d0)) 1.0d-12)) a)
                    (t (list 'ash a s)))))
           (hinge (list 'hinge (first args) (second args)))
           (t (cons op args)))))
      (t expr)))

  (defun symreg-reindex-consts (expr)
    "Assign sequential indices 0..k-1 to all (:const ...) leaves in EXPR.
     Returns (values reindexed-expr nconsts init-vals-vec)."
    (let ((inits nil) (idx 0))
      (labels ((walk (e)
                 (cond
                   ((symreg-const-node-p e)
                    (let ((i idx)
                          (v (float (or (third e) 1.0d0) 1.0d0)))
                      (incf idx)
                      (push v inits)
                      (list :const i)))
                   ((consp e)
                    (cons (car e) (mapcar #'walk (cdr e))))
                   (t e))))
        (let* ((re (walk expr))
               (vec (make-array idx :element-type 'double-float :initial-element 1.0d0)))
          (let ((k (1- idx)))
            (dolist (v inits)
              (setf (aref vec k) v)
              (decf k)))
          (values re idx vec)))))

  (defun symreg-struct-key (expr)
    "Canonical structural key for EXPR modulo constant values (for deduplication)."
    (multiple-value-bind (re) (symreg-reindex-consts (symreg-canonicalize expr))
      re))

  (defun symreg-mdl-score (mse complexity nsamples &key (parsimony 1.0d-3))
    "Compute MDL/BIC-inspired composite score balancing fit error and complexity.
     Returns (values bic-score parsimony-score)."
    (let* ((n (max 2 (round nsamples)))
           (emse (max 1.0d-15 (float mse 1.0d0)))
           (c (float complexity 1.0d0))
           (bic (+ (* (float n 1.0d0) (log emse))
                   (* 2.0d0 c (log (float n 1.0d0)))))
           (pscore (+ (float mse 1.0d0) (* (float parsimony 1.0d0) c))))
      (values bic pscore)))

  ;; ---- Dense linear system solver (partial-pivoting Gaussian elimination) ----

  (defun symreg-solve-linear (a-mat b-vec n &key (ridge 0.0d0))
    "Solve N x N dense linear system (A + ridge*I) x = B using Gaussian elimination
     with partial pivoting. A-MAT is flat row-major double-float vector (N*N), B-VEC
     is double-float vector (N). Returns solution vector X or NIL if singular."
    (let ((m (make-array (* n n) :element-type 'double-float :initial-element 0.0d0))
          (rhs (make-array n :element-type 'double-float :initial-element 0.0d0))
          (rg (float ridge 1.0d0)))
      (dotimes (i (* n n)) (setf (aref m i) (float (aref a-mat i) 1.0d0)))
      (dotimes (i n)
        (setf (aref rhs i) (float (aref b-vec i) 1.0d0))
        (incf (aref m (+ (* i n) i)) rg))
      ;; Forward elimination with partial pivoting
      (dotimes (col n)
        (let ((piv-row col)
              (piv-abs (abs (aref m (+ (* col n) col)))))
          (loop for row from (1+ col) below n do
            (let ((v (abs (aref m (+ (* row n) col)))))
              (when (> v piv-abs)
                (setq piv-abs v piv-row row))))
          (when (< piv-abs 1.0d-14)
            (return-from symreg-solve-linear nil))
          (when (/= piv-row col)
            (loop for j from col below n do
              (rotatef (aref m (+ (* col n) j))
                       (aref m (+ (* piv-row n) j))))
            (rotatef (aref rhs col) (aref rhs piv-row)))
          (let ((piv (aref m (+ (* col n) col))))
            (loop for row from (1+ col) below n do
              (let ((fac (/ (aref m (+ (* row n) col)) piv)))
                (setf (aref m (+ (* row n) col)) 0.0d0)
                (loop for j from (1+ col) below n do
                  (decf (aref m (+ (* row n) j)) (* fac (aref m (+ (* col n) j)))))
                (decf (aref rhs row) (* fac (aref rhs col))))))))
      ;; Back substitution
      (let ((x (make-array n :element-type 'double-float :initial-element 0.0d0)))
        (loop for i from (1- n) downto 0 do
          (let ((acc (aref rhs i))
                (ri (* i n)))
            (loop for j from (1+ i) below n do
              (decf acc (* (aref m (+ ri j)) (aref x j))))
            (setf (aref x i) (/ acc (aref m (+ ri i))))))
        x)))

  (defun symreg-ols-fit (design-cols ys &key (ridge 1.0d-12))
    "Solve ordinary least squares min_c ||Phi c - y||^2 where DESIGN-COLS is a list
     of K column vectors of length N. Returns (values coeffs mse) or (values nil nil)."
    (let* ((k (length design-cols))
           (n (length ys))
           (cols (coerce design-cols 'vector)))
      (when (or (= k 0) (= n 0))
        (return-from symreg-ols-fit (values nil nil)))
      (let ((ata (make-array (* k k) :element-type 'double-float :initial-element 0.0d0))
            (aty (make-array k :element-type 'double-float :initial-element 0.0d0)))
        (dotimes (i k)
          (let ((ci (aref cols i))
                (s 0.0d0))
            (dotimes (r n) (incf s (* (aref ci r) (aref ys r))))
            (setf (aref aty i) s)
            (loop for j from i below k do
              (let ((cj (aref cols j))
                    (dot 0.0d0))
                (dotimes (r n) (incf dot (* (aref ci r) (aref cj r))))
                (setf (aref ata (+ (* i k) j)) dot
                      (aref ata (+ (* j k) i)) dot)))))
        (let ((coeffs (symreg-solve-linear ata aty k :ridge ridge)))
          (when coeffs
            (let ((sq 0.0d0))
              (dotimes (r n)
                (let ((pred 0.0d0))
                  (dotimes (j k) (incf pred (* (aref coeffs j) (aref (aref cols j) r))))
                  (let ((e (- pred (aref ys r))))
                    (incf sq (* e e)))))
              (values coeffs (/ sq (float n 1.0d0)))))))))

  ;; ---- Sample normalization & fast MSE evaluation ----------------------------

  (defun symreg-normalize-data (var-names xs ys)
    "Convert XS (list/vector of sample rows) and YS into vectors of double-float arrays."
    (let* ((n (length ys))
           (d (length var-names))
           (yv (adamw-to-f64-vec ys))
           (xvecs (make-array n)))
      (dotimes (i n (values xvecs yv))
        (let ((row (elt xs i)))
          (setf (aref xvecs i)
                (if (and (= d 1) (numberp row))
                    (adamw-to-f64-vec (list row))
                    (adamw-to-f64-vec row)))))))

  (defun symreg-eval-mse (expr var-names xvecs yv params)
    "Evaluate MSE of EXPR with PARAMS over (XVECS, YV). Returns NIL if any point fails."
    (let ((n (length yv))
          (sq 0.0d0)
          (env (cons var-names nil)))
      (dotimes (i n (/ sq (float (max 1 n) 1.0d0)))
        (setf (cdr env) (aref xvecs i))
        (let ((p (symreg-eval expr env params)))
          (unless p (return-from symreg-eval-mse nil))
          (let ((e (- p (aref yv i))))
            (incf sq (* e e)))))))

  ;; ---- Constant optimization: Levenberg-Marquardt + AdamW --------------------

  (defun symreg-lm-optimize (expr var-names xvecs yv init-params &key (steps 25) (fd-h 1.0d-6))
    "Optimize EXPR's constants via damped Gauss-Newton / Levenberg-Marquardt.
     Returns (values best-params best-mse)."
    (let* ((k (length init-params))
           (n (length yv))
           (p (adamw-copy-f64-vec init-params))
           (best-p (adamw-copy-f64-vec p))
           (cur-mse (symreg-eval-mse expr var-names xvecs yv p))
           (best-mse (or cur-mse 1.0d300))
           (lam 1.0d-3)
           (hh (float fd-h 1.0d0))
           (inv2h (/ 0.5d0 hh))
           (env (cons var-names nil)))
      (unless cur-mse
        (return-from symreg-lm-optimize (values best-p nil)))
      (let ((res (make-array n :element-type 'double-float :initial-element 0.0d0))
            (jac (make-array (* n k) :element-type 'double-float :initial-element 0.0d0))
            (jtj (make-array (* k k) :element-type 'double-float :initial-element 0.0d0))
            (jtr (make-array k :element-type 'double-float :initial-element 0.0d0)))
        (dotimes (iter steps)
          (declare (ignore iter))
          (when (<= cur-mse 1.0d-14) (return))
          ;; Compute residual vector and central finite-difference Jacobian
          (let ((ok t))
            (dotimes (i n)
              (setf (cdr env) (aref xvecs i))
              (let ((f0 (symreg-eval expr env p)))
                (unless f0 (setq ok nil) (return))
                (setf (aref res i) (- f0 (aref yv i)))))
            (unless ok (return))
            (dotimes (j k)
              (let ((orig (aref p j)))
                (setf (aref p j) (+ orig hh))
                (let ((fp (make-array n :element-type 'double-float :initial-element 0.0d0)))
                  (dotimes (i n)
                    (setf (cdr env) (aref xvecs i))
                    (let ((v (symreg-eval expr env p)))
                      (setf (aref fp i) (or v 0.0d0))))
                  (setf (aref p j) (- orig hh))
                  (dotimes (i n)
                    (setf (cdr env) (aref xvecs i))
                    (let ((fm (symreg-eval expr env p)))
                      (setf (aref jac (+ (* i k) j))
                            (if fm (* (- (aref fp i) fm) inv2h) 0.0d0))))
                  (setf (aref p j) orig))))
            ;; Form J^T J and -J^T r
            (dotimes (a k)
              (let ((s 0.0d0))
                (dotimes (i n) (incf s (* (aref jac (+ (* i k) a)) (aref res i))))
                (setf (aref jtr a) (- s))
                (loop for b from a below k do
                  (let ((dot 0.0d0))
                    (dotimes (i n)
                      (incf dot (* (aref jac (+ (* i k) a)) (aref jac (+ (* i k) b)))))
                    (setf (aref jtj (+ (* a k) b)) dot
                          (aref jtj (+ (* b k) a)) dot)))))
            ;; Solve (J^T J + lam*diag/I) delta = -J^T r
            (let ((delta (symreg-solve-linear jtj jtr k :ridge lam)))
              (if (null delta)
                  (setq lam (* lam 10.0d0))
                  (let ((cand (adamw-copy-f64-vec p))
                        (step-norm 0.0d0))
                    (dotimes (j k)
                      (let ((dj (aref delta j)))
                        (incf step-norm (* dj dj))
                        (incf (aref cand j) dj)))
                    (let ((cand-mse (symreg-eval-mse expr var-names xvecs yv cand)))
                      (if (and cand-mse (< cand-mse cur-mse))
                          (progn
                            (setq p cand
                                  cur-mse cand-mse
                                  lam (max 1.0d-9 (* lam 0.3d0)))
                            (when (< cur-mse best-mse)
                              (setq best-mse cur-mse
                                    best-p (adamw-copy-f64-vec p)))
                            (when (< (sqrt step-norm) 1.0d-10) (return)))
                          (setq lam (min 1.0d8 (* lam 5.0d0))))))))))
        (values best-p best-mse))))

  (defun symreg-adamw-optimize (expr var-names xvecs yv init-params &key (steps 200) (lr 0.08d0))
    "Optimize EXPR's constants using ADAMW-MINIMIZE (handles non-smooth min/max/hinge knots)."
    (let* ((n (length yv))
           (k (length init-params))
           (inv-n (/ 1.0d0 (float (max 1 n) 1.0d0)))
           (hh 1.0d-5)
           (inv2h (/ 0.5d0 hh))
           (env (cons var-names nil))
           (res
             (adamw-minimize
              init-params
              (lambda (theta)
                (let ((mse (symreg-eval-mse expr var-names xvecs yv theta))
                      (g (make-array k :element-type 'double-float :initial-element 0.0d0)))
                  (if (null mse)
                      (values 1.0d12 g)
                      (progn
                        (dotimes (j k)
                          (let ((orig (aref theta j)))
                            (setf (aref theta j) (+ orig hh))
                            (let ((mp (symreg-eval-mse expr var-names xvecs yv theta)))
                              (setf (aref theta j) (- orig hh))
                              (let ((mm (symreg-eval-mse expr var-names xvecs yv theta)))
                                (setf (aref theta j) orig)
                                (when (and mp mm)
                                  (setf (aref g j) (* (- mp mm) inv2h)))))))
                        (values (* 0.5d0 mse) (let ((sg (make-array k :element-type 'double-float :initial-element 0.0d0)))
                                                (dotimes (j k sg) (setf (aref sg j) (* 0.5d0 (aref g j))))))))))
              :steps steps :lr lr :schedule :cosine :min-lr 1.0d-4
              :clip-norm 20.0d0 :tol 1.0d-14 :grad-tol 1.0d-10)))
      (declare (ignore inv-n env))
      (let* ((bp (getf res :params))
             (bmse (symreg-eval-mse expr var-names xvecs yv bp)))
        (values bp bmse))))

  (defun symreg-optimize-consts (expr var-names xs ys
                                 &key (method :auto) (adamw-steps 180) (gn-steps 25)
                                      (lr 0.08d0) init-params)
    "Optimize tunable (:const ...) leaves in EXPR against samples (XS, YS).
     METHOD is :auto (Levenberg-Marquardt + AdamW fallback/warmstart), :gn, or :adamw.
     Returns (values reindexed-expr best-params best-mse)."
    (multiple-value-bind (xvecs yv) (symreg-normalize-data var-names xs ys)
      (multiple-value-bind (re k def-init) (symreg-reindex-consts expr)
        (if (= k 0)
            (values re def-init (symreg-eval-mse re var-names xvecs yv def-init))
            (let ((init (if (and init-params (= (length init-params) k))
                            (adamw-to-f64-vec init-params)
                            def-init)))
              (case method
                (:gn
                 (multiple-value-bind (bp bmse) (symreg-lm-optimize re var-names xvecs yv init :steps gn-steps)
                   (values re bp bmse)))
                (:adamw
                 (multiple-value-bind (bp bmse) (symreg-adamw-optimize re var-names xvecs yv init :steps adamw-steps :lr lr)
                   (values re bp bmse)))
                (t
                 (multiple-value-bind (p1 m1) (symreg-lm-optimize re var-names xvecs yv init :steps gn-steps)
                   (if (and m1 (<= m1 1.0d-10))
                       (values re p1 m1)
                       (multiple-value-bind (p2 m2)
                           (symreg-adamw-optimize re var-names xvecs yv (if m1 p1 init)
                                                  :steps adamw-steps :lr lr)
                         (multiple-value-bind (p3 m3)
                             (if m2 (symreg-lm-optimize re var-names xvecs yv p2 :steps gn-steps)
                                 (values p2 m2))
                           (let ((best-p p1) (best-m m1))
                             (when (and m2 (or (null best-m) (< m2 best-m)))
                               (setq best-p p2 best-m m2))
                             (when (and m3 (or (null best-m) (< m3 best-m)))
                               (setq best-p p3 best-m m3))
                             (values re best-p best-m)))))))))))))

  ;; ---- Clean core S-expression emission --------------------------------------

  (defun symreg-snap-number (v &key (zero-tol 1.0d-9) (int-tol 1.0d-5))
    "Snap near-zero to 0 and near-integers to exact CL integers for clean formulas."
    (let ((fv (float v 1.0d0)))
      (cond
        ((<= (abs fv) zero-tol) 0)
        ((and (< (abs fv) 1.0d9)
              (<= (abs (- fv (float (round fv) 1.0d0))) int-tol))
         (round fv))
        (t fv))))

  (defun symreg-emit-sexp (expr params &key (zero-tol 1.0d-8) (int-tol 1.0d-4))
    "Substitute PARAMS into EXPR and emit a clean, simplified core S-expression.
     Hinges become (max 0 (- x k)), squares become (* x x), log2 becomes (log x 2)."
    (labels ((subst-node (e)
               (cond
                 ((symreg-const-node-p e)
                  (let* ((idx (second e))
                         (v (if (and params (< idx (length params)))
                                (aref params idx)
                                (or (third e) 1.0d0))))
                    (symreg-snap-number v :zero-tol zero-tol :int-tol int-tol)))
                 ((numberp e)
                  (symreg-snap-number e :zero-tol zero-tol :int-tol int-tol))
                 ((symbolp e) e)
                 ((consp e)
                  (let ((op (car e))
                        (args (mapcar #'subst-node (cdr e))))
                    (case op
                      (sq (list '* (first args) (first args)))
                      (log2 (list 'log (first args) 2))
                      (hinge
                       (let ((x (first args)) (k (second args)))
                         (if (and (numberp k) (zerop k))
                             (list 'max 0 x)
                             (list 'max 0 (list '- x k)))))
                      (neg
                       (let ((a (first args)))
                         (if (numberp a) (- a) (list '- a))))
                      (* (let ((num 1) (terms nil))
                           (dolist (a args)
                             (cond
                               ((and (numberp a) (zerop a)) (return-from subst-node 0))
                               ((numberp a) (setq num (* num a)))
                               (t (push a terms))))
                           (setq terms (nreverse terms))
                           (cond
                             ((null terms) num)
                             ((and (= num 1) (null (cdr terms))) (first terms))
                             ((= num 1) (cons '* terms))
                             ((and (= num -1) (null (cdr terms))) (list '- (first terms)))
                             (t (cons '* (cons num terms))))))
                      (+ (let ((num 0) (terms nil))
                           (dolist (a args)
                             (cond
                               ((numberp a) (incf num a))
                               ((and (consp a) (eq (car a) '+))
                                (dolist (sub (cdr a))
                                  (if (numberp sub) (incf num sub) (push sub terms))))
                               (t (push a terms))))
                           (setq terms (nreverse terms))
                           (when (/= num 0) (push num terms))
                           (cond
                             ((null terms) 0)
                             ((null (cdr terms)) (first terms))
                             (t (cons '+ terms)))))
                      (- (let ((a (first args)) (b (second args)))
                           (cond
                             ((null (cdr args)) (if (numberp a) (- a) (list '- a)))
                             ((and (numberp b) (zerop b)) a)
                             ((and (numberp a) (numberp b)) (- a b))
                             (t (list '- a b)))))
                      (/ (let ((a (first args)) (b (second args)))
                           (cond
                             ((and (numberp a) (zerop a)) 0)
                             ((and (numberp b) (= b 1)) a)
                             (t (list '/ a b)))))
                      (ash (let ((a (first args)) (s (second args)))
                             (if (and (numberp s) (zerop s)) a
                                 (list 'ash a (if (numberp s) (round s) s)))))
                      (t (cons op args)))))
                 (t e))))
      (subst-node expr)))

  ;; ---- Compile an emitted/parametric expression to static-subset RPN prog ----

  (defun symreg-compile-rt (expr var-names &optional params)
    "Compile symbolic expression EXPR over VAR-NAMES into a static-subset SYMREG-RT-PROG
     suitable for zero-allocation runtime evaluation via SYMREG-RT-EVAL."
    (let ((prog (make-symreg-rt-prog :nvars (length var-names)))
          (pc 0)
          (nc 0))
      (labels ((emit (op a)
                 (when (>= pc +sr-max-ops+)
                   (error "symreg-compile-rt: program exceeds +SR-MAX-OPS+ (~D)" +sr-max-ops+))
                 (setf (aref (srp-code prog) pc) op
                       (aref (srp-arg prog) pc) a)
                 (incf pc))
               (add-const (v)
                 (when (>= nc +sr-max-consts+)
                   (error "symreg-compile-rt: constants exceed +SR-MAX-CONSTS+ (~D)" +sr-max-consts+))
                 (let ((idx nc))
                   (setf (aref (srp-consts prog) idx) (float v 1.0d0))
                   (incf nc)
                   idx))
               (compile-node (e)
                 (cond
                   ((numberp e)
                    (emit +sr-op-const+ (add-const e)))
                   ((symreg-const-node-p e)
                    (let* ((i (second e))
                           (v (if (and params (< i (length params)))
                                  (aref params i)
                                  (or (third e) 1.0d0))))
                      (emit +sr-op-const+ (add-const v))))
                   ((symbolp e)
                    (let ((pos (position e var-names :test #'eq)))
                      (unless pos (error "symreg-compile-rt: unknown variable ~S" e))
                      (emit +sr-op-var+ pos)))
                   ((consp e)
                    (let ((op (car e)) (args (cdr e)))
                      (case op
                        (+ (compile-node (first args))
                           (dolist (a (cdr args))
                             (compile-node a)
                             (emit +sr-op-add+ 0)))
                        (* (compile-node (first args))
                           (dolist (a (cdr args))
                             (compile-node a)
                             (emit +sr-op-mul+ 0)))
                        (- (if (null (cdr args))
                               (progn (compile-node (first args)) (emit +sr-op-neg+ 0))
                               (progn (compile-node (first args))
                                      (compile-node (second args))
                                      (emit +sr-op-sub+ 0))))
                        (/ (compile-node (first args))
                           (compile-node (second args))
                           (emit +sr-op-div+ 0))
                        (min (compile-node (first args))
                             (compile-node (second args))
                             (emit +sr-op-min+ 0))
                        (max (compile-node (first args))
                             (compile-node (second args))
                             (emit +sr-op-max+ 0))
                        (neg (compile-node (first args)) (emit +sr-op-neg+ 0))
                        (abs (compile-node (first args)) (emit +sr-op-abs+ 0))
                        (sq (compile-node (first args)) (emit +sr-op-sq+ 0))
                        (sqrt (compile-node (first args)) (emit +sr-op-sqrt+ 0))
                        (log2 (compile-node (first args)) (emit +sr-op-log2+ 0))
                        (log (compile-node (first args)) (emit +sr-op-log2+ 0))
                        (ash (compile-node (first args))
                             (compile-node (second args))
                             (emit +sr-op-ash+ 0))
                        (hinge (compile-node (first args))
                               (compile-node (second args))
                               (emit +sr-op-hinge+ 0))
                        ((expt pow)
                         (compile-node (first args))
                         (compile-node (second args))
                         (emit +sr-op-pow+ 0))
                        (t (error "symreg-compile-rt: unsupported op ~S" op))))))))
        (compile-node expr)
        (setf (srp-nops prog) pc
              (srp-nconsts prog) nc)
        prog)))

  ;; ---- Pareto front extraction -----------------------------------------------

  (defun symreg-pareto-front (candidates &key (eps 1.0d-12))
    "Extract non-dominated Pareto front of (complexity, mse) from CANDIDATES.
     Each candidate is a plist containing at least :complexity and :mse.
     Returns candidates sorted by ascending :complexity (strictly decreasing :mse)."
    (let* ((valid (remove-if-not (lambda (c) (and (getf c :mse) (symreg-finite-p (getf c :mse))))
                                 candidates))
           (sorted (sort (copy-list valid)
                         (lambda (a b)
                           (let ((ca (getf a :complexity)) (cb (getf b :complexity)))
                             (if (/= ca cb) (< ca cb)
                                 (< (getf a :mse) (getf b :mse)))))))
           (front nil)
           (best-mse 1.0d300))
      (dolist (c sorted (nreverse front))
        (let ((m (getf c :mse)))
          (when (< m (- best-mse eps))
            (push c front)
            (setq best-mse m))))))

  ;; ---- Feature library & sparse OLS affine candidate generator ---------------

  (defun symreg-eval-basis-col (expr var-names xvecs)
    "Evaluate parameter-free basis expression EXPR across all samples -> double-float vector or NIL."
    (let* ((n (length xvecs))
           (col (make-array n :element-type 'double-float :initial-element 0.0d0))
           (env (cons var-names nil)))
      (dotimes (i n col)
        (setf (cdr env) (aref xvecs i))
        (let ((v (symreg-eval expr env nil)))
          (unless v (return-from symreg-eval-basis-col nil))
          (setf (aref col i) v)))))

  (defun symreg-build-feature-library (var-names xvecs ops)
    "Build a deduplicated list of (expr . col-vec) basis features from VAR-NAMES and OPS."
    (let ((feats nil)
          (seen (make-hash-table :test 'equal))
          (n (length xvecs))
          (d (length var-names)))
      (labels ((try-add (e)
                 (let ((ce (symreg-canonicalize e)))
                   (unless (gethash ce seen)
                     (let ((col (symreg-eval-basis-col ce var-names xvecs)))
                       (when col
                         ;; Skip degenerate constant-like columns except 1 itself
                         (let ((lo (aref col 0)) (hi (aref col 0)))
                           (dotimes (i n)
                             (let ((v (aref col i)))
                               (when (< v lo) (setq lo v))
                               (when (> v hi) (setq hi v))))
                           (when (or (eql ce 1) (> (- hi lo) 1.0d-12))
                             (setf (gethash ce seen) t)
                             (push (cons ce col) feats)))))))))
        ;; Constant bias 1
        (try-add 1)
        ;; Linear terms x_i
        (dolist (v var-names) (try-add v))
        ;; Unary nonlinearities per variable
        (dolist (v var-names)
          (when (or (member 'sq ops) (member '* ops)) (try-add (list 'sq v)))
          (when (member 'sqrt ops) (try-add (list 'sqrt v)))
          (when (member 'log2 ops) (try-add (list 'log2 v)))
          (when (member '/ ops) (try-add (list '/ 1 v)))
          (when (member 'abs ops) (try-add (list 'abs v))))
        ;; Pairwise interactions: x_i * x_j, x_i / x_j, min(x_i, x_j), max(x_i, x_j)
        (dotimes (i d)
          (let ((vi (nth i var-names)))
            (loop for j from (1+ i) below d do
              (let ((vj (nth j var-names)))
                (when (member '* ops) (try-add (list '* vi vj)))
                (when (member '/ ops)
                  (try-add (list '/ vi vj))
                  (try-add (list '/ vj vi)))
                (when (member 'min ops) (try-add (list 'min vi vj)))
                (when (member 'max ops) (try-add (list 'max vi vj)))))))
        ;; Empirical quantile hinges max(0, x_i - knot) for piecewise-linear curves
        (when (or (member 'hinge ops) (member 'max ops))
          (dotimes (j d)
            (let* ((vj (nth j var-names))
                   (vals (sort (loop for i below n collect (aref (aref xvecs i) j)) #'<)))
              (when (>= n 4)
                (dolist (frac '(0.25d0 0.5d0 0.75d0))
                  (let* ((idx (min (1- n) (max 0 (round (* frac (1- n))))))
                         (knot (symreg-snap-number (nth idx vals) :int-tol 1.0d-2)))
                    (try-add (list 'hinge vj knot))))))))
        ;; Cubic terms for single-variable fits
        (when (and (<= d 2) (or (member '* ops) (member 'expt ops)))
          (dolist (v var-names)
            (try-add (list '* v (list 'sq v)))))
        (nreverse feats))))

  (defun symreg-build-affine-expr (basis-exprs coeffs &key (zero-tol 1.0d-7))
    "Construct a symbolic expression from BASIS-EXPRS and fitted COEFFS, pruning near-zero terms."
    (let ((terms nil)
          (kept-params nil)
          (cidx 0))
      (loop for be in basis-exprs for j from 0 do
        (let ((cj (aref coeffs j)))
          (when (> (abs cj) zero-tol)
            (if (eql be 1)
                (progn
                  (push (list :const cidx) terms)
                  (push cj kept-params)
                  (incf cidx))
                (progn
                  (push (list '* (list :const cidx) be) terms)
                  (push cj kept-params)
                  (incf cidx))))))
      (let* ((pvec (adamw-to-f64-vec (nreverse kept-params)))
             (expr (cond
                     ((null terms) 0.0d0)
                     ((null (cdr terms)) (first terms))
                     (t (cons '+ (nreverse terms))))))
        (values expr pvec))))

  (defun symreg-make-candidate (expr params mse nsamples &key (parsimony 1.0d-3))
    "Package a scored symbolic regression candidate plist."
    (let* ((sexp (symreg-emit-sexp expr params))
           (comp (symreg-complexity sexp)))
      (multiple-value-bind (bic pscore) (symreg-mdl-score mse comp nsamples :parsimony parsimony)
        (list :expr expr
              :params params
              :sexp sexp
              :mse mse
              :complexity comp
              :bic bic
              :score pscore))))

  ;; ---- Deterministic PRNG & evolutionary tree operators ----------------------

  (defstruct (symreg-rng (:conc-name srr-))
    (state 2463534242))

  (defun symreg-rand-u32 (rng)
    (let ((x (logand (srr-state rng) #xFFFFFFFF)))
      (setq x (logand (logxor x (ash x 13)) #xFFFFFFFF))
      (setq x (logxor x (ash x -17)))
      (setq x (logand (logxor x (ash x 5)) #xFFFFFFFF))
      (setf (srr-state rng) (if (zerop x) 2463534242 x))
      x))

  (defun symreg-rand-int (rng n)
    (if (<= n 1) 0 (mod (symreg-rand-u32 rng) n)))

  (defun symreg-rand-elt (rng seq)
    (elt seq (symreg-rand-int rng (length seq))))

  (defun symreg-tree-depth (expr)
    (if (or (atom expr) (symreg-const-node-p expr))
        0
        (1+ (reduce #'max (mapcar #'symreg-tree-depth (cdr expr)) :initial-value 0))))

  (defun symreg-random-leaf (rng var-names)
    (if (= (symreg-rand-int rng 3) 0)
        (list :const 0 1.0d0)
        (symreg-rand-elt rng var-names)))

  (defun symreg-random-tree (rng var-names ops max-depth)
    (if (or (<= max-depth 0) (= (symreg-rand-int rng 3) 0))
        (symreg-random-leaf rng var-names)
        (let* ((op (symreg-rand-elt rng ops)))
          (case op
            ((sq sqrt log2 abs neg)
             (list op (symreg-random-tree rng var-names ops (1- max-depth))))
            (hinge
             (list 'hinge (symreg-rand-elt rng var-names) (list :const 0 1.0d0)))
            (ash
             (list 'ash (symreg-random-tree rng var-names ops (1- max-depth))
                   (symreg-rand-elt rng '(-2 -1 1 2))))
            (t
             (list op
                   (symreg-random-tree rng var-names ops (1- max-depth))
                   (symreg-random-tree rng var-names ops (1- max-depth))))))))

  (defun symreg-subtrees (expr)
    "Collect all subtrees of EXPR."
    (if (or (atom expr) (symreg-const-node-p expr))
        (list expr)
        (cons expr (loop for a in (cdr expr) append (symreg-subtrees a)))))

  (defun symreg-replace-nth-node (expr target-idx replacement)
    "Replace the TARGET-IDX-th preorder node in EXPR with REPLACEMENT."
    (let ((cur 0))
      (labels ((walk (e)
                 (let ((my cur))
                   (incf cur)
                   (cond
                     ((= my target-idx) replacement)
                     ((or (atom e) (symreg-const-node-p e)) e)
                     (t (cons (car e) (mapcar #'walk (cdr e))))))))
        (walk expr))))

  (defun symreg-mutate (rng expr var-names ops max-depth)
    "Apply one structural mutation to EXPR."
    (let* ((subs (symreg-subtrees expr))
           (nsubs (length subs))
           (choice (symreg-rand-int rng 4)))
      (cond
        ;; 0: Wrap with affine (+ (:const 0) (* (:const 0) expr))
        ((= choice 0)
         (list '+ (list :const 0 0.0d0) (list '* (list :const 0 1.0d0) expr)))
        ;; 1: Combine with a random binary op and leaf
        ((= choice 1)
         (let ((bin-ops (remove-if-not (lambda (o) (member o '(+ - * / min max))) ops)))
           (if bin-ops
               (list (symreg-rand-elt rng bin-ops) expr (symreg-random-leaf rng var-names))
               expr)))
        ;; 2: Hoist a random proper subtree (simplification mutation)
        ((and (= choice 2) (> nsubs 1))
         (nth (1+ (symreg-rand-int rng (1- nsubs))) subs))
        ;; 3: Replace random subtree with fresh random subtree
        (t
         (let* ((idx (symreg-rand-int rng nsubs))
                (sub (symreg-random-tree rng var-names ops (max 1 (min 2 max-depth)))))
           (symreg-replace-nth-node expr idx sub))))))

  (defun symreg-crossover (rng a b)
    "Subtree crossover between expressions A and B."
    (let* ((sa (symreg-subtrees a))
           (sb (symreg-subtrees b))
           (idx (symreg-rand-int rng (length sa)))
           (donor (symreg-rand-elt rng sb)))
      (symreg-replace-nth-node a idx donor)))

  ;; ---- Main symbolic regression driver ---------------------------------------

  (defun symreg-fit (var-names xs ys
                     &key (ops *symreg-default-ops*)
                          (max-depth 4)
                          (max-complexity 24)
                          (max-terms 4)
                          (generations 25)
                          (beam-size 16)
                          (parsimony 1.0d-3)
                          (exact-tol 1.0d-10)
                          (seed 1337)
                          context)
    "Discover symbolic core S-expression formulas mapping VAR-NAMES at XS to YS.
     When CONTEXT (a solver-context plist from DERIVE-SOLVER-CONTEXT) is supplied,
     its numeric ABI/ISA/OS invariants seed candidate constant expressions.
     Runs:
       1. Sparse affine/polynomial/interaction/hinge library search with exact OLS
          and backward term pruning;
       2. Non-smooth / nonlinear parametric templates (rational, hinge with tunable
          knot, shifted log2, min/max) optimized via Levenberg-Marquardt + AdamW;
       3. Seeded beam + evolutionary structural search with canonical deduplication
          and Pareto front tracking (complexity vs MSE).
     Returns plist (:best :sexp :mse :complexity :params :pareto :evaluated)."
    (multiple-value-bind (xvecs yv) (symreg-normalize-data var-names xs ys)
      (let* ((n (length yv))
             (rng (make-symreg-rng :state seed))
             (seen (make-hash-table :test 'equal))
             (all-cands nil)
             (evaluated 0)
             (best-exact nil)
             (ctx-priors (when (and context (fboundp 'solver-context-numeric-features))
                           (funcall 'solver-context-numeric-features context))))
        (labels
          ((record-cand (expr params mse)
             (when (and mse (symreg-finite-p mse))
               (let* ((cand (symreg-make-candidate expr params mse n :parsimony parsimony))
                      (comp (getf cand :complexity)))
                 (when (<= comp max-complexity)
                   (push cand all-cands)
                   (when (and (<= mse exact-tol)
                              (or (null best-exact)
                                  (< comp (getf best-exact :complexity))
                                  (and (= comp (getf best-exact :complexity))
                                       (< mse (getf best-exact :mse)))))
                     (setq best-exact cand))))))
           (eval-structural (expr &optional init-p)
             (let ((ce (symreg-canonicalize expr)))
               (when (<= (symreg-tree-depth ce) (+ max-depth 1))
                 (let ((key (symreg-struct-key ce)))
                   (unless (gethash key seen)
                     (setf (gethash key seen) t)
                     (incf evaluated)
                     (multiple-value-bind (re bp bmse)
                         (symreg-optimize-consts ce var-names xs ys
                                                 :method :auto :adamw-steps 120 :gn-steps 20
                                                 :init-params init-p)
                       (when bmse
                         ;; Re-check snapped S-expression MSE so emitted formula is verified
                         (let* ((sexp (symreg-emit-sexp re bp))
                                (smse (symreg-eval-mse sexp var-names xvecs yv nil)))
                           (if (and smse (<= smse (+ (* bmse 1.05d0) 1.0d-12)))
                               (record-cand sexp (make-array 0 :element-type 'double-float) smse)
                               (record-cand re bp bmse))))))))))
           (fit-subset (feat-subset)
             (let ((exprs (mapcar #'car feat-subset))
                   (cols (mapcar #'cdr feat-subset)))
               (multiple-value-bind (coeffs mse) (symreg-ols-fit cols yv)
                 (when (and coeffs mse)
                   (incf evaluated)
                   (multiple-value-bind (aexpr pvec) (symreg-build-affine-expr exprs coeffs)
                     (let* ((sexp (symreg-emit-sexp aexpr pvec))
                            (smse (symreg-eval-mse sexp var-names xvecs yv nil)))
                       (if (and smse (<= smse (+ (* mse 1.05d0) 1.0d-12)))
                           (record-cand sexp (make-array 0 :element-type 'double-float) smse)
                           (record-cand aexpr pvec mse)))))))))

          ;; Stage 1: Feature library + exact sparse OLS (1-term, 2-term, 3-term, greedy forward)
          (let* ((lib (symreg-build-feature-library var-names xvecs ops))
                 (bias (find 1 lib :key #'car))
                 (non-bias (remove bias lib :test #'eq))
                 (nnb (length non-bias)))
            ;; Pure constant baseline
            (when bias (fit-subset (list bias)))
            ;; Single basis feature (with and without intercept)
            (dolist (f non-bias)
              (fit-subset (list f))
              (when bias (fit-subset (list bias f))))
            ;; All pairs of non-bias features (with and without intercept)
            (when (<= nnb 24)
              (dotimes (i nnb)
                (let ((fi (nth i non-bias)))
                  (loop for j from (1+ i) below nnb do
                    (let ((fj (nth j non-bias)))
                      (fit-subset (list fi fj))
                      (when bias (fit-subset (list bias fi fj))))))))
            ;; Greedy forward orthogonal selection up to max-terms (plus backward pruning)
            (let ((selected (if bias (list bias) nil))
                  (remaining (copy-list non-bias)))
              (dotimes (step (min max-terms nnb))
                (declare (ignore step))
                (let ((best-f nil) (best-m 1.0d300))
                  (dolist (cand-f remaining)
                    (let ((sub (cons cand-f selected)))
                      (multiple-value-bind (c m) (symreg-ols-fit (mapcar #'cdr sub) yv)
                        (declare (ignore c))
                        (when (and m (< m best-m))
                          (setq best-m m best-f cand-f)))))
                  (unless best-f (return))
                  (push best-f selected)
                  (setq remaining (remove best-f remaining :test #'eq))
                  (fit-subset selected)
                  (when (<= best-m exact-tol) (return))))))

          ;; Stage 2: Parametric nonlinear templates (hinge knots, rational c0/(x+c1), shifted log2)
          ;; Plus ahead-of-time ISA/ABI/OS contextual priors when CONTEXT is supplied.
          (when (and ctx-priors (not best-exact))
            (dolist (p ctx-priors)
              (let ((pv (cdr p)))
                (when (and (numberp pv) (> pv 0.0d0))
                  (let ((cmse (symreg-eval-mse pv var-names xvecs yv nil)))
                    (when cmse (record-cand pv (make-array 0 :element-type 'double-float) cmse)))
                  (dolist (v var-names)
                    (when (member :max ops)
                      (let* ((he `(+ (* (:const 0) (max (- ,v ,pv) 0)) (:const 1)))
                             (ip (make-array 2 :element-type 'double-float :initial-contents (list 1.0d0 0.0d0))))
                        (eval-structural he ip)))
                    (when (member :div ops)
                      (eval-structural `(+ (* (:const 0) (/ ,v ,pv)) (:const 1)))))))))
          (unless best-exact
            (dolist (v var-names)
              (when (or (member 'hinge ops) (member 'max ops))
                ;; c0 + c1 * max(0, v - k)
                (let* ((idx (position v var-names :test #'eq))
                       (med (let ((vals (sort (loop for i below n collect (aref (aref xvecs i) idx)) #'<)))
                              (nth (floor n 2) vals))))
                  (eval-structural `(+ (:const 0 0.0d0) (* (:const 1 1.0d0) (hinge ,v (:const 2 ,med))))
                                   (adamw-to-f64-vec (list 0.0d0 1.0d0 med)))
                  (eval-structural `(+ (:const 0 0.0d0) (* (:const 1 1.0d0) ,v)
                                       (* (:const 2 1.0d0) (hinge ,v (:const 3 ,med))))
                                   (adamw-to-f64-vec (list 0.0d0 1.0d0 1.0d0 med)))))
              (when (member '/ ops)
                ;; c0 + c1 / (v + c2)
                (eval-structural `(+ (:const 0 0.0d0) (/ (:const 1 1.0d0) (+ ,v (:const 2 1.0d0))))
                                 (adamw-to-f64-vec (list 0.0d0 1.0d0 1.0d0))))
              (when (member 'log2 ops)
                ;; c0 + c1 * log2(v + c2)
                (eval-structural `(+ (:const 0 0.0d0) (* (:const 1 1.0d0) (log2 (+ ,v (:const 2 1.0d0)))))
                                 (adamw-to-f64-vec (list 0.0d0 1.0d0 1.0d0))))))

          ;; Stage 3: Beam + evolutionary structural search (skipped if exact low-complexity fit found)
          (unless (and best-exact (<= (getf best-exact :complexity) 10))
            (let ((beam (subseq (sort (copy-list all-cands) #'< :key (lambda (c) (getf c :score)))
                                0 (min beam-size (length all-cands)))))
              ;; Seed initial beam if sparse
              (dotimes (i (max 0 (- beam-size (length beam))))
                (declare (ignore i))
                (eval-structural (symreg-random-tree rng var-names ops (min 2 max-depth))))
              (dotimes (gen generations)
                (declare (ignore gen))
                (when (and best-exact (<= (getf best-exact :complexity) 12)) (return))
                (let* ((front (symreg-pareto-front all-cands))
                       (pool (append front
                                     (subseq (sort (copy-list all-cands) #'<
                                                   :key (lambda (c) (getf c :score)))
                                             0 (min beam-size (length all-cands))))))
                  (when (null pool) (return))
                  (dotimes (m (max 4 (floor beam-size 2)))
                    (declare (ignore m))
                    (let* ((pa (getf (symreg-rand-elt rng pool) :expr))
                           (child (if (and (> (length pool) 1) (= (symreg-rand-int rng 3) 0))
                                      (symreg-crossover rng pa (getf (symreg-rand-elt rng pool) :expr))
                                      (symreg-mutate rng pa var-names ops max-depth))))
                      (eval-structural child)))))))

          ;; Select Pareto front and best overall candidate
          (let* ((pareto (symreg-pareto-front all-cands))
                 (best (or best-exact
                           (first (sort (copy-list pareto) #'< :key (lambda (c) (getf c :bic))))
                           (first (sort (copy-list all-cands) #'< :key (lambda (c) (getf c :score)))))))
            (list :best best
                  :sexp (and best (getf best :sexp))
                  :mse (and best (getf best :mse))
                  :complexity (and best (getf best :complexity))
                  :params (and best (getf best :params))
                  :pareto pareto
                  :evaluated evaluated))))))

) ; eval-when

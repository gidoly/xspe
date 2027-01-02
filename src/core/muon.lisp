;;;; muon.lisp - general Muon matrix optimizer (Newton-Schulz orthogonalized momentum).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture-independent Muon optimizer (MomentUm Orthogonalized by
;;;; Newton-Schulz, Keller Jordan et al. 2024) for matrix-shaped parameter fits
;;;; (linear operators, bilinear forms, low-rank factorizations, multi-output
;;;; cost/latency/throughput tables).
;;;;
;;;; Core update on M x N matrix W:
;;;;   B <- mu * B + G
;;;;   U <- (if nesterov (+ G (* mu B)) B)
;;;;   O <- NewtonSchulz5(U)            ; polar-factor orthogonalization
;;;;   W <- W * (1 - lr * wd) - lr * sqrt(max(1, M/N)) * O
;;;;
;;;; Quintic Newton-Schulz recurrence on X (r x c with r <= c, transposing tall
;;;; matrices M > N before iteration and back after):
;;;;   X_0     = X / (||X||_F + eps)
;;;;   A_k     = X_k X_k^T
;;;;   B_k     = b * A_k + c * (A_k A_k)
;;;;   X_{k+1} = a * X_k + B_k X_k
;;;;
;;;; Two layers:
;;;;   1. Static-subset runtime kernels (MUON-STATE, MUON-RT-INIT,
;;;;      MUON-RT-MATMUL, MUON-RT-GRAM, MUON-RT-TRANSPOSE, MUON-RT-FROB-NORM,
;;;;      MUON-RT-ORTHO-ERR, MUON-RT-NEWTON-SCHULZ, MUON-RT-STEP), directly
;;;;      lowerable to C99 by ctil with zero runtime allocation.
;;;;   2. Compile-time arbitrary-dimension matrix & fitting API
;;;;      (MUON-NEWTON-SCHULZ, MUON-MAKE-OPT, MUON-STEP, MUON-MINIMIZE,
;;;;      MUON-FIT-LINEAR-OP, MUON-FIT-BILINEAR, MUON-FIT-FACTORIZE).

(in-package :core)

;;; ---- Constants -------------------------------------------------------------

(defconstant +muon-max-side+ 16
  "Maximum row or column dimension for static-subset MUON-STATE buffers.")
(defconstant +muon-max-elems+ 256
  "Maximum matrix element count (+MUON-MAX-SIDE+ * +MUON-MAX-SIDE+) in MUON-STATE.")

;; Standard tuned Muon quintic Newton-Schulz coefficients (rapid 5-step lifting).
(defconstant +muon-ns-a+ 3.4445d0 "Standard Muon quintic Newton-Schulz linear coefficient.")
(defconstant +muon-ns-b+ -4.7750d0 "Standard Muon quintic Newton-Schulz cubic coefficient.")
(defconstant +muon-ns-c+ 2.0315d0 "Standard Muon quintic Newton-Schulz quintic coefficient.")

;; Exact Taylor polar-factor quintic coefficients: 15/8, -10/8, 3/8 (fixed point s=1).
(defconstant +muon-exact-a+ 1.875d0 "Exact polar-factor quintic coefficient a = 15/8.")
(defconstant +muon-exact-b+ -1.25d0 "Exact polar-factor quintic coefficient b = -10/8.")
(defconstant +muon-exact-c+ 0.375d0 "Exact polar-factor quintic coefficient c = 3/8.")

;;; ---- Static-subset runtime struct & matrix kernels (C99-lowerable) ---------

(defstruct (muon-state (:conc-name mn-))
  "Zero-allocation Muon matrix optimizer & Newton-Schulz scratch buffers (C99-lowerable)."
  (rows 0 :type u32)
  (cols 0 :type u32)
  (step 0 :type u32)
  (lr 0.02d0 :type f64)
  (momentum 0.95d0 :type f64)
  (wd 0.0d0 :type f64)
  (eps 1.0d-7 :type f64)
  (ns-a 3.4445d0 :type f64)
  (ns-b -4.7750d0 :type f64)
  (ns-c 2.0315d0 :type f64)
  (ns-steps 5 :type u32)
  (polish-steps 0 :type u32)
  (nesterov 1 :type u32)
  (params (make-array 256 :element-type 'double-float :initial-element 0.0d0)
          :type (simple-array double-float (256)))
  (grad (make-array 256 :element-type 'double-float :initial-element 0.0d0)
        :type (simple-array double-float (256)))
  (buf (make-array 256 :element-type 'double-float :initial-element 0.0d0)
       :type (simple-array double-float (256)))
  (work-x (make-array 256 :element-type 'double-float :initial-element 0.0d0)
          :type (simple-array double-float (256)))
  (work-a (make-array 256 :element-type 'double-float :initial-element 0.0d0)
          :type (simple-array double-float (256)))
  (work-b (make-array 256 :element-type 'double-float :initial-element 0.0d0)
          :type (simple-array double-float (256)))
  (work-out (make-array 256 :element-type 'double-float :initial-element 0.0d0)
            :type (simple-array double-float (256))))

(defun muon-rt-init (st rows cols lr momentum wd ns-steps nesterov)
  "Initialize static-subset MUON-STATE for ROWS x COLS (each clamped to +MUON-MAX-SIDE+)."
  (declare (type muon-state st) (type u32 rows cols ns-steps nesterov)
           (type f64 lr momentum wd))
  (let* ((r (if (> rows +muon-max-side+) +muon-max-side+ rows))
         (c (if (> cols +muon-max-side+) +muon-max-side+ cols))
         (n (* r c))
         (p (mn-params st))
         (g (mn-grad st))
         (b (mn-buf st))
         (i 0))
    (declare (type u32 r c n i)
             (type (simple-array double-float (256)) p g b))
    (setf (mn-rows st) r
          (mn-cols st) c
          (mn-step st) 0
          (mn-lr st) lr
          (mn-momentum st) momentum
          (mn-wd st) wd
          (mn-eps st) 1.0d-7
          (mn-ns-a st) +muon-ns-a+
          (mn-ns-b st) +muon-ns-b+
          (mn-ns-c st) +muon-ns-c+
          (mn-ns-steps st) ns-steps
          (mn-polish-steps st) 0
          (mn-nesterov st) nesterov)
    (loop while (< i n) do
      (setf (aref p i) 0.0d0
            (aref g i) 0.0d0
            (aref b i) 0.0d0)
      (setq i (1+ i)))
    n))

(defun muon-rt-zero-grad (st)
  "Zero the active gradient buffer of ST."
  (declare (type muon-state st))
  (let ((n (* (mn-rows st) (mn-cols st)))
        (g (mn-grad st))
        (i 0))
    (declare (type u32 n i) (type (simple-array double-float (256)) g))
    (loop while (< i n) do
      (setf (aref g i) 0.0d0)
      (setq i (1+ i)))
    0))

(defun muon-rt-frob-norm (mat n)
  "Frobenius norm of the first N entries of MAT."
  (declare (type (simple-array double-float (256)) mat) (type u32 n))
  (let ((acc 0.0d0) (i 0))
    (declare (type f64 acc) (type u32 i))
    (loop while (< i n) do
      (let ((v (aref mat i)))
        (declare (type f64 v))
        (setq acc (+ acc (* v v))))
      (setq i (1+ i)))
    (sqrt acc)))

(defun muon-rt-transpose (src dst rows cols)
  "Transpose ROWS x COLS row-major SRC into COLS x ROWS row-major DST."
  (declare (type (simple-array double-float (256)) src dst) (type u32 rows cols))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i rows) do
      (let ((j 0))
        (declare (type u32 j))
        (loop while (< j cols) do
          (setf (aref dst (+ (* j rows) i))
                (aref src (+ (* i cols) j)))
          (setq j (1+ j))))
      (setq i (1+ i))))
  0)

(defun muon-rt-matmul (a b out m k n)
  "Multiply M x K matrix A by K x N matrix B into M x N matrix OUT."
  (declare (type (simple-array double-float (256)) a b out) (type u32 m k n))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i m) do
      (let ((j 0)
            (row-a (* i k))
            (row-o (* i n)))
        (declare (type u32 j row-a row-o))
        (loop while (< j n) do
          (let ((acc 0.0d0) (p 0))
            (declare (type f64 acc) (type u32 p))
            (loop while (< p k) do
              (setq acc (+ acc (* (aref a (+ row-a p)) (aref b (+ (* p n) j)))))
              (setq p (1+ p)))
            (setf (aref out (+ row-o j)) acc))
          (setq j (1+ j))))
      (setq i (1+ i))))
  0)

(defun muon-rt-gram (x gram r c)
  "Compute R x R Gram matrix GRAM = X * X^T for R x C matrix X."
  (declare (type (simple-array double-float (256)) x gram) (type u32 r c))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i r) do
      (let ((j i)
            (ri (* i c)))
        (declare (type u32 j ri))
        (loop while (< j r) do
          (let ((rj (* j c))
                (acc 0.0d0)
                (p 0))
            (declare (type u32 rj p) (type f64 acc))
            (loop while (< p c) do
              (setq acc (+ acc (* (aref x (+ ri p)) (aref x (+ rj p)))))
              (setq p (1+ p)))
            (setf (aref gram (+ (* i r) j)) acc
                  (aref gram (+ (* j r) i)) acc))
          (setq j (1+ j))))
      (setq i (1+ i))))
  0)

(defun muon-rt-ortho-err (mat rows cols)
  "Orthogonality error ||M M^T - I_r||_F (for ROWS <= COLS) or ||M^T M - I_c||_F (for ROWS > COLS)."
  (declare (type (simple-array double-float (256)) mat) (type u32 rows cols))
  (let ((err2 0.0d0))
    (declare (type f64 err2))
    (if (<= rows cols)
        (let ((i 0))
          (declare (type u32 i))
          (loop while (< i rows) do
            (let ((j 0) (ri (* i cols)))
              (declare (type u32 j ri))
              (loop while (< j rows) do
                (let ((rj (* j cols)) (dot 0.0d0) (k 0))
                  (declare (type u32 rj k) (type f64 dot))
                  (loop while (< k cols) do
                    (setq dot (+ dot (* (aref mat (+ ri k)) (aref mat (+ rj k)))))
                    (setq k (1+ k)))
                  (let ((diff (if (= i j) (- dot 1.0d0) dot)))
                    (declare (type f64 diff))
                    (setq err2 (+ err2 (* diff diff)))))
                (setq j (1+ j))))
            (setq i (1+ i))))
        (let ((i 0))
          (declare (type u32 i))
          (loop while (< i cols) do
            (let ((j 0))
              (declare (type u32 j))
              (loop while (< j cols) do
                (let ((dot 0.0d0) (k 0))
                  (declare (type u32 k) (type f64 dot))
                  (loop while (< k rows) do
                    (setq dot (+ dot (* (aref mat (+ (* k cols) i))
                                        (aref mat (+ (* k cols) j)))))
                    (setq k (1+ k)))
                  (let ((diff (if (= i j) (- dot 1.0d0) dot)))
                    (declare (type f64 diff))
                    (setq err2 (+ err2 (* diff diff)))))
                (setq j (1+ j))))
            (setq i (1+ i)))))
    (sqrt err2)))

(defun muon-rt-rms-scale (rows cols)
  "Muon aspect-ratio RMS scaling factor sqrt(max(1, ROWS / COLS))."
  (declare (type u32 rows cols))
  (if (or (= cols 0) (<= rows cols))
      1.0d0
      (sqrt (/ (float rows 1.0d0) (float cols 1.0d0)))))

(defun muon-rt-ns-iter (x a b tmp r c ca cb cc)
  "Perform one quintic Newton-Schulz step X <- ca*X + (cb*A + cc*A^2)*X where A = X*X^T."
  (declare (type (simple-array double-float (256)) x a b tmp)
           (type u32 r c) (type f64 ca cb cc))
  (muon-rt-gram x a r c)
  (muon-rt-matmul a a b r r r)
  ;; B <- cb*A + cc*(A*A)
  (let ((rr (* r r)) (i 0))
    (declare (type u32 rr i))
    (loop while (< i rr) do
      (setf (aref b i) (+ (* cb (aref a i)) (* cc (aref b i))))
      (setq i (1+ i))))
  ;; TMP <- B * X
  (muon-rt-matmul b x tmp r r c)
  ;; X <- ca * X + TMP
  (let ((rc (* r c)) (i 0))
    (declare (type u32 rc i))
    (loop while (< i rc) do
      (setf (aref x i) (+ (* ca (aref x i)) (aref tmp i)))
      (setq i (1+ i))))
  0)

(defun muon-rt-newton-schulz (st)
  "Orthogonalize ST's WORK-OUT buffer (ROWS x COLS) in-place via quintic Newton-Schulz.
   Handles tall matrices (ROWS > COLS) cleanly via transpose, Frobenius-normalizes before
   iteration, runs NS-STEPS with (NS-A, NS-B, NS-C) and optional POLISH-STEPS exact steps.
   Returns pre-normalization Frobenius norm."
  (declare (type muon-state st))
  (let* ((rows (mn-rows st))
         (cols (mn-cols st))
         (n (* rows cols))
         (tall (if (> rows cols) 1 0))
         (r (if (= tall 1) cols rows))
         (c (if (= tall 1) rows cols))
         (src (mn-work-out st))
         (wx (mn-work-x st))
         (wa (mn-work-a st))
         (wb (mn-work-b st))
         (eps (mn-eps st))
         (norm (muon-rt-frob-norm src n)))
    (declare (type u32 rows cols n tall r c)
             (type f64 eps norm)
             (type (simple-array double-float (256)) src wx wa wb))
    (when (<= norm eps)
      (let ((i 0))
        (declare (type u32 i))
        (loop while (< i n) do
          (setf (aref src i) 0.0d0)
          (setq i (1+ i))))
      (return-from muon-rt-newton-schulz 0.0d0))
    ;; Copy (or transpose if tall) and Frobenius-normalize into WX
    (let ((inv-n (/ 1.0d0 (+ norm eps))))
      (declare (type f64 inv-n))
      (if (= tall 1)
          (progn
            (muon-rt-transpose src wx rows cols)
            (let ((i 0))
              (declare (type u32 i))
              (loop while (< i n) do
                (setf (aref wx i) (* (aref wx i) inv-n))
                (setq i (1+ i)))))
          (let ((i 0))
            (declare (type u32 i))
            (loop while (< i n) do
              (setf (aref wx i) (* (aref src i) inv-n))
              (setq i (1+ i))))))
    ;; Quintic Newton-Schulz iterations (uses SRC as temporary scratch)
    (let ((k 0) (steps (mn-ns-steps st))
          (ca (mn-ns-a st)) (cb (mn-ns-b st)) (cc (mn-ns-c st)))
      (declare (type u32 k steps) (type f64 ca cb cc))
      (loop while (< k steps) do
        (muon-rt-ns-iter wx wa wb src r c ca cb cc)
        (setq k (1+ k))))
    ;; Optional exact polar-factor polish steps (15/8, -10/8, 3/8)
    (let ((k 0) (psteps (mn-polish-steps st)))
      (declare (type u32 k psteps))
      (loop while (< k psteps) do
        (muon-rt-ns-iter wx wa wb src r c +muon-exact-a+ +muon-exact-b+ +muon-exact-c+)
        (setq k (1+ k))))
    ;; Copy or transpose back into SRC (MN-WORK-OUT)
    (if (= tall 1)
        (muon-rt-transpose wx src r c)
        (let ((i 0))
          (declare (type u32 i))
          (loop while (< i n) do
            (setf (aref src i) (aref wx i))
            (setq i (1+ i)))))
    norm))

(defun muon-rt-step (st eff-lr)
  "Perform one Muon step on ST using learning rate EFF-LR:
   Nesterov/heavy-ball momentum -> Newton-Schulz orthogonalization ->
   RMS aspect scaling sqrt(max(1, M/N)) + decoupled weight decay.
   Returns pre-orthogonalization momentum Frobenius norm."
  (declare (type muon-state st) (type f64 eff-lr))
  (let* ((rows (mn-rows st))
         (cols (mn-cols st))
         (n (* rows cols))
         (mu (mn-momentum st))
         (nest (mn-nesterov st))
         (wd-fac (- 1.0d0 (* eff-lr (mn-wd st))))
         (step-scale (* eff-lr (muon-rt-rms-scale rows cols)))
         (p (mn-params st))
         (g (mn-grad st))
         (b (mn-buf st))
         (out (mn-work-out st))
         (i 0))
    (declare (type u32 rows cols n nest i)
             (type f64 mu wd-fac step-scale)
             (type (simple-array double-float (256)) p g b out))
    (setf (mn-step st) (+ (mn-step st) 1))
    ;; Momentum accumulation
    (loop while (< i n) do
      (let* ((gi (aref g i))
             (bi (+ (* mu (aref b i)) gi))
             (ui (if (/= nest 0) (+ gi (* mu bi)) bi)))
        (declare (type f64 gi bi ui))
        (setf (aref b i) bi
              (aref out i) ui))
      (setq i (1+ i)))
    ;; Orthogonalize update in OUT
    (let ((unorm (muon-rt-newton-schulz st)))
      (declare (type f64 unorm))
      (setq i 0)
      (loop while (< i n) do
        (setf (aref p i) (- (* (aref p i) wd-fac) (* step-scale (aref out i))))
        (setq i (1+ i)))
      unorm)))

;;; ---- Compile-time arbitrary-dimension matrix & Muon fitting API ------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun muon-mat-make (rows cols &optional (init 0.0d0))
    "Allocate a ROWS x COLS flat row-major double-float matrix."
    (make-array (* rows cols) :element-type 'double-float :initial-element (float init 1.0d0)))

  (defun muon-mat-ref (mat cols i j)
    (aref mat (+ (* i cols) j)))

  (defun muon-mat-set (mat cols i j val)
    (setf (aref mat (+ (* i cols) j)) (float val 1.0d0)))

  (defun muon-mat-copy (mat)
    (let* ((n (length mat))
           (dst (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dotimes (i n dst)
        (setf (aref dst i) (float (elt mat i) 1.0d0)))))

  (defun muon-mat-frob-norm (mat)
    "Frobenius norm ||MAT||_F."
    (let ((acc 0.0d0) (n (length mat)))
      (dotimes (i n (sqrt acc))
        (let ((v (aref mat i))) (incf acc (* v v))))))

  (defun muon-mat-transpose (mat rows cols)
    "Return COLS x ROWS transpose of ROWS x COLS matrix MAT."
    (let ((out (muon-mat-make cols rows)))
      (dotimes (i rows out)
        (dotimes (j cols)
          (setf (aref out (+ (* j rows) i))
                (aref mat (+ (* i cols) j)))))))

  (defun muon-mat-mul (a b m k n)
    "Return M x N product A (M x K) * B (K x N)."
    (let ((out (muon-mat-make m n)))
      (dotimes (i m out)
        (let ((ri (* i k)) (ro (* i n)))
          (dotimes (j n)
            (let ((acc 0.0d0))
              (dotimes (p k)
                (incf acc (* (aref a (+ ri p)) (aref b (+ (* p n) j)))))
              (setf (aref out (+ ro j)) acc)))))))

  (defun muon-mat-gram (x r c)
    "Return R x R Gram matrix X * X^T for R x C matrix X."
    (let ((g (muon-mat-make r r)))
      (dotimes (i r g)
        (let ((ri (* i c)))
          (loop for j from i below r do
            (let ((rj (* j c)) (acc 0.0d0))
              (dotimes (p c)
                (incf acc (* (aref x (+ ri p)) (aref x (+ rj p)))))
              (setf (aref g (+ (* i r) j)) acc
                    (aref g (+ (* j r) i)) acc)))))))

  (defun muon-mat-ortho-err (mat rows cols)
    "Orthogonality error ||M M^T - I_r||_F (ROWS <= COLS) or ||M^T M - I_c||_F (ROWS > COLS)."
    (let* ((m (if (> rows cols) (muon-mat-transpose mat rows cols) mat))
           (r (min rows cols))
           (c (max rows cols))
           (g (muon-mat-gram m r c))
           (err2 0.0d0))
      (dotimes (i r (sqrt err2))
        (dotimes (j r)
          (let ((diff (- (aref g (+ (* i r) j)) (if (= i j) 1.0d0 0.0d0))))
            (incf err2 (* diff diff)))))))

  (defun muon-ns-step-vec (x r c ca cb cc)
    "One quintic Newton-Schulz iteration on R x C matrix X."
    (let* ((a (muon-mat-gram x r c))
           (aa (muon-mat-mul a a r r r))
           (rr (* r r))
           (b (muon-mat-make r r)))
      (dotimes (i rr)
        (setf (aref b i) (+ (* cb (aref a i)) (* cc (aref aa i)))))
      (let* ((bx (muon-mat-mul b x r r c))
             (rc (* r c))
             (out (muon-mat-make r c)))
        (dotimes (i rc out)
          (setf (aref out i) (+ (* ca (aref x i)) (aref bx i)))))))

  (defun muon-newton-schulz (mat rows cols
                             &key (steps 5) (a +muon-ns-a+) (b +muon-ns-b+) (c +muon-ns-c+)
                                  (polish 0) (eps 1.0d-7))
    "Compute polar-factor orthogonalization of ROWS x COLS matrix MAT via quintic
     Newton-Schulz iteration. Automatically transposes tall matrices (ROWS > COLS) so
     Gram products stay minimal (min(M,N) x min(M,N)), Frobenius-normalizes before
     iteration, runs STEPS iterations with (A, B, C), and optionally POLISH exact
     polar-factor steps (15/8, -10/8, 3/8) to drive singular values to 1.0."
    (let* ((src (muon-mat-copy mat))
           (n (* rows cols))
           (norm (muon-mat-frob-norm src))
           (ef (float eps 1.0d0)))
      (when (<= norm ef)
        (return-from muon-newton-schulz (muon-mat-make rows cols 0.0d0)))
      (let* ((tall (> rows cols))
             (r (if tall cols rows))
             (col (if tall rows cols))
             (x (if tall (muon-mat-transpose src rows cols) src))
             (inv-n (/ 1.0d0 (+ norm ef)))
             (ca (float a 1.0d0))
             (cb (float b 1.0d0))
             (cc (float c 1.0d0)))
        (dotimes (i n)
          (setf (aref x i) (* (aref x i) inv-n)))
        (dotimes (k (max 0 (round steps)))
          (declare (ignore k))
          (setq x (muon-ns-step-vec x r col ca cb cc)))
        (dotimes (k (max 0 (round polish)))
          (declare (ignore k))
          (setq x (muon-ns-step-vec x r col +muon-exact-a+ +muon-exact-b+ +muon-exact-c+)))
        (if tall (muon-mat-transpose x r col) x))))

  (defstruct (muon-opt (:conc-name mno-))
    "Arbitrary-dimension compile-time Muon optimizer state."
    (rows 0)
    (cols 0)
    (step-count 0)
    (lr 0.02d0)
    (min-lr 0.0d0)
    (momentum 0.95d0)
    (nesterov t)
    (wd 0.0d0)
    (ns-steps 5)
    (polish 0)
    (ns-a +muon-ns-a+)
    (ns-b +muon-ns-b+)
    (ns-c +muon-ns-c+)
    (eps 1.0d-7)
    (schedule :const)
    (total-steps 1000)
    params
    buf)

  (defun muon-opt-params (opt) (mno-params opt))
  (defun muon-opt-buf (opt) (mno-buf opt))
  (defun muon-opt-rows (opt) (mno-rows opt))
  (defun muon-opt-cols (opt) (mno-cols opt))
  (defun muon-opt-step-count (opt) (mno-step-count opt))

  (defun muon-make-opt (params rows cols
                        &key (lr 0.02d0) (momentum 0.95d0) (nesterov t) (wd 0.0d0)
                             (ns-steps 5) (polish 0)
                             (a +muon-ns-a+) (b +muon-ns-b+) (c +muon-ns-c+)
                             (eps 1.0d-7) (schedule :const) (min-lr 0.0d0)
                             (total-steps 1000))
    "Create a compile-time MUON-OPT for a ROWS x COLS matrix initialized from PARAMS."
    (let ((pv (muon-mat-copy params)))
      (unless (= (length pv) (* rows cols))
        (error "muon-make-opt: length ~D does not match ~Dx~D" (length pv) rows cols))
      (make-muon-opt
       :rows rows :cols cols :step-count 0
       :lr (float lr 1.0d0) :min-lr (float min-lr 1.0d0)
       :momentum (float momentum 1.0d0) :nesterov (and nesterov t)
       :wd (float wd 1.0d0) :ns-steps (max 1 (round ns-steps))
       :polish (max 0 (round polish))
       :ns-a (float a 1.0d0) :ns-b (float b 1.0d0) :ns-c (float c 1.0d0)
       :eps (float eps 1.0d0) :schedule schedule
       :total-steps (max 1 (round total-steps))
       :params pv
       :buf (muon-mat-make rows cols 0.0d0))))

  (defun muon-schedule-lr (opt)
    "Compute scheduled learning rate for MUON-OPT at current step."
    (let* ((step (mno-step-count opt))
           (base (mno-lr opt))
           (min-lr (mno-min-lr opt))
           (tot (max 1 (mno-total-steps opt)))
           (sched (mno-schedule opt)))
      (cond
        ((or (eq sched :const) (<= tot 1)) base)
        ((eq sched :linear)
         (let ((prog (min 1.0d0 (/ (float step 1.0d0) (float (1- tot) 1.0d0)))))
           (+ base (* (- min-lr base) prog))))
        ((eq sched :cosine)
         (let ((prog (min 1.0d0 (/ (float step 1.0d0) (float (1- tot) 1.0d0)))))
           (+ min-lr (* 0.5d0 (- base min-lr) (+ 1.0d0 (cos (* +adamw-pi+ prog)))))))
        (t base))))

  (defun muon-step (opt grad &key lr)
    "Apply one Muon update step to OPT with matrix gradient GRAD.
     Returns (values params grad-frob-norm eff-lr)."
    (let* ((r (mno-rows opt))
           (c (mno-cols opt))
           (n (* r c))
           (gv (muon-mat-copy grad))
           (eff-lr (float (or lr (muon-schedule-lr opt)) 1.0d0))
           (mu (mno-momentum opt))
           (nest (mno-nesterov opt))
           (wd-fac (- 1.0d0 (* eff-lr (mno-wd opt))))
           (scale (* eff-lr (sqrt (max 1.0d0 (/ (float r 1.0d0) (float (max 1 c) 1.0d0))))))
           (p (mno-params opt))
           (b (mno-buf opt))
           (u (muon-mat-make r c))
           (gnorm (muon-mat-frob-norm gv)))
      (unless (= (length gv) n)
        (error "muon-step: grad length ~D does not match ~Dx~D" (length gv) r c))
      (setf (mno-step-count opt) (1+ (mno-step-count opt)))
      (dotimes (i n)
        (let* ((gi (aref gv i))
               (bi (+ (* mu (aref b i)) gi))
               (ui (if nest (+ gi (* mu bi)) bi)))
          (setf (aref b i) bi
                (aref u i) ui)))
      (let ((ortho (muon-newton-schulz u r c
                                       :steps (mno-ns-steps opt)
                                       :a (mno-ns-a opt)
                                       :b (mno-ns-b opt)
                                       :c (mno-ns-c opt)
                                       :polish (mno-polish opt)
                                       :eps (mno-eps opt))))
        (dotimes (i n)
          (setf (aref p i) (- (* (aref p i) wd-fac) (* scale (aref ortho i))))))
      (values p gnorm eff-lr)))

  (defun muon-minimize (init-params rows cols loss-and-grad-fn
                        &key (steps 1000) (lr 0.05d0) (momentum 0.95d0) (nesterov t)
                             (wd 0.0d0) (ns-steps 5) (polish 0)
                             (a +muon-ns-a+) (b +muon-ns-b+) (c +muon-ns-c+)
                             (eps 1.0d-7) (schedule :cosine) (min-lr 1.0d-4)
                             (tol 1.0d-12) (grad-tol 1.0d-9) (keep-best t))
    "Minimize matrix objective LOSS-AND-GRAD-FN over ROWS x COLS matrix using Muon."
    (let* ((opt (muon-make-opt init-params rows cols
                               :lr lr :momentum momentum :nesterov nesterov :wd wd
                               :ns-steps ns-steps :polish polish :a a :b b :c c :eps eps
                               :schedule schedule :min-lr min-lr :total-steps steps))
           (best-p (muon-mat-copy (mno-params opt)))
           (best-loss 1.0d300)
           (last-loss 1.0d300)
           (last-gnorm 1.0d300)
           (steps-run 0)
           (converged nil))
      (dotimes (s steps)
        (multiple-value-bind (loss grad) (funcall loss-and-grad-fn (mno-params opt))
          (let ((lf (float loss 1.0d0)))
            (setq last-loss lf)
            (when (and (adamw-finite-p lf) (< lf best-loss))
              (setq best-loss lf
                    best-p (muon-mat-copy (mno-params opt))))
            (multiple-value-bind (np gnorm) (muon-step opt grad)
              (declare (ignore np))
              (setq last-gnorm gnorm
                    steps-run (1+ s))
              (when (or (<= lf tol) (<= gnorm grad-tol))
                (setq converged t)
                (return))))))
      (multiple-value-bind (floss fgrad) (funcall loss-and-grad-fn (mno-params opt))
        (declare (ignore fgrad))
        (let ((lf (float floss 1.0d0)))
          (setq last-loss lf)
          (when (and (adamw-finite-p lf) (< lf best-loss))
            (setq best-loss lf
                  best-p (muon-mat-copy (mno-params opt))))))
      (list :params (if keep-best best-p (muon-mat-copy (mno-params opt)))
            :rows rows :cols cols
            :loss (if keep-best best-loss last-loss)
            :final-loss last-loss
            :steps steps-run
            :grad-norm last-gnorm
            :converged converged)))

  (defun muon-resolve-context (context &key isa abi os tls cost-model)
    "Resolve ahead-of-time solver context plist from CONTEXT and/or explicit
     :ISA, :ABI, :OS, :TLS, :COST-MODEL keys via CORE:DERIVE-SOLVER-CONTEXT."
    (cond
      ((fboundp 'adamw-resolve-context)
        (funcall 'adamw-resolve-context context
                 :isa isa :abi abi :os os :tls tls :cost-model cost-model))
      ((and (null context) (not (or isa abi os tls cost-model))) nil)
      ((and (fboundp 'derive-solver-context) (or isa abi os tls cost-model))
        (funcall 'derive-solver-context :isa isa :abi abi :os os :tls tls
                 :cost-model cost-model :extra context))
      (t context)))

  (defun muon-context-feature-vec (ctx &optional (keys t))
    "Extract a double-float feature vector and matching key list from solver context CTX
     via CORE:SOLVER-CONTEXT-NUMERIC-FEATURES / CORE:SOLVER-CONTEXT-FACT."
    (if (fboundp 'adamw-context-feature-vec)
        (funcall 'adamw-context-feature-vec ctx keys)
        (values (make-array 0 :element-type 'double-float :initial-element 0.0d0) nil)))

  (defun muon-context-prior-matrix (ctx rows cols &key prior-matrix prior-keys prior-map)
    "Build a ROWS x COLS prior matrix and boolean mask from PRIOR-MATRIX or PRIOR-KEYS
     resolved against solver context CTX. PRIOR-KEYS may be a flat sequence of length
     ROWS*COLS or a sequence of ROWS row-sequences of length COLS (NIL leaves an entry unanchored).
     Returns (values pmat pmask any-p)."
    (let* ((n (* rows cols))
           (pmat (muon-mat-make rows cols 0.0d0))
           (pmask (make-array n :initial-element nil))
           (any-p nil))
      (cond
        (prior-matrix
         (let ((src (muon-mat-copy prior-matrix)))
           (dotimes (i (min n (length src)))
             (setf (aref pmat i) (aref src i)
                   (aref pmask i) t
                   any-p t))))
        ((and ctx prior-keys)
         (let ((nested-p (and (= (length prior-keys) rows)
                              (> rows 0)
                              (or (listp (elt prior-keys 0)) (vectorp (elt prior-keys 0))))))
           (if nested-p
               (dotimes (i rows)
                 (let ((row (elt prior-keys i)))
                   (dotimes (j (min cols (length row)))
                     (let* ((k (elt row j))
                            (v (cond ((numberp k) (float k 1.0d0))
                                     ((and k (fboundp 'adamw-context-term-prior))
                                      (funcall 'adamw-context-term-prior ctx k prior-map))
                                     (t nil))))
                       (when v
                         (setf (aref pmat (+ (* i cols) j)) v
                               (aref pmask (+ (* i cols) j)) t
                               any-p t))))))
               (dotimes (idx (min n (length prior-keys)))
                 (let* ((k (elt prior-keys idx))
                        (v (cond ((numberp k) (float k 1.0d0))
                                 ((and k (fboundp 'adamw-context-term-prior))
                                  (funcall 'adamw-context-term-prior ctx k prior-map))
                                 (t nil))))
                   (when v
                     (setf (aref pmat idx) v
                           (aref pmask idx) t
                           any-p t))))))))
      (values pmat pmask any-p)))

  (defun muon-append-ctx-rows (rows ctx-fvec)
    "Return a copy of row array ROWS with double-float vector CTX-FVEC appended to each row."
    (let* ((n (length rows))
           (cf-len (length ctx-fvec))
           (out (make-array n)))
      (dotimes (k n out)
        (let* ((src (aref rows k))
               (slen (length src))
               (aug (make-array (+ slen cf-len) :element-type 'double-float :initial-element 0.0d0)))
          (dotimes (j slen) (setf (aref aug j) (aref src j)))
          (dotimes (j cf-len) (setf (aref aug (+ slen j)) (aref ctx-fvec j)))
          (setf (aref out k) aug)))))

  (defun muon-fit-linear-op (xs ys &key (lr 0.08d0) (steps 1500) (momentum 0.90d0)
                                        (nesterov t) (wd 0.0d0) (schedule :cosine)
                                        (min-lr 1.0d-4) (ns-steps 5) (polish 0)
                                        context isa abi os tls cost-model
                                        context-features prior-keys prior-matrix
                                        prior-map (prior-strength 0.0d0) init-weights)
    "Fit multi-output linear operator Y_k ~ W X_k (W is D_out x D_in) using Muon.
     XS is a sequence of N input vectors (length D_in), YS is a sequence of N target vectors (length D_out).
     Optional CONTEXT (or :ISA/:ABI/:OS/:TLS/:COST-MODEL via CORE:DERIVE-SOLVER-CONTEXT) supports:
       - :CONTEXT-FEATURES (T or list of fact keys) to append contextual numeric features to X_k;
       - :PRIOR-KEYS / :PRIOR-MATRIX to warm-start W and, when :PRIOR-STRENGTH > 0, apply L2 prior
         regularization 0.5*prior-strength*(W_ij - P_ij)^2.
     Returns (:weights :rows :cols :mse :max-err :steps ...)."
    (let* ((ctx (muon-resolve-context context :isa isa :abi abi :os os
                                      :tls tls :cost-model cost-model))
           (n (length xs))
           (xrows0 (let ((arr (make-array n)))
                     (dotimes (i n arr) (setf (aref arr i) (adamw-to-f64-vec (elt xs i))))))
           (yrows (let ((arr (make-array n)))
                    (dotimes (i n arr) (setf (aref arr i) (adamw-to-f64-vec (elt ys i))))))
           (ctx-fvec nil)
           (ctx-fnames nil))
      (when (and ctx context-features)
        (multiple-value-setq (ctx-fvec ctx-fnames)
          (muon-context-feature-vec ctx context-features)))
      (let* ((xrows (if (and ctx-fvec (> (length ctx-fvec) 0))
                        (muon-append-ctx-rows xrows0 ctx-fvec)
                        xrows0))
             (din (length (aref xrows 0)))
             (dout (length (aref yrows 0)))
             (inv-n (/ 1.0d0 (float (max 1 n) 1.0d0)))
             (ps (float prior-strength 1.0d0)))
        (multiple-value-bind (pmat pmask has-prior)
            (muon-context-prior-matrix ctx dout din
                                       :prior-matrix prior-matrix
                                       :prior-keys prior-keys
                                       :prior-map prior-map)
          (let* ((has-prior-reg (and has-prior (> ps 0.0d0)))
                 (init (cond (init-weights (muon-mat-copy init-weights))
                             (has-prior (muon-mat-copy pmat))
                             (t (muon-mat-make dout din 0.0d0))))
                 (total (* dout din))
                 (res (muon-minimize
                       init dout din
                       (lambda (w)
                         (let ((loss 0.0d0)
                               (g (muon-mat-make dout din 0.0d0)))
                           (dotimes (k n)
                             (let ((xk (aref xrows k))
                                   (yk (aref yrows k)))
                               (dotimes (i dout)
                                 (let ((pred 0.0d0) (ri (* i din)))
                                   (dotimes (j din)
                                     (incf pred (* (aref w (+ ri j)) (aref xk j))))
                                   (let ((err (- pred (aref yk i))))
                                     (incf loss (* 0.5d0 inv-n err err))
                                     (let ((we (* inv-n err)))
                                       (dotimes (j din)
                                         (incf (aref g (+ ri j)) (* we (aref xk j))))))))))
                           (when has-prior-reg
                             (dotimes (idx total)
                               (when (aref pmask idx)
                                 (let ((diff (- (aref w idx) (aref pmat idx))))
                                   (incf loss (* 0.5d0 ps diff diff))
                                   (incf (aref g idx) (* ps diff))))))
                           (values loss g)))
                       :steps steps :lr lr :momentum momentum :nesterov nesterov
                       :wd wd :schedule schedule :min-lr min-lr
                       :ns-steps ns-steps :polish polish))
                 (w (getf res :params))
                 (sq-err 0.0d0)
                 (max-err 0.0d0)
                 (cnt (* n dout)))
            (dotimes (k n)
              (let ((xk (aref xrows k)) (yk (aref yrows k)))
                (dotimes (i dout)
                  (let ((pred 0.0d0) (ri (* i din)))
                    (dotimes (j din) (incf pred (* (aref w (+ ri j)) (aref xk j))))
                    (let ((ae (abs (- pred (aref yk i)))))
                      (incf sq-err (* ae ae))
                      (when (> ae max-err) (setq max-err ae)))))))
            (append (list :weights w :rows dout :cols din
                          :mse (/ sq-err (float (max 1 cnt) 1.0d0))
                          :max-err max-err
                          :steps (getf res :steps))
                    (when ctx (list :context ctx))
                    (when ctx-fnames (list :context-feature-names ctx-fnames))))))))

  (defun muon-fit-bilinear (xs zs ys &key (lr 0.08d0) (steps 1500) (momentum 0.90d0)
                                          (nesterov t) (wd 0.0d0) (schedule :cosine)
                                          (min-lr 1.0d-4) (ns-steps 5) (polish 0)
                                          context isa abi os tls cost-model
                                          context-x-features context-z-features
                                          prior-keys prior-matrix prior-map
                                          (prior-strength 0.0d0) init-weights)
    "Fit bilinear model y_k ~ x_k^T W z_k (W is D_x x D_z) using Muon.
     Optional CONTEXT (or :ISA/:ABI/:OS/:TLS/:COST-MODEL via CORE:DERIVE-SOLVER-CONTEXT) supports
     feature enrichment (:CONTEXT-X-FEATURES / :CONTEXT-Z-FEATURES) and prior warm-start /
     L2 regularization (:PRIOR-KEYS / :PRIOR-MATRIX / :PRIOR-STRENGTH).
     Returns (:weights :rows :cols :mse :max-err :steps ...)."
    (let* ((ctx (muon-resolve-context context :isa isa :abi abi :os os
                                      :tls tls :cost-model cost-model))
           (n (length ys))
           (xrows0 (let ((arr (make-array n)))
                     (dotimes (i n arr) (setf (aref arr i) (adamw-to-f64-vec (elt xs i))))))
           (zrows0 (let ((arr (make-array n)))
                     (dotimes (i n arr) (setf (aref arr i) (adamw-to-f64-vec (elt zs i))))))
           (yv (adamw-to-f64-vec ys))
           (ctx-xvec nil) (ctx-xnames nil)
           (ctx-zvec nil) (ctx-znames nil))
      (when (and ctx context-x-features)
        (multiple-value-setq (ctx-xvec ctx-xnames)
          (muon-context-feature-vec ctx context-x-features)))
      (when (and ctx context-z-features)
        (multiple-value-setq (ctx-zvec ctx-znames)
          (muon-context-feature-vec ctx context-z-features)))
      (let* ((xrows (if (and ctx-xvec (> (length ctx-xvec) 0))
                        (muon-append-ctx-rows xrows0 ctx-xvec)
                        xrows0))
             (zrows (if (and ctx-zvec (> (length ctx-zvec) 0))
                        (muon-append-ctx-rows zrows0 ctx-zvec)
                        zrows0))
             (dx (length (aref xrows 0)))
             (dz (length (aref zrows 0)))
             (inv-n (/ 1.0d0 (float (max 1 n) 1.0d0)))
             (ps (float prior-strength 1.0d0)))
        (multiple-value-bind (pmat pmask has-prior)
            (muon-context-prior-matrix ctx dx dz
                                       :prior-matrix prior-matrix
                                       :prior-keys prior-keys
                                       :prior-map prior-map)
          (let* ((has-prior-reg (and has-prior (> ps 0.0d0)))
                 (init (cond (init-weights (muon-mat-copy init-weights))
                             (has-prior (muon-mat-copy pmat))
                             (t (muon-mat-make dx dz 0.0d0))))
                 (total (* dx dz))
                 (res (muon-minimize
                       init dx dz
                       (lambda (w)
                         (let ((loss 0.0d0)
                               (g (muon-mat-make dx dz 0.0d0)))
                           (dotimes (k n)
                             (let ((xk (aref xrows k))
                                   (zk (aref zrows k))
                                   (pred 0.0d0))
                               (dotimes (i dx)
                                 (let ((xi (aref xk i)) (ri (* i dz)))
                                   (dotimes (j dz)
                                     (incf pred (* xi (aref w (+ ri j)) (aref zk j))))))
                               (let* ((err (- pred (aref yv k)))
                                      (we (* inv-n err)))
                                 (incf loss (* 0.5d0 inv-n err err))
                                 (dotimes (i dx)
                                   (let ((wxi (* we (aref xk i))) (ri (* i dz)))
                                     (dotimes (j dz)
                                       (incf (aref g (+ ri j)) (* wxi (aref zk j)))))))))
                           (when has-prior-reg
                             (dotimes (idx total)
                               (when (aref pmask idx)
                                 (let ((diff (- (aref w idx) (aref pmat idx))))
                                   (incf loss (* 0.5d0 ps diff diff))
                                   (incf (aref g idx) (* ps diff))))))
                           (values loss g)))
                       :steps steps :lr lr :momentum momentum :nesterov nesterov
                       :wd wd :schedule schedule :min-lr min-lr
                       :ns-steps ns-steps :polish polish))
                 (w (getf res :params))
                 (sq-err 0.0d0)
                 (max-err 0.0d0))
            (dotimes (k n)
              (let ((xk (aref xrows k)) (zk (aref zrows k)) (pred 0.0d0))
                (dotimes (i dx)
                  (let ((xi (aref xk i)) (ri (* i dz)))
                    (dotimes (j dz)
                      (incf pred (* xi (aref w (+ ri j)) (aref zk j))))))
                (let ((ae (abs (- pred (aref yv k)))))
                  (incf sq-err (* ae ae))
                  (when (> ae max-err) (setq max-err ae)))))
            (append (list :weights w :rows dx :cols dz
                          :mse (/ sq-err (float (max 1 n) 1.0d0))
                          :max-err max-err
                          :steps (getf res :steps))
                    (when ctx (list :context ctx))
                    (when ctx-xnames (list :context-x-feature-names ctx-xnames))
                    (when ctx-znames (list :context-z-feature-names ctx-znames))))))))

  (defun muon-det-init (rows cols seed &optional (scale 0.5d0))
    "Deterministic pseudo-random matrix initialization (LCG, zero OS randomness)."
    (let ((m (muon-mat-make rows cols))
          (state (logand (max 1 (round seed)) #x7FFFFFFF))
          (n (* rows cols)))
      (dotimes (i n m)
        (setq state (mod (+ (* state 1103515245) 12345) #x80000000))
        (let ((u (- (/ (float (ash state -15) 1.0d0) 32768.0d0) 1.0d0)))
          (setf (aref m i) (* scale u))))))

  (defun muon-fit-factorize (target rows cols rank
                             &key (lr 0.08d0) (steps 1500) (momentum 0.90d0)
                                  (nesterov t) (wd 0.0d0) (schedule :cosine)
                                  (min-lr 1.0d-4) (ns-steps 5) (polish 0) (seed 42)
                                  context isa abi os tls cost-model)
    "Low-rank matrix factorization TARGET (ROWS x COLS) ~ U (ROWS x RANK) * V (RANK x COLS)
     using coupled Muon optimizers on U and V.
     Optional CONTEXT (or :ISA/:ABI/:OS/:TLS/:COST-MODEL via CORE:DERIVE-SOLVER-CONTEXT)
     allows RANK :AUTO/NIL to default from contextual :ISSUE-WIDTH and attaches :CONTEXT.
     Returns (:u :v :approx :rows :cols :rank :mse :rel-err :steps ...)."
    (let* ((ctx (muon-resolve-context context :isa isa :abi abi :os os
                                      :tls tls :cost-model cost-model))
           (tgt (muon-mat-copy target))
           (eff-rank (if (or (null rank) (eq rank :auto))
                         (let ((iw (and ctx (fboundp 'solver-context-fact)
                                        (funcall 'solver-context-fact ctx :issue-width nil))))
                           (if (and (numberp iw) (> iw 0)) (round iw) 2))
                         (round rank)))
           (r (max 1 (min eff-rank (min rows cols))))
           (u0 (muon-det-init rows r seed 0.5d0))
           (v0 (muon-det-init r cols (+ (* seed 131) 17) 0.5d0))
           (opt-u (muon-make-opt u0 rows r :lr lr :momentum momentum :nesterov nesterov
                                 :wd wd :ns-steps ns-steps :polish polish
                                 :schedule schedule :min-lr min-lr :total-steps steps))
           (opt-v (muon-make-opt v0 r cols :lr lr :momentum momentum :nesterov nesterov
                                 :wd wd :ns-steps ns-steps :polish polish
                                 :schedule schedule :min-lr min-lr :total-steps steps))
           (n (* rows cols))
           (inv-n (/ 1.0d0 (float (max 1 n) 1.0d0)))
           (best-u (muon-mat-copy u0))
           (best-v (muon-mat-copy v0))
           (best-mse 1.0d300)
           (steps-run 0))
      (dotimes (s steps)
        (let* ((u (mno-params opt-u))
               (v (mno-params opt-v))
               (uv (muon-mat-mul u v rows r cols))
               (err (muon-mat-make rows cols))
               (sq 0.0d0))
          (dotimes (i n)
            (let ((e (- (aref uv i) (aref tgt i))))
              (setf (aref err i) (* inv-n e))
              (incf sq (* e e))))
          (let ((mse (* inv-n sq)))
            (when (< mse best-mse)
              (setq best-mse mse
                    best-u (muon-mat-copy u)
                    best-v (muon-mat-copy v)))
            (setq steps-run (1+ s))
            (when (<= mse 1.0d-14) (return))
            ;; dL/dU = err * V^T, dL/dV = U^T * err
            (let* ((vt (muon-mat-transpose v r cols))
                   (ut (muon-mat-transpose u rows r))
                   (gu (muon-mat-mul err vt rows cols r))
                   (gv (muon-mat-mul ut err r rows cols)))
              (muon-step opt-u gu)
              (muon-step opt-v gv)))))
      (let* ((approx (muon-mat-mul best-u best-v rows r cols))
             (tgt-norm (max 1.0d-12 (muon-mat-frob-norm tgt)))
             (diff-sq 0.0d0))
        (dotimes (i n)
          (let ((d (- (aref approx i) (aref tgt i))))
            (incf diff-sq (* d d))))
        (append (list :u best-u :v best-v :approx approx
                      :rows rows :cols cols :rank r
                      :mse (/ diff-sq (float (max 1 n) 1.0d0))
                      :rel-err (/ (sqrt diff-sq) tgt-norm)
                      :steps steps-run)
                (when ctx (list :context ctx))))))

) ; eval-when

;;;; adamw.lisp - general AdamW optimizer and parameter fitting kernels.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture-independent decoupled weight-decay adaptive moment optimizer
;;;; (AdamW, Loshchilov & Hutter 2019) for fitting parameter vectors against
;;;; arbitrary differentiable objectives and residuals (cost models, latency,
;;;; throughput, power, microarchitectural or analytical models).
;;;;
;;;; Two layers:
;;;;   1. Static-subset runtime kernels (ADAMW-STATE, ADAMW-RT-INIT,
;;;;      ADAMW-RT-LR-SCHEDULE, ADAMW-RT-CLIP-GRAD, ADAMW-RT-STEP,
;;;;      ADAMW-RT-PREDICT-LINEAR, ADAMW-RT-ACCUM-RESIDUAL) with fixed-size
;;;;      typed double-float arrays and zero runtime allocation, directly
;;;;      lowerable to C99 by ctil.
;;;;   2. Compile-time high-level Common Lisp API (ADAMW-MAKE-OPT, ADAMW-STEP,
;;;;      ADAMW-MINIMIZE, ADAMW-NUMERICAL-GRAD, ADAMW-FIT-LINEAR,
;;;;      ADAMW-FIT-POLY, ADAMW-FIT-NONLINEAR, ADAMW-FIT-COST-TERMS) over
;;;;      arbitrary dimensions for build-time parameter estimation.

(in-package :core)

;;; ---- Constants (shared by static-subset runtime and compile-time layers) ---

(defconstant +adamw-max-dim+ 64
  "Maximum parameter vector length stored in a static-subset ADAMW-STATE.")

(defconstant +adamw-sched-const+ 0 "Constant learning rate.")
(defconstant +adamw-sched-linear+ 1 "Linear learning rate decay to min-lr.")
(defconstant +adamw-sched-cosine+ 2 "Cosine annealing learning rate decay to min-lr.")
(defconstant +adamw-sched-warmup-cosine+ 3 "Linear warmup (10% of steps) then cosine decay to min-lr.")

(defconstant +adamw-loss-l2+ 0 "Squared error loss 0.5 * (pred - target)^2.")
(defconstant +adamw-loss-huber+ 1 "Huber robust loss with threshold delta.")
(defconstant +adamw-loss-l1+ 2 "Absolute error loss |pred - target|.")

(defconstant +adamw-pi+ 3.141592653589793d0 "Double-precision pi for cosine schedules.")

;;; ---- Static-subset runtime struct & kernels (C99-lowerable) ----------------

(defstruct (adamw-state (:conc-name aw-))
  "Zero-allocation AdamW parameter, gradient, and moment buffers (C99-lowerable)."
  (dim 0 :type u32)
  (step 0 :type u32)
  (lr 0.01d0 :type f64)
  (beta1 0.9d0 :type f64)
  (beta2 0.999d0 :type f64)
  (eps 1.0d-8 :type f64)
  (wd 0.0d0 :type f64)
  (clip-norm 0.0d0 :type f64)
  (beta1-pow 1.0d0 :type f64)
  (beta2-pow 1.0d0 :type f64)
  (params (make-array 64 :element-type 'double-float :initial-element 0.0d0)
          :type (simple-array double-float (64)))
  (grad (make-array 64 :element-type 'double-float :initial-element 0.0d0)
        :type (simple-array double-float (64)))
  (m (make-array 64 :element-type 'double-float :initial-element 0.0d0)
     :type (simple-array double-float (64)))
  (v (make-array 64 :element-type 'double-float :initial-element 0.0d0)
     :type (simple-array double-float (64))))

(defun adamw-rt-init (st dim lr beta1 beta2 eps wd clip-norm)
  "Initialize ST for DIM parameters (clamped to +ADAMW-MAX-DIM+) and zero buffers."
  (declare (type adamw-state st) (type u32 dim)
           (type f64 lr beta1 beta2 eps wd clip-norm))
  (let ((n (if (> dim +adamw-max-dim+) +adamw-max-dim+ dim))
        (p (aw-params st))
        (g (aw-grad st))
        (m (aw-m st))
        (v (aw-v st)))
    (declare (type u32 n)
             (type (simple-array double-float (64)) p g m v))
    (setf (aw-dim st) n
          (aw-step st) 0
          (aw-lr st) lr
          (aw-beta1 st) beta1
          (aw-beta2 st) beta2
          (aw-eps st) eps
          (aw-wd st) wd
          (aw-clip-norm st) clip-norm
          (aw-beta1-pow st) 1.0d0
          (aw-beta2-pow st) 1.0d0)
    (let ((i 0))
      (declare (type u32 i))
      (loop while (< i n) do
        (setf (aref p i) 0.0d0
              (aref g i) 0.0d0
              (aref m i) 0.0d0
              (aref v i) 0.0d0)
        (setq i (1+ i))))
    n))

(defun adamw-rt-zero-grad (st)
  "Zero the active gradient buffer of ST."
  (declare (type adamw-state st))
  (let ((n (aw-dim st))
        (g (aw-grad st))
        (i 0))
    (declare (type u32 n i) (type (simple-array double-float (64)) g))
    (loop while (< i n) do
      (setf (aref g i) 0.0d0)
      (setq i (1+ i)))
    0))

(defun adamw-rt-lr-schedule (base-lr min-lr step total-steps mode)
  "Evaluate learning rate schedule MODE (+ADAMW-SCHED-*+) at 0-based STEP."
  (declare (type f64 base-lr min-lr) (type u32 step total-steps mode))
  (when (or (= mode +adamw-sched-const+) (<= total-steps 1))
    (return-from adamw-rt-lr-schedule base-lr))
  (let ((denom (float (1- total-steps) 1.0d0)))
    (declare (type f64 denom))
    (cond
      ((= mode +adamw-sched-linear+)
       (let ((t-frac (/ (float step 1.0d0) denom)))
         (declare (type f64 t-frac))
         (when (> t-frac 1.0d0) (setq t-frac 1.0d0))
         (+ base-lr (* (- min-lr base-lr) t-frac))))
      ((= mode +adamw-sched-cosine+)
       (let ((t-frac (/ (float step 1.0d0) denom)))
         (declare (type f64 t-frac))
         (when (> t-frac 1.0d0) (setq t-frac 1.0d0))
         (+ min-lr (* 0.5d0 (- base-lr min-lr) (+ 1.0d0 (cos (* +adamw-pi+ t-frac)))))))
      ((= mode +adamw-sched-warmup-cosine+)
       (let ((wu (floor total-steps 10)))
         (declare (type u32 wu))
         (when (< wu 1) (setq wu 1))
         (if (< step wu)
             (* base-lr (/ (float (1+ step) 1.0d0) (float wu 1.0d0)))
             (let* ((rem (if (> total-steps wu) (- total-steps wu) 1))
                    (t-frac (/ (float (- step wu) 1.0d0) (float rem 1.0d0))))
               (declare (type u32 rem) (type f64 t-frac))
               (when (> t-frac 1.0d0) (setq t-frac 1.0d0))
               (+ min-lr (* 0.5d0 (- base-lr min-lr) (+ 1.0d0 (cos (* +adamw-pi+ t-frac)))))))))
      (t base-lr))))

(defun adamw-rt-grad-norm (st)
  "Compute the L2 norm of the active gradient vector in ST."
  (declare (type adamw-state st))
  (let ((n (aw-dim st))
        (g (aw-grad st))
        (sum 0.0d0)
        (i 0))
    (declare (type u32 n i) (type f64 sum)
             (type (simple-array double-float (64)) g))
    (loop while (< i n) do
      (let ((gi (aref g i)))
        (declare (type f64 gi))
        (setq sum (+ sum (* gi gi))))
      (setq i (1+ i)))
    (sqrt sum)))

(defun adamw-rt-clip-grad (st)
  "Clip active gradient vector in ST to global L2 norm AW-CLIP-NORM if > 0.
   Returns the pre-clip gradient L2 norm."
  (declare (type adamw-state st))
  (let ((norm (adamw-rt-grad-norm st))
        (max-norm (aw-clip-norm st)))
    (declare (type f64 norm max-norm))
    (when (and (> max-norm 0.0d0) (> norm max-norm))
      (let ((scale (/ max-norm norm))
            (n (aw-dim st))
            (g (aw-grad st))
            (i 0))
        (declare (type f64 scale) (type u32 n i)
                 (type (simple-array double-float (64)) g))
        (loop while (< i n) do
          (setf (aref g i) (* (aref g i) scale))
          (setq i (1+ i)))))
    norm))

(defun adamw-rt-step (st eff-lr)
  "Perform one decoupled AdamW step on ST using learning rate EFF-LR.
   Applies optional gradient clipping, updates first and second moments with
   exact bias corrections (1 - beta1^t, 1 - beta2^t), and applies decoupled
   weight decay directly to parameters. Returns pre-clip gradient L2 norm."
  (declare (type adamw-state st) (type f64 eff-lr))
  (let* ((gnorm (adamw-rt-clip-grad st))
         (n (aw-dim st))
         (b1 (aw-beta1 st))
         (b2 (aw-beta2 st))
         (one-b1 (- 1.0d0 b1))
         (one-b2 (- 1.0d0 b2))
         (eps (aw-eps st))
         (wd-fac (- 1.0d0 (* eff-lr (aw-wd st))))
         (b1p (* (aw-beta1-pow st) b1))
         (b2p (* (aw-beta2-pow st) b2))
         (bc1 (- 1.0d0 b1p))
         (bc2 (- 1.0d0 b2p))
         (p (aw-params st))
         (g (aw-grad st))
         (m (aw-m st))
         (v (aw-v st))
         (i 0))
    (declare (type f64 gnorm b1 b2 one-b1 one-b2 eps wd-fac b1p b2p bc1 bc2)
             (type u32 n i)
             (type (simple-array double-float (64)) p g m v))
    (setf (aw-step st) (+ (aw-step st) 1)
          (aw-beta1-pow st) b1p
          (aw-beta2-pow st) b2p)
    (loop while (< i n) do
      (let* ((gi (aref g i))
             (mi (+ (* b1 (aref m i)) (* one-b1 gi)))
             (vi (+ (* b2 (aref v i)) (* one-b2 (* gi gi))))
             (mhat (/ mi bc1))
             (vhat (/ vi bc2))
             (wi (aref p i)))
        (declare (type f64 gi mi vi mhat vhat wi))
        (setf (aref m i) mi
              (aref v i) vi
              (aref p i) (- (* wi wd-fac) (* eff-lr (/ mhat (+ (sqrt vhat) eps))))))
      (setq i (1+ i)))
    gnorm))

(defun adamw-rt-predict-linear (st feat nfeat)
  "Compute dot product params[0..NFEAT-1] . feat[0..NFEAT-1]."
  (declare (type adamw-state st)
           (type (simple-array double-float (64)) feat)
           (type u32 nfeat))
  (let ((n (if (< nfeat (aw-dim st)) nfeat (aw-dim st)))
        (p (aw-params st))
        (acc 0.0d0)
        (i 0))
    (declare (type u32 n i) (type f64 acc)
             (type (simple-array double-float (64)) p))
    (loop while (< i n) do
      (setq acc (+ acc (* (aref p i) (aref feat i))))
      (setq i (1+ i)))
    acc))

(defun adamw-rt-accum-residual (st feat nfeat pred target loss-kind huber-delta weight)
  "Accumulate weighted gradient of LOSS-KIND (+ADAMW-LOSS-*+) for residual
   (PRED - TARGET) into ST's gradient buffer for linear model features FEAT.
   Returns weighted scalar loss contribution."
  (declare (type adamw-state st)
           (type (simple-array double-float (64)) feat)
           (type u32 nfeat loss-kind)
           (type f64 pred target huber-delta weight))
  (let* ((r (- pred target))
         (ar (abs r))
         (loss 0.0d0)
         (dpred 0.0d0))
    (declare (type f64 r ar loss dpred))
    (cond
      ((= loss-kind +adamw-loss-huber+)
       (if (<= ar huber-delta)
           (setq loss (* 0.5d0 (* r r))
                 dpred r)
           (setq loss (* huber-delta (- ar (* 0.5d0 huber-delta)))
                 dpred (if (< r 0.0d0) (- huber-delta) huber-delta))))
      ((= loss-kind +adamw-loss-l1+)
       (setq loss ar
             dpred (cond ((> r 0.0d0) 1.0d0)
                         ((< r 0.0d0) -1.0d0)
                         (t 0.0d0))))
      (t
       (setq loss (* 0.5d0 (* r r))
             dpred r)))
    (let ((n (if (< nfeat (aw-dim st)) nfeat (aw-dim st)))
          (g (aw-grad st))
          (w-dpred (* weight dpred))
          (i 0))
      (declare (type u32 n i) (type f64 w-dpred)
               (type (simple-array double-float (64)) g))
      (loop while (< i n) do
        (setf (aref g i) (+ (aref g i) (* w-dpred (aref feat i))))
        (setq i (1+ i))))
    (* weight loss)))

;;; ---- Compile-time general optimizer & fitting helpers ----------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defstruct (adamw-opt (:conc-name awo-))
    "Arbitrary-dimension compile-time AdamW optimizer state."
    (dim 0)
    (step-count 0)
    (lr 0.01d0)
    (min-lr 0.0d0)
    (beta1 0.9d0)
    (beta2 0.999d0)
    (eps 1.0d-8)
    (wd 0.0d0)
    (clip-norm 0.0d0)
    (schedule :const)
    (total-steps 1000)
    (warmup-steps 0)
    (beta1-pow 1.0d0)
    (beta2-pow 1.0d0)
    params
    m
    v)

  (defun adamw-opt-params (opt) (awo-params opt))
  (defun adamw-opt-m (opt) (awo-m opt))
  (defun adamw-opt-v (opt) (awo-v opt))
  (defun adamw-opt-step-count (opt) (awo-step-count opt))

  (defun adamw-to-f64-vec (seq)
    "Copy any numeric sequence SEQ into a fresh (simple-array double-float (*))."
    (let* ((n (length seq))
           (out (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (if (listp seq)
          (let ((i 0))
            (dolist (x seq out)
              (setf (aref out i) (float x 1.0d0))
              (incf i)))
          (dotimes (i n out)
            (setf (aref out i) (float (aref seq i) 1.0d0))))))

  (defun adamw-copy-f64-vec (src)
    "Return a fresh copy of double-float vector SRC."
    (let* ((n (length src))
           (dst (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dotimes (i n dst)
        (setf (aref dst i) (aref src i)))))

  (defun adamw-finite-p (x)
    "True when X is a finite real number (not NaN or Inf)."
    (and (numberp x)
         (let ((d (float x 1.0d0)))
           (and (= d d) (< (abs d) 1.0d300)))))

  (defun adamw-make-opt (params &key (lr 0.01d0) (beta1 0.9d0) (beta2 0.999d0)
                                     (eps 1.0d-8) (wd 0.0d0) (clip-norm 0.0d0)
                                     (schedule :const) (min-lr 0.0d0)
                                     (total-steps 1000) (warmup-steps 0))
    "Create an ADAMW-OPT initialized from sequence PARAMS."
    (let* ((pv (adamw-to-f64-vec params))
           (n (length pv)))
      (make-adamw-opt
       :dim n
       :step-count 0
       :lr (float lr 1.0d0)
       :min-lr (float min-lr 1.0d0)
       :beta1 (float beta1 1.0d0)
       :beta2 (float beta2 1.0d0)
       :eps (float eps 1.0d0)
       :wd (float wd 1.0d0)
       :clip-norm (float clip-norm 1.0d0)
       :schedule schedule
       :total-steps (max 1 (round total-steps))
       :warmup-steps (max 0 (round warmup-steps))
       :beta1-pow 1.0d0
       :beta2-pow 1.0d0
       :params pv
       :m (make-array n :element-type 'double-float :initial-element 0.0d0)
       :v (make-array n :element-type 'double-float :initial-element 0.0d0))))

  (defun adamw-schedule-lr (opt &optional step-override)
    "Compute the scheduled learning rate for OPT at its current step (or STEP-OVERRIDE)."
    (let* ((step (or step-override (awo-step-count opt)))
           (base (awo-lr opt))
           (min-lr (awo-min-lr opt))
           (tot (max 1 (awo-total-steps opt)))
           (sched (awo-schedule opt))
           (wu (awo-warmup-steps opt)))
      (cond
        ((or (eq sched :const) (<= tot 1)) base)
        ((and (> wu 0) (< step wu))
         (* base (/ (float (1+ step) 1.0d0) (float wu 1.0d0))))
        ((eq sched :linear)
         (let* ((rem (max 1 (- tot 1 wu)))
                (prog (min 1.0d0 (max 0.0d0 (/ (float (- step wu) 1.0d0) (float rem 1.0d0))))))
           (+ base (* (- min-lr base) prog))))
        ((or (eq sched :cosine) (eq sched :warmup-cosine))
         (let* ((eff-wu (if (and (eq sched :warmup-cosine) (zerop wu))
                            (max 1 (floor tot 10))
                            wu)))
           (if (< step eff-wu)
               (* base (/ (float (1+ step) 1.0d0) (float eff-wu 1.0d0)))
               (let* ((rem (max 1 (- tot 1 eff-wu)))
                      (prog (min 1.0d0 (max 0.0d0 (/ (float (- step eff-wu) 1.0d0) (float rem 1.0d0))))))
                 (+ min-lr (* 0.5d0 (- base min-lr) (+ 1.0d0 (cos (* +adamw-pi+ prog)))))))))
        (t base))))

  (defun adamw-step (opt grad &key lr wd-mask)
    "Apply one decoupled AdamW step to OPT with gradient sequence GRAD.
     Optional WD-MASK is a sequence of booleans (NIL skips weight decay on that coordinate,
     e.g., an intercept term). Returns (values params pre-clip-grad-norm eff-lr)."
    (let* ((n (awo-dim opt))
           (gv (adamw-to-f64-vec grad))
           (eff-lr (float (or lr (adamw-schedule-lr opt)) 1.0d0))
           (b1 (awo-beta1 opt))
           (b2 (awo-beta2 opt))
           (one-b1 (- 1.0d0 b1))
           (one-b2 (- 1.0d0 b2))
           (eps (awo-eps opt))
           (wd (awo-wd opt))
           (clip (awo-clip-norm opt))
           (p (awo-params opt))
           (m (awo-m opt))
           (v (awo-v opt))
           (gnorm2 0.0d0))
      (unless (= (length gv) n)
        (error "adamw-step: gradient length ~D does not match parameter dim ~D" (length gv) n))
      (dotimes (i n)
        (let ((gi (aref gv i)))
          (incf gnorm2 (* gi gi))))
      (let* ((gnorm (sqrt gnorm2))
             (gscale (if (and (> clip 0.0d0) (> gnorm clip)) (/ clip gnorm) 1.0d0))
             (b1p (* (awo-beta1-pow opt) b1))
             (b2p (* (awo-beta2-pow opt) b2))
             (bc1 (- 1.0d0 b1p))
             (bc2 (- 1.0d0 b2p)))
        (setf (awo-step-count opt) (1+ (awo-step-count opt))
              (awo-beta1-pow opt) b1p
              (awo-beta2-pow opt) b2p)
        (dotimes (i n)
          (let* ((gi (* (aref gv i) gscale))
                 (mi (+ (* b1 (aref m i)) (* one-b1 gi)))
                 (vi (+ (* b2 (aref v i)) (* one-b2 (* gi gi))))
                 (mhat (/ mi bc1))
                 (vhat (/ vi bc2))
                 (apply-wd (or (null wd-mask) (elt wd-mask i)))
                 (wi (aref p i))
                 (w-dec (if apply-wd (* wi (- 1.0d0 (* eff-lr wd))) wi)))
            (setf (aref m i) mi
                  (aref v i) vi
                  (aref p i) (- w-dec (* eff-lr (/ mhat (+ (sqrt vhat) eps)))))))
        (values p gnorm eff-lr))))

  (defun adamw-numerical-grad (fn params &key (h 1.0d-6))
    "Compute central finite-difference gradient of scalar function FN at PARAMS."
    (let* ((pv (adamw-to-f64-vec params))
           (n (length pv))
           (g (make-array n :element-type 'double-float :initial-element 0.0d0))
           (hh (float h 1.0d0))
           (inv2h (/ 0.5d0 hh)))
      (dotimes (i n g)
        (let ((orig (aref pv i)))
          (setf (aref pv i) (+ orig hh))
          (let ((fp (float (funcall fn pv) 1.0d0)))
            (setf (aref pv i) (- orig hh))
            (let ((fm (float (funcall fn pv) 1.0d0)))
              (setf (aref pv i) orig)
              (setf (aref g i) (* (- fp fm) inv2h))))))))

  (defun adamw-minimize (init-params loss-and-grad-fn
                         &key (steps 1000) (lr 0.05d0) (beta1 0.9d0) (beta2 0.999d0)
                              (eps 1.0d-8) (wd 0.0d0) (clip-norm 0.0d0)
                              (schedule :const) (min-lr 0.0d0) (warmup-steps 0)
                              (tol 1.0d-12) (grad-tol 1.0d-9) (patience 0)
                              (keep-best t) wd-mask)
    "Minimize objective LOSS-AND-GRAD-FN using AdamW starting from INIT-PARAMS.
     LOSS-AND-GRAD-FN takes a double-float vector and returns (values loss grad-vec).
     Returns a plist (:params :loss :final-loss :steps :grad-norm :converged)."
    (let* ((opt (adamw-make-opt init-params
                                :lr lr :beta1 beta1 :beta2 beta2 :eps eps
                                :wd wd :clip-norm clip-norm :schedule schedule
                                :min-lr min-lr :total-steps steps
                                :warmup-steps warmup-steps))
           (best-params (adamw-copy-f64-vec (awo-params opt)))
           (best-loss 1.0d300)
           (last-loss 1.0d300)
           (last-gnorm 1.0d300)
           (steps-run 0)
           (no-improve 0)
           (converged nil))
      (dotimes (s steps)
        (multiple-value-bind (loss grad) (funcall loss-and-grad-fn (awo-params opt))
          (let ((lf (float loss 1.0d0)))
            (setq last-loss lf)
            (when (and (adamw-finite-p lf) (< lf best-loss))
              (setq best-loss lf
                    best-params (adamw-copy-f64-vec (awo-params opt))
                    no-improve 0))
            (when (and (adamw-finite-p lf) (>= lf best-loss))
              (incf no-improve))
            (multiple-value-bind (new-p gnorm) (adamw-step opt grad :wd-mask wd-mask)
              (declare (ignore new-p))
              (setq last-gnorm gnorm
                    steps-run (1+ s))
              (when (or (<= lf tol) (<= gnorm grad-tol))
                (setq converged t)
                (return))
              (when (and (> patience 0) (>= no-improve patience))
                (return))))))
      ;; Evaluate final point so best-loss reflects the last step too.
      (multiple-value-bind (floss fgrad) (funcall loss-and-grad-fn (awo-params opt))
        (declare (ignore fgrad))
        (let ((lf (float floss 1.0d0)))
          (setq last-loss lf)
          (when (and (adamw-finite-p lf) (< lf best-loss))
            (setq best-loss lf
                  best-params (adamw-copy-f64-vec (awo-params opt))))))
      (list :params (if keep-best best-params (adamw-copy-f64-vec (awo-params opt)))
            :loss (if keep-best best-loss last-loss)
            :final-loss last-loss
            :steps steps-run
            :grad-norm last-gnorm
            :converged converged)))

  (defun adamw-residual-loss-and-deriv (r loss huber-delta)
    "Return (values loss dloss/dr) for residual R = pred - target."
    (let ((ar (abs r)))
      (case loss
        (:huber
         (if (<= ar huber-delta)
             (values (* 0.5d0 r r) r)
             (values (* huber-delta (- ar (* 0.5d0 huber-delta)))
                     (if (< r 0.0d0) (- huber-delta) huber-delta))))
        (:l1
         (values ar (cond ((> r 0.0d0) 1.0d0) ((< r 0.0d0) -1.0d0) (t 0.0d0))))
        (t
         (values (* 0.5d0 r r) r)))))

  (defun adamw-eval-metrics (preds targets)
    "Compute (:mse :mae :max-err :r2) for predicted vs target double-float sequences."
    (let* ((n (length targets))
           (sum-sq 0.0d0)
           (sum-abs 0.0d0)
           (max-err 0.0d0)
           (mean-y 0.0d0))
      (dotimes (i n)
        (incf mean-y (float (elt targets i) 1.0d0)))
      (setq mean-y (if (> n 0) (/ mean-y (float n 1.0d0)) 0.0d0))
      (let ((ss-tot 0.0d0))
        (dotimes (i n)
          (let* ((y (float (elt targets i) 1.0d0))
                 (p (float (elt preds i) 1.0d0))
                 (e (- p y))
                 (ae (abs e))
                 (dy (- y mean-y)))
            (incf sum-sq (* e e))
            (incf sum-abs ae)
            (when (> ae max-err) (setq max-err ae))
            (incf ss-tot (* dy dy))))
        (let ((mse (if (> n 0) (/ sum-sq (float n 1.0d0)) 0.0d0))
              (mae (if (> n 0) (/ sum-abs (float n 1.0d0)) 0.0d0))
              (r2 (cond
                    ((> ss-tot 1.0d-15) (- 1.0d0 (/ sum-sq ss-tot)))
                    ((<= sum-sq 1.0d-15) 1.0d0)
                    (t 0.0d0))))
          (list :mse mse :mae mae :max-err max-err :r2 r2)))))

  (defun adamw-resolve-context (context &key isa abi os tls cost-model)
    "Resolve ahead-of-time solver context plist from CONTEXT and/or explicit
     :ISA, :ABI, :OS, :TLS, :COST-MODEL keys via CORE:DERIVE-SOLVER-CONTEXT.
     Returns NIL when no contextual inputs are provided."
    (let* ((ctx-plist (and (consp context) context))
           (has-keys (or isa abi os tls cost-model))
           (ctx-has-spec (and ctx-plist
                              (not (getf ctx-plist :word-mask))
                              (or (getf ctx-plist :isa)
                                  (getf ctx-plist :abi)
                                  (getf ctx-plist :os)
                                  (getf ctx-plist :tls)
                                  (getf ctx-plist :cost-model)))))
      (cond
        ((and (null ctx-plist) (not has-keys)) nil)
        ((and (fboundp 'derive-solver-context) (or has-keys ctx-has-spec))
         (funcall 'derive-solver-context
                  :isa (or isa (and ctx-plist (getf ctx-plist :isa)))
                  :abi (or abi (and ctx-plist (getf ctx-plist :abi)))
                  :os (or os (and ctx-plist (getf ctx-plist :os)))
                  :tls (or tls (and ctx-plist (getf ctx-plist :tls)))
                  :cost-model (or cost-model (and ctx-plist (getf ctx-plist :cost-model)))
                  :extra ctx-plist))
        (t ctx-plist))))

  (defun adamw-context-feature-vec (ctx &optional (keys t))
    "Extract a double-float feature vector and matching key list from solver context CTX
     via CORE:SOLVER-CONTEXT-NUMERIC-FEATURES / CORE:SOLVER-CONTEXT-FACT.
     KEYS may be T (all numeric features in CTX) or an explicit list of fact keywords.
     Returns (values f64-vec key-list)."
    (if (null ctx)
        (values (make-array 0 :element-type 'double-float :initial-element 0.0d0) nil)
        (let ((num-feats (when (fboundp 'solver-context-numeric-features)
                           (funcall 'solver-context-numeric-features ctx))))
          (cond
            ((eq keys t)
             (let* ((klist (mapcar #'car num-feats))
                    (vec (make-array (length num-feats) :element-type 'double-float :initial-element 0.0d0)))
               (loop for pair in num-feats for idx from 0 do
                 (setf (aref vec idx) (float (cdr pair) 1.0d0)))
               (values vec klist)))
            ((consp keys)
             (let* ((n (length keys))
                    (vec (make-array n :element-type 'double-float :initial-element 0.0d0)))
               (loop for k in keys for idx from 0 do
                 (let* ((hit (assoc k num-feats :test #'eq))
                        (raw (cond
                               (hit (cdr hit))
                               ((fboundp 'solver-context-fact) (funcall 'solver-context-fact ctx k nil))
                               (t (getf ctx k nil)))))
                   (setf (aref vec idx)
                         (cond ((numberp raw) (float raw 1.0d0))
                               ((eq raw t) 1.0d0)
                               (t 0.0d0)))))
               (values vec (copy-list keys))))
            (t (values (make-array 0 :element-type 'double-float :initial-element 0.0d0) nil))))))

  (defun adamw-context-term-prior (ctx key &optional prior-map)
    "Look up an ahead-of-time numeric prior for KEY in solver context CTX.
     Checks PRIOR-MAP (alist or plist), direct fact KEY, derived KEY-LAT fact,
     and SOLVER-CONTEXT-NUMERIC-FEATURES. Returns a double-float or NIL."
    (when (and ctx key)
      (labels ((lookup-ctx (k)
                 (when k
                   (let ((v (if (fboundp 'solver-context-fact)
                                (funcall 'solver-context-fact ctx k nil)
                                (getf ctx k nil))))
                     (cond ((numberp v) (float v 1.0d0))
                           ((fboundp 'solver-context-numeric-features)
                            (let ((hit (assoc k (funcall 'solver-context-numeric-features ctx) :test #'eq)))
                              (and hit (numberp (cdr hit)) (float (cdr hit) 1.0d0))))
                           (t nil)))))
               (lookup-map (k)
                 (cond ((null prior-map) nil)
                       ((consp (car prior-map)) (cdr (assoc k prior-map :test #'eq)))
                       (t (getf prior-map k nil)))))
        (let ((mapped (lookup-map key)))
          (cond
            ((numberp mapped) (float mapped 1.0d0))
            ((keywordp mapped) (lookup-ctx mapped))
            ((numberp key) (float key 1.0d0))
            ((symbolp key)
             (or (lookup-ctx key)
                 (let ((lat-k (find-symbol (concatenate 'string (symbol-name key) "-LAT") :keyword)))
                   (and lat-k (lookup-ctx lat-k)))))
            (t nil))))))

  (defun adamw-context-priors (ctx keys &optional prior-map)
    "Resolve numeric priors from CTX for sequence KEYS.
     Returns (values prior-vec mask-vec alist) where MASK-VEC[j] is T iff KEYS[j] had a prior."
    (let* ((d (length keys))
           (pvec (make-array d :element-type 'double-float :initial-element 0.0d0))
           (mvec (make-array d :initial-element nil))
           (alist nil))
      (dotimes (j d (values pvec mvec (nreverse alist)))
        (let* ((k (elt keys j))
               (v (adamw-context-term-prior ctx k prior-map)))
          (when v
            (setf (aref pvec j) v
                  (aref mvec j) t)
            (push (cons k v) alist))))))

  (defun adamw-fit-linear (xs ys &key (loss :l2) (huber-delta 1.0d0) (wd 0.0d0)
                                      (ridge 0.0d0) (intercept t) (lr 0.08d0)
                                      (steps 2500) (schedule :cosine) (min-lr 1.0d-4)
                                      (clip-norm 0.0d0) (normalize t) weights
                                      context isa abi os tls cost-model
                                      context-features context-prior-keys prior-map
                                      (prior-strength 0.0d0) init-weights)
    "Fit linear model y ~ intercept + w . x using AdamW under :l2, :huber, or :l1 loss,
     with optional decoupled weight decay WD and L2 RIDGE regularization (intercept unpenalized).
     XS is a sequence of feature rows (each a sequence of D numbers, or scalar for D=1).
     Optional CONTEXT (or :ISA/:ABI/:OS/:TLS/:COST-MODEL keys via CORE:DERIVE-SOLVER-CONTEXT)
     supports:
       - :CONTEXT-FEATURES (T or list of fact keys) to append contextual numeric features to XS;
       - :CONTEXT-PRIOR-KEYS (list of fact keys per feature) to warm-start weights and, when
         :PRIOR-STRENGTH > 0, apply L2 prior regularization 0.5*prior-strength*(w_j - p_j)^2.
     Returns (:weights :intercept :mse :mae :max-err :r2 :loss :steps ...)."
    (let* ((ctx (adamw-resolve-context context :isa isa :abi abi :os os
                                       :tls tls :cost-model cost-model))
           (n (length ys))
           (yv (adamw-to-f64-vec ys))
           (ctx-fvec nil)
           (ctx-fnames nil))
      (when (and ctx context-features)
        (multiple-value-setq (ctx-fvec ctx-fnames)
          (adamw-context-feature-vec ctx context-features)))
      (let* ((cf-len (if ctx-fvec (length ctx-fvec) 0))
             (rows (let ((arr (make-array n)))
                     (dotimes (i n arr)
                       (let* ((row (elt xs i))
                              (base (if (numberp row)
                                        (adamw-to-f64-vec (list row))
                                        (adamw-to-f64-vec row))))
                         (if (> cf-len 0)
                             (let* ((blen (length base))
                                    (aug (make-array (+ blen cf-len)
                                                     :element-type 'double-float
                                                     :initial-element 0.0d0)))
                               (dotimes (j blen) (setf (aref aug j) (aref base j)))
                               (dotimes (j cf-len) (setf (aref aug (+ blen j)) (aref ctx-fvec j)))
                               (setf (aref arr i) aug))
                             (setf (aref arr i) base))))))
             (d (if (> n 0) (length (aref rows 0)) 0))
             (wv (if weights (adamw-to-f64-vec weights)
                     (make-array n :element-type 'double-float :initial-element 1.0d0)))
             (wsum (let ((s 0.0d0)) (dotimes (i n (max 1.0d-12 s)) (incf s (aref wv i)))))
             (means (make-array d :element-type 'double-float :initial-element 0.0d0))
             (stds (make-array d :element-type 'double-float :initial-element 1.0d0))
             (ps (float prior-strength 1.0d0))
             (prior-vec nil)
             (prior-mask nil)
             (prior-alist nil))
        (when (and ctx context-prior-keys (> d 0))
          (multiple-value-bind (pv mv al) (adamw-context-priors ctx context-prior-keys prior-map)
            (when al
              (setq prior-vec pv prior-mask mv prior-alist al))))
        (let* ((has-prior-reg (and prior-vec (> ps 0.0d0)))
               (use-norm (and normalize intercept (> n 1) (zerop wd) (zerop ridge) (not has-prior-reg))))
          ;; Compute feature standardization when unregularized (keeps WD/ridge/prior in original units if active).
          (when use-norm
            (dotimes (j d)
              (let ((mu 0.0d0))
                (dotimes (i n) (incf mu (aref (aref rows i) j)))
                (setq mu (/ mu (float n 1.0d0)))
                (setf (aref means j) mu)
                (let ((var 0.0d0))
                  (dotimes (i n)
                    (let ((dx (- (aref (aref rows i) j) mu)))
                      (incf var (* dx dx))))
                  (let ((sd (sqrt (/ var (float n 1.0d0)))))
                    (setf (aref stds j) (if (> sd 1.0d-12) sd 1.0d0)))))))
          (let* ((xnorm (make-array n))
                 (pdim (+ d (if intercept 1 0)))
                 (init (make-array pdim :element-type 'double-float :initial-element 0.0d0))
                 (wd-mask (let ((m (make-array pdim :initial-element t)))
                            (when intercept (setf (aref m d) nil))
                            m))
                 (hd (float huber-delta 1.0d0))
                 (rg (float ridge 1.0d0))
                 (init-w (when init-weights (adamw-to-f64-vec init-weights))))
            ;; Initialize weights from explicit INIT-WEIGHTS or context priors when present.
            (dotimes (j d)
              (let ((wj (cond ((and init-w (< j (length init-w))) (aref init-w j))
                              ((and prior-vec (< j (length prior-vec)) (aref prior-mask j)) (aref prior-vec j))
                              (t 0.0d0))))
                (setf (aref init j) (if use-norm (* wj (aref stds j)) wj))))
            (when (and intercept (> n 0))
              (let ((ymean 0.0d0))
                (dotimes (i n) (incf ymean (* (/ (aref wv i) wsum) (aref yv i))))
                (when (not use-norm)
                  (dotimes (j d)
                    (let ((xmean 0.0d0))
                      (dotimes (i n) (incf xmean (* (/ (aref wv i) wsum) (aref (aref rows i) j))))
                      (decf ymean (* (aref init j) xmean)))))
                (setf (aref init d) ymean)))
            (dotimes (i n)
              (let ((v (make-array d :element-type 'double-float :initial-element 0.0d0))
                    (src (aref rows i)))
                (dotimes (j d)
                  (setf (aref v j)
                        (if use-norm
                            (/ (- (aref src j) (aref means j)) (aref stds j))
                            (aref src j))))
                (setf (aref xnorm i) v)))
            (let* ((res
                     (adamw-minimize
                      init
                      (lambda (theta)
                        (let ((tot-loss 0.0d0)
                              (g (make-array pdim :element-type 'double-float :initial-element 0.0d0))
                              (b (if intercept (aref theta d) 0.0d0)))
                          (dotimes (i n)
                            (let ((xi (aref xnorm i))
                                  (pred b)
                                  (wi (/ (aref wv i) wsum)))
                              (dotimes (j d)
                                (incf pred (* (aref theta j) (aref xi j))))
                              (multiple-value-bind (li dli)
                                  (adamw-residual-loss-and-deriv (- pred (aref yv i)) loss hd)
                                (incf tot-loss (* wi li))
                                (let ((w-dl (* wi dli)))
                                  (dotimes (j d)
                                    (incf (aref g j) (* w-dl (aref xi j))))
                                  (when intercept
                                    (incf (aref g d) w-dl))))))
                          (when (> rg 0.0d0)
                            (dotimes (j d)
                              (let ((tj (aref theta j)))
                                (incf tot-loss (* 0.5d0 rg tj tj))
                                (incf (aref g j) (* rg tj)))))
                          (when has-prior-reg
                            (let ((pm-len (min d (length prior-vec))))
                              (dotimes (j pm-len)
                                (when (aref prior-mask j)
                                  (let ((diff (- (aref theta j) (aref prior-vec j))))
                                    (incf tot-loss (* 0.5d0 ps diff diff))
                                    (incf (aref g j) (* ps diff)))))))
                          (values tot-loss g)))
                      :steps steps :lr lr :wd wd :clip-norm clip-norm
                      :schedule schedule :min-lr min-lr :wd-mask wd-mask
                      :tol 1.0d-14 :grad-tol 1.0d-11))
                   (theta (getf res :params))
                   (w-out (make-array d :element-type 'double-float :initial-element 0.0d0))
                   (b-out (if intercept (aref theta d) 0.0d0)))
              (dotimes (j d)
                (if use-norm
                    (let ((wj (/ (aref theta j) (aref stds j))))
                      (setf (aref w-out j) wj)
                      (decf b-out (* wj (aref means j))))
                    (setf (aref w-out j) (aref theta j))))
              (let ((preds (make-array n :element-type 'double-float :initial-element 0.0d0)))
                (dotimes (i n)
                  (let ((xi (aref rows i))
                        (p b-out))
                    (dotimes (j d) (incf p (* (aref w-out j) (aref xi j))))
                    (setf (aref preds i) p)))
                (append (list :weights w-out
                              :intercept b-out
                              :loss (getf res :loss)
                              :steps (getf res :steps))
                        (adamw-eval-metrics preds yv)
                        (when ctx (list :context ctx))
                        (when ctx-fnames (list :context-feature-names ctx-fnames))
                        (when prior-alist (list :priors prior-alist))))))))))

  (defun adamw-poly-unscale (coeffs mean scale)
    "Transform polynomial sum_{k=0..d} coeffs[k] * ((x - mean) / scale)^k into monomial basis c0 + c1*x + ... ."
    (let* ((d (1- (length coeffs)))
           (out (make-array (1+ d) :element-type 'double-float :initial-element 0.0d0))
           ;; cur represents ((x - mean) / scale)^k as monomial coefficients
           (cur (make-array (1+ d) :element-type 'double-float :initial-element 0.0d0))
           (inv-s (/ 1.0d0 scale))
           (neg-ms (/ (- mean) scale)))
      (setf (aref cur 0) 1.0d0)
      (dotimes (k (1+ d) out)
        (let ((ck (aref coeffs k)))
          (dotimes (j (1+ k))
            (incf (aref out j) (* ck (aref cur j)))))
        (when (< k d)
          (let ((nxt (make-array (1+ d) :element-type 'double-float :initial-element 0.0d0)))
            (dotimes (j (1+ k))
              (let ((cj (aref cur j)))
                (incf (aref nxt j) (* cj neg-ms))
                (incf (aref nxt (1+ j)) (* cj inv-s))))
            (setq cur nxt))))))

  (defun adamw-fit-poly (xs ys degree &key (loss :l2) (huber-delta 1.0d0) (wd 0.0d0)
                                           (ridge 0.0d0) (lr 0.08d0) (steps 3500)
                                           (schedule :cosine) (min-lr 1.0d-4) weights
                                           context isa abi os tls cost-model)
    "Fit univariate polynomial c0 + c1*x + ... + cd*x^d using AdamW over a centered/scaled
     basis for numerical conditioning, returning exact monomial coefficients (:coeffs :degree ...)."
    (let* ((ctx (adamw-resolve-context context :isa isa :abi abi :os os
                                       :tls tls :cost-model cost-model))
           (deg (max 0 (round degree)))
           (xv (adamw-to-f64-vec xs))
           (yv (adamw-to-f64-vec ys))
           (n (length xv))
           (mu (if (> n 0)
                   (let ((s 0.0d0)) (dotimes (i n (/ s (float n 1.0d0))) (incf s (aref xv i))))
                   0.0d0))
           (sc (if (> n 1)
                   (let ((m 0.0d0))
                     (dotimes (i n (if (> m 1.0d-12) m 1.0d0))
                       (let ((dx (abs (- (aref xv i) mu))))
                         (when (> dx m) (setq m dx)))))
                   1.0d0)))
      (if (= deg 0)
          (let ((mean-y (if (> n 0)
                            (let ((s 0.0d0)) (dotimes (i n (/ s (float n 1.0d0))) (incf s (aref yv i))))
                            0.0d0)))
            (let ((preds (make-array n :element-type 'double-float :initial-element mean-y)))
              (append (list :coeffs (adamw-to-f64-vec (list mean-y)) :degree 0 :steps 0)
                      (adamw-eval-metrics preds yv)
                      (when ctx (list :context ctx)))))
          (let ((feat-rows (make-array n)))
            (dotimes (i n)
              (let ((z (/ (- (aref xv i) mu) sc))
                    (row (make-array deg :element-type 'double-float :initial-element 0.0d0))
                    (p 1.0d0))
                (dotimes (k deg)
                  (setq p (* p z))
                  (setf (aref row k) p))
                (setf (aref feat-rows i) row)))
            (let* ((fit (adamw-fit-linear feat-rows yv
                                          :loss loss :huber-delta huber-delta
                                          :wd wd :ridge ridge :intercept t
                                          :lr lr :steps steps :schedule schedule
                                          :min-lr min-lr :normalize t :weights weights
                                          :context ctx))
                   (sc-coeffs (make-array (1+ deg) :element-type 'double-float :initial-element 0.0d0))
                   (w (getf fit :weights)))
              (setf (aref sc-coeffs 0) (getf fit :intercept))
              (dotimes (k deg) (setf (aref sc-coeffs (1+ k)) (aref w k)))
              (let* ((coeffs (adamw-poly-unscale sc-coeffs mu sc))
                     (preds (make-array n :element-type 'double-float :initial-element 0.0d0)))
                (dotimes (i n)
                  (let ((x (aref xv i))
                        (acc 0.0d0))
                    (loop for k from deg downto 0 do
                      (setq acc (+ (* acc x) (aref coeffs k))))
                    (setf (aref preds i) acc)))
                (append (list :coeffs coeffs :degree deg
                              :loss (getf fit :loss) :steps (getf fit :steps))
                        (adamw-eval-metrics preds yv)
                        (when ctx (list :context ctx)))))))))

  (defun adamw-fit-nonlinear (init-params model-fn xs ys
                              &key grad-fn (loss :l2) (huber-delta 1.0d0) (wd 0.0d0)
                                   (lr 0.03d0) (steps 3000) (schedule :cosine)
                                   (min-lr 1.0d-4) (clip-norm 10.0d0) (fd-eps 1.0d-6)
                                   weights context isa abi os tls cost-model
                                   context-prior-keys (prior-strength 0.0d0))
    "Fit nonlinear model y_hat = (MODEL-FN params x) against samples (XS, YS) using AdamW.
     If GRAD-FN is supplied, (GRAD-FN params x) returns the gradient vector d(y_hat)/d(params);
     otherwise central finite differences with step FD-EPS are computed automatically.
     Optional CONTEXT (or :ISA/:ABI/:OS/:TLS/:COST-MODEL) + :CONTEXT-PRIOR-KEYS fills NIL
     initial parameter entries from ahead-of-time context facts and applies L2 prior
     regularization when :PRIOR-STRENGTH > 0.
     Returns (:params :mse :mae :max-err :r2 :loss :steps ...)."
    (let* ((ctx (adamw-resolve-context context :isa isa :abi abi :os os
                                       :tls tls :cost-model cost-model))
           (n (length ys))
           (yv (adamw-to-f64-vec ys))
           (xarr (coerce xs 'vector))
           (wv (if weights (adamw-to-f64-vec weights)
                   (make-array n :element-type 'double-float :initial-element 1.0d0)))
           (wsum (let ((s 0.0d0)) (dotimes (i n (max 1.0d-12 s)) (incf s (aref wv i)))))
           (pdim (length init-params))
           (ps (float prior-strength 1.0d0))
           (prior-vec nil)
           (prior-mask nil)
           (prior-alist nil))
      (when (and ctx context-prior-keys (> pdim 0))
        (multiple-value-bind (pv mv al) (adamw-context-priors ctx context-prior-keys)
          (when al (setq prior-vec pv prior-mask mv prior-alist al))))
      (let* ((init-vec (let ((v (make-array pdim :element-type 'double-float :initial-element 0.0d0)))
                         (dotimes (j pdim v)
                           (let ((e (elt init-params j)))
                             (setf (aref v j)
                                   (cond ((numberp e) (float e 1.0d0))
                                         ((and prior-vec (< j (length prior-vec)) (aref prior-mask j))
                                          (aref prior-vec j))
                                         (t 0.0d0)))))))
             (has-prior-reg (and prior-vec (> ps 0.0d0)))
             (hd (float huber-delta 1.0d0))
             (hh (float fd-eps 1.0d0))
             (inv2h (/ 0.5d0 hh))
             (res
               (adamw-minimize
                init-vec
                (lambda (theta)
                  (let ((tot-loss 0.0d0)
                        (g (make-array pdim :element-type 'double-float :initial-element 0.0d0)))
                    (dotimes (i n)
                      (let* ((xi (aref xarr i))
                             (wi (/ (aref wv i) wsum))
                             (pred (float (funcall model-fn theta xi) 1.0d0)))
                        (multiple-value-bind (li dli)
                            (adamw-residual-loss-and-deriv (- pred (aref yv i)) loss hd)
                          (incf tot-loss (* wi li))
                          (let ((w-dl (* wi dli)))
                            (if grad-fn
                                (let ((jg (funcall grad-fn theta xi)))
                                  (dotimes (j pdim)
                                    (incf (aref g j) (* w-dl (float (elt jg j) 1.0d0)))))
                                (dotimes (j pdim)
                                  (let ((orig (aref theta j)))
                                    (setf (aref theta j) (+ orig hh))
                                    (let ((fp (float (funcall model-fn theta xi) 1.0d0)))
                                      (setf (aref theta j) (- orig hh))
                                      (let ((fm (float (funcall model-fn theta xi) 1.0d0)))
                                        (setf (aref theta j) orig)
                                        (incf (aref g j) (* w-dl (* (- fp fm) inv2h))))))))))))
                    (when has-prior-reg
                      (let ((pm-len (min pdim (length prior-vec))))
                        (dotimes (j pm-len)
                          (when (aref prior-mask j)
                            (let ((diff (- (aref theta j) (aref prior-vec j))))
                              (incf tot-loss (* 0.5d0 ps diff diff))
                              (incf (aref g j) (* ps diff)))))))
                    (values tot-loss g)))
                :steps steps :lr lr :wd wd :clip-norm clip-norm
                :schedule schedule :min-lr min-lr
                :tol 1.0d-14 :grad-tol 1.0d-11))
             (best-p (getf res :params))
             (preds (make-array n :element-type 'double-float :initial-element 0.0d0)))
        (dotimes (i n)
          (setf (aref preds i) (float (funcall model-fn best-p (aref xarr i)) 1.0d0)))
        (append (list :params best-p
                      :loss (getf res :loss)
                      :steps (getf res :steps))
                (adamw-eval-metrics preds yv)
                (when ctx (list :context ctx))
                (when prior-alist (list :priors prior-alist))))))

  (defun adamw-fit-cost-terms (samples term-names
                               &key (loss :huber) (huber-delta 1.0d0) (wd 0.0d0)
                                    (ridge 0.0d0) (lr 0.08d0) (steps 2500)
                                    (schedule :cosine) context isa abi os tls
                                    cost-model prior-map (prior-strength 0.0d0))
    "Fit a COST-FIT-PRICE-compatible additive cost model A + sum_k B_k * count_k from SAMPLES.
     Each entry of SAMPLES is (counts-plist . measured-value). TERM-NAMES is a list of
     category keywords (e.g. (:bytes :draws)). Optional CONTEXT (or :ISA/:ABI/:OS/:TLS/:COST-MODEL)
     derives ahead-of-time priors for TERM-NAMES via CORE:DERIVE-SOLVER-CONTEXT (matched directly,
     via <TERM>-LAT, or via PRIOR-MAP) to warm-start parameters and optionally anchor them with
     :PRIOR-STRENGTH > 0. Returns a plist with :points, :resid, :mse, :r2, and :terms."
    (let* ((ctx (adamw-resolve-context context :isa isa :abi abi :os os
                                       :tls tls :cost-model cost-model))
           (n (length samples))
           (d (length term-names))
           (xs (make-array n))
           (ys (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dotimes (i n)
        (let* ((s (elt samples i))
               (counts (car s))
               (row (make-array d :element-type 'double-float :initial-element 0.0d0)))
          (dotimes (j d)
            (setf (aref row j) (float (or (getf counts (nth j term-names)) 0) 1.0d0)))
          (setf (aref xs i) row
                (aref ys i) (float (cdr s) 1.0d0))))
      (let* ((fit (adamw-fit-linear xs ys :loss loss :huber-delta huber-delta
                                          :wd wd :ridge ridge :intercept t :lr lr :steps steps
                                          :schedule schedule
                                          :context ctx
                                          :context-prior-keys (when ctx term-names)
                                          :prior-map prior-map
                                          :prior-strength prior-strength))
             (w (getf fit :weights))
             (a (getf fit :intercept))
             (mse (getf fit :mse))
             (rmse (sqrt (max 0.0d0 mse)))
             (worst-rel 0.0d0))
        (dotimes (i n)
          (let ((pred a)
                (row (aref xs i))
                (yi (aref ys i)))
            (dotimes (j d) (incf pred (* (aref w j) (aref row j))))
            (let ((rel (/ (abs (- pred yi)) (max 1.0d-9 (abs yi)))))
              (when (> rel worst-rel) (setq worst-rel rel)))))
        (let ((terms (list (list :a a (/ rmse (sqrt (max 1.0d0 (float n 1.0d0))))))))
          (dotimes (j d)
            (let ((norm2 0.0d0))
              (dotimes (i n)
                (let ((v (aref (aref xs i) j))) (incf norm2 (* v v))))
              (push (list (nth j term-names) (aref w j)
                          (/ rmse (sqrt (max 1.0d-12 norm2))))
                    terms)))
          (append (list :points n
                        :resid worst-rel
                        :mse mse
                        :r2 (getf fit :r2)
                        :terms (nreverse terms))
                  (when ctx (list :context ctx))
                  (when (getf fit :priors) (list :priors (getf fit :priors))))))))

) ; eval-when

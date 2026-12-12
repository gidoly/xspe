;;;; kernels.lisp - the grv kernels every raw GPU back end runs (gen 9's EU, the Adreno's ir3): their graphs and Lisp's words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Built with SX's grv sink (src/present/sxgrv.lisp) and grv's regions; a back end's test compiles each graph
;;;; with its own back end and runs it (tests/isa/i915/grvk.lisp, tests/isa/adreno/grvk.lisp). An invocation's
;;;; global id is its group's lanes (the back end's *GRV-GROUP-LOG2*) after the groups before.
;;;;
;;;; The data buffer (stateless, from the general state's base): the parameter block at 100h (the CURBE
;;;; has its offset, then its words 0 to 6), the source words at IN, the results at OUT and OUT2.
;;;; Block words: 0 the invocations n, 1 IN, 2 OUT, 3 a divisor d, 4 the last source word, 5 OUT2, 7 a
;;;; key (read by a load: past the CURBE's words).
;;;;
;;;; Kernel 1, written in SX (src/present/sxgrv.lisp), lane w < n:
;;;;   q = w / d, r = w rem d (signed; integer division in SIMD8 halves), a = min(4q + r, last),
;;;;   out[w] = (in[a] ^ (q << 16)) + max(r, 2) + key
;;;; Kernel 2, built with grv's regions, lane w < n:
;;;;   s = 0, i = 0: do { s += i * (w & 3); i++ } while (i < d)       (a uniform loop; s is not uniform)
;;;;   j = 0: do { j++ } while (j < (w & 7))                            (a loop of the lane's own length)
;;;;   out[w] = s + 16 j; when w is odd, out2[w] = s ^ j                 (an if on the lane: a store in it)
;;;; Kernel 3, images (typed messages through the binding table: surface 0 the source, 1 the result, linear
;;;; 2D R32_UINT of W x H with their own pitches), lane w < W H, x = w rem W, y = w / W:
;;;;   img1(x, y) = (img0(W - 1 - x, y) ^ (x << 8)) + img0(x + 1, y)    (x + 1 = W: outside, read as 0)
;;;; Block words for it: 0 W H, 3 W, 4 H.
;;;; Kernel 5, atomics and a barrier, lane w < n: c the word at (param 3), shared by every lane:
;;;;   out[w] = atomic-add(in[w], 5), atomic-add(c, w + 1), barrier, out2[w] = in[w]   (= in[w] + 5)
;;;;   and c is n (n + 1) / 2 after
;;;; Kernel 4, the order of one binding (a load, a store to its word, a load again), lane w < n:
;;;;   v = in[w], in[w] = v + w, out[w] = in[w] ^ v                    (= (v + w) ^ v: the store between)


(in-package :present)

(defconstant +grvk-block+ #x100)

(defun grvk-build1 ()
  "kernel 1\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((q (sx (truncate w (param 3)))) (r (sx (rem w (param 3))))
           (a (sx (min (+ (ash q 2) r) (param 4))))
           (v (sxg-load 0 (sx (+ (param 1) (ash a 2))))))
      (declare (type u32 q r a v))
      (sxg-store 0 (sx (+ (param 2) (ash w 2))) (sx (+ (+ (logxor v (ash q 16)) (max r 2)) (param 7)))))
    (sxg-when-end m))
  (sxg-end))

(defmacro grvk-g (name &rest ops) `(isel::grv ,name ,@ops))

(defun grvk-build2 ()
  "kernel 2\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (one (sxg-const 1)) (zero (sxg-const 0))
         (m (sxg-when-begin (sx (< w (param 0)))))
         (l1 (isel::grv-theta-open 2))
         (i (isel::grv-arg l1 0 isel::+grv-u32+)) (s (isel::grv-arg l1 1 isel::+grv-u32+))
         (in (grvk-g "add" i one)))
    (declare (type u32 w one zero m l1 i s in))
    (isel::grv-stage 0 in)
    (isel::grv-stage 1 (grvk-g "add" s (grvk-g "mul" i (grvk-g "and" w (sxg-const 3)))))
    (isel::grv-stage 2 (grvk-g "ult" in (sxg-param (sxg-const 3))))
    (isel::grv-region-close l1 3)
    (isel::grv-stage 0 zero)
    (isel::grv-stage 1 zero)
    (let* ((t1 (isel::grv-theta l1 2)) (sum (isel::grv-out t1 1 isel::+grv-u32+))
           (l2 (isel::grv-theta-open 1))
           (jn (grvk-g "add" (isel::grv-arg l2 0 isel::+grv-u32+) one)))
      (declare (type u32 t1 sum l2 jn))
      (isel::grv-stage 0 jn)
      (isel::grv-stage 1 (grvk-g "ult" jn (grvk-g "and" w (sxg-const 7))))
      (isel::grv-region-close l2 2)
      (isel::grv-stage 0 zero)
      (let* ((t2 (isel::grv-theta l2 1)) (j (isel::grv-out t2 0 isel::+grv-u32+)))
        (declare (type u32 t2 j))
        (sxg-store 0 (sx (+ (param 2) (ash w 2))) (sx (+ sum (ash j 4))))
        (let ((odd (sxg-when-begin (grvk-g "ne" (grvk-g "and" w one) zero))))
          (declare (type u32 odd))
          (sxg-store 0 (sx (+ (param 5) (ash w 2))) (sx (logxor sum j)))
          (sxg-when-end odd))))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-build3 ()
  "kernel 3\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((x (sx (rem w (param 3)))) (y (sx (truncate w (param 3))))
           (a (sxg-image-load 0 (sx (- (- (param 3) 1) x)) y))
           (b (sxg-image-load 0 (sx (+ x 1)) y)))
      (declare (type u32 x y a b))
      (sxg-image-store 1 x y (sx (+ (logxor a (ash x 8)) b))))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-build4 ()
  "kernel 4\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((a (sx (+ (param 1) (ash w 2)))) (v (sxg-load 0 a)))
      (declare (type u32 a v))
      (sxg-store 0 a (sx (+ v w)))
      (sxg-store 0 (sx (+ (param 2) (ash w 2))) (sx (logxor (sxg-load 0 a) v))))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-build5 ()
  "kernel 5\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((a (sx (+ (param 1) (ash w 2)))) (old (sxg-atomic-add 0 a (sxg-const 5))))
      (declare (type u32 a old))
      (sxg-store 0 (sx (+ (param 2) (ash w 2))) old)
      (sxg-atomic-add 0 (sxg-param (sxg-const 3)) (sx (+ w 1)))
      (sxg-barrier)
      (sxg-store 0 (sx (+ (param 5) (ash w 2))) (sxg-load 0 a)))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-build-theta ()
  "regression kernel for shared grvpass theta lowering: nested theta alias chaining, carried bool continue predicate overwritten by back-edge, and swap cycle + invariant folded theta output"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (zero (sxg-const 0)) (one (sxg-const 1)) (two (sxg-const 2)) (three (sxg-const 3))
         (m (sxg-when-begin (sx (< w (param 0)))))
         ;; 1. nested theta: inner passes outer arg i0 unchanged (depth-2 alias chain)
         (r0 (isel::grv-theta-open 2))
         (i0 (isel::grv-arg r0 0 isel::+grv-u32+))
         (sum0 (isel::grv-arg r0 1 isel::+grv-u32+))
         (r1 (isel::grv-theta-open 3))
         (j1 (isel::grv-arg r1 0 isel::+grv-u32+))
         (acc1 (isel::grv-arg r1 1 isel::+grv-u32+))
         (keep (isel::grv-arg r1 2 isel::+grv-u32+))
         (j2 (grvk-g "add" j1 one))
         (acc2 (grvk-g "add" acc1 (grvk-g "add" keep j1))))
    (declare (type u32 w zero one two three m r0 i0 sum0 r1 j1 acc1 keep j2 acc2))
    (isel::grv-stage 0 j2) (isel::grv-stage 1 acc2) (isel::grv-stage 2 keep)
    (isel::grv-stage 3 (grvk-g "ult" j2 three))
    (isel::grv-region-close r1 4)
    (isel::grv-stage 0 zero) (isel::grv-stage 1 sum0) (isel::grv-stage 2 i0)
    (let* ((th1 (isel::grv-theta r1 3)) (sum1 (isel::grv-out th1 1 isel::+grv-u32+))
           (i1 (grvk-g "add" i0 one)))
      (declare (type u32 th1 sum1 i1))
      (isel::grv-stage 0 i1) (isel::grv-stage 1 sum1)
      (isel::grv-stage 2 (grvk-g "ult" i1 (grvk-g "add" (grvk-g "and" w three) one)))
      (isel::grv-region-close r0 3))
    (isel::grv-stage 0 zero) (isel::grv-stage 1 zero)
    (let* ((th0 (isel::grv-theta r0 2)) (res0 (isel::grv-out th0 1 isel::+grv-u32+))
           ;; 2. theta whose continue predicate IS its carried bool arg directly (1 turn if even, 3 if odd)
           (r2 (isel::grv-theta-open 2))
           (go2 (isel::grv-arg r2 0 isel::+grv-bool+))
           (c2 (isel::grv-arg r2 1 isel::+grv-u32+))
           (c3 (grvk-g "add" c2 one)))
      (declare (type u32 th0 res0 r2 go2 c2 c3))
      (isel::grv-stage 0 (grvk-g "ult" c3 two))
      (isel::grv-stage 1 c3)
      (isel::grv-stage 2 go2)
      (isel::grv-region-close r2 3)
      (isel::grv-stage 0 (grvk-g "ne" (grvk-g "and" w one) zero))
      (isel::grv-stage 1 zero)
      (let* ((th2 (isel::grv-theta r2 2)) (res2 (isel::grv-out th2 1 isel::+grv-u32+))
             ;; 3. theta with swap cycle (a, b) <- (b, a + b + inv) and invariant inv
             (r3 (isel::grv-theta-open 4))
             (a3 (isel::grv-arg r3 0 isel::+grv-u32+))
             (b3 (isel::grv-arg r3 1 isel::+grv-u32+))
             (inv3 (isel::grv-arg r3 2 isel::+grv-u32+))
             (k3 (isel::grv-arg r3 3 isel::+grv-u32+))
             (k3n (grvk-g "add" k3 one)))
        (declare (type u32 th2 res2 r3 a3 b3 inv3 k3 k3n))
        (isel::grv-stage 0 b3)
        (isel::grv-stage 1 (grvk-g "add" (grvk-g "add" a3 b3) inv3))
        (isel::grv-stage 2 inv3)
        (isel::grv-stage 3 k3n)
        (isel::grv-stage 4 (grvk-g "ult" k3n three))
        (isel::grv-region-close r3 5)
        (isel::grv-stage 0 one)
        (isel::grv-stage 1 (grvk-g "add" (grvk-g "and" w three) one))
        (isel::grv-stage 2 (grvk-g "add" w (sxg-const 7)))
        (isel::grv-stage 3 zero)
        (let* ((th3 (isel::grv-theta r3 4))
               (oa (isel::grv-out th3 0 isel::+grv-u32+))
               (ob (isel::grv-out th3 1 isel::+grv-u32+))
               (oi (isel::grv-out th3 2 isel::+grv-u32+)))
          (declare (type u32 th3 oa ob oi))
          (sxg-store 0 (sx (+ (param 2) (ash w 2))) (grvk-g "add" res0 (grvk-g "shl" res2 (sxg-const 8))))
          (sxg-store 0 (sx (+ (param 5) (ash w 2))) (grvk-g "xor" (grvk-g "add" oa ob) oi)))))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-want-theta (which w)
  "expected word of GRVK-BUILD-THETA for lane W (WHICH 0: OUT, WHICH 1: OUT2)"
  (declare (type u32 which w))
  (if (= which 0)
      (let ((i0 0) (sum0 0) (lim (+ (logand w 3) 1)) (res2 (if (= (logand w 1) 0) 1 3)))
        (declare (type u32 i0 sum0 lim res2))
        (loop
          (let ((j1 0) (acc1 sum0))
            (declare (type u32 j1 acc1))
            (loop
              (setq acc1 (wrap 32 (+ acc1 (+ i0 j1))) j1 (+ j1 1))
              (when (>= j1 3) (return)))
            (setq sum0 acc1 i0 (+ i0 1)))
          (when (>= i0 lim) (return)))
        (wrap 32 (+ sum0 (ash res2 8))))
      (let ((a 1) (b (+ (logand w 3) 1)) (inv (wrap 32 (+ w 7))) (k 0))
        (declare (type u32 a b inv k))
        (loop
          (let ((na b) (nb (wrap 32 (+ (+ a b) inv))))
            (declare (type u32 na nb))
            (setq a na b nb k (+ k 1)))
          (when (>= k 3) (return)))
        (logxor (wrap 32 (+ a b)) inv))))

(defun grvk-src (i) "source word I" (declare (type u32 i)) (wrap 32 (logxor (* i #x01010101) #x5A5A0000)))

(defun grvk-want (kernel w d last key)
  "lane W's word of KERNEL (1: OUT; 2: OUT, 3: OUT2), in Lisp"
  (declare (type u32 kernel w d last key))
  (cond ((= kernel 5) (grvk-src w))
        ((= kernel 6) (wrap 32 (+ (grvk-src w) 5)))
        ((= kernel 4) (logxor (wrap 32 (+ (grvk-src w) w)) (grvk-src w)))
        ((= kernel 1)
         (let* ((q (floor w d)) (r (mod w d)) (a (min (+ (* 4 q) r) last)))
           (declare (type u32 q r a))
           (wrap 32 (+ (logxor (grvk-src a) (wrap 32 (ash q 16))) (max r 2) key))))
        (t (let ((s 0) (j 0) (i 0))
             (declare (type u32 s j i))
             (loop (setq s (wrap 32 (+ s (* i (logand w 3)))) i (+ i 1)) (when (>= i d) (return)))
             (loop (setq j (+ j 1)) (when (>= j (logand w 7)) (return)))
             (if (= kernel 2) (wrap 32 (+ s (* 16 j))) (if (= (logand w 1) 1) (logxor s j) 0))))))


;;; ---- float kernels: lane w < n: out[w] = KIND(a[w], b[w], c[w]), a bool 1 or 0
;;;
;;; The operands: every pair of 26 IEEE special values (zeros, subnormals, the normal extremes, one, infinities,
;;; quiet and signaling NaNs, values at rounding boundaries; c a special too), then random words. The parameter
;;; block: words 0 n, 1 A, 2 B, 3 C, 4 OUT.

(defconstant +grvk-flanes+ 1000)
(defconstant +grvk-fkinds+ 15)

(declaim (type (simple-array u32 (26)) *grvk-fspecial*))
(defparameter *grvk-fspecial*
  (make-array 26 :element-type 'u32
                 :initial-contents '(0 #x80000000 1 #x80000001 #x007FFFFF #x00800000 #x00400000 #x3F800000 #xBF800000
                                     #x3FC00000 #x40000000 #x40400000 #x3F7FFFFF #x7F7FFFFF #xFF7FFFFF #x7F800000
                                     #xFF800000 #x7FC00000 #x7F800001 #xFFC12345 #x437F0000 #x477FFF00 #x4B000000
                                     #x3F000000 #x0DA24260 #x4F000000)))

(declaim (type (simple-array u32 (3000)) *grvk-fops*))
(defvar *grvk-fops* (make-array 3000 :element-type 'u32 :initial-element 0) "lane w's operand k at 3 w + k")

(defun grvk-fops ()
  "the lanes' operands: the specials' pairs, then random words"
  (let ((seed 13579))
    (declare (type u32 seed))
    (dotimes (w +grvk-flanes+)
      (if (< w 676)
          (setf (aref *grvk-fops* (* 3 w)) (aref *grvk-fspecial* (floor w 26))
                (aref *grvk-fops* (+ (* 3 w) 1)) (aref *grvk-fspecial* (mod w 26))
                (aref *grvk-fops* (+ (* 3 w) 2)) (aref *grvk-fspecial* (mod (* 7 w) 26)))
          (dotimes (k 3)
            (setq seed (wrap 32 (+ (* seed 1664525) 1013904223)))
            (setf (aref *grvk-fops* (+ (* 3 w) k)) seed)))))
  nil)

(defun grvk-fkind (k)
  "float kernel K's kind's number"
  (declare (type u32 k))
  (case k
    (0 (isel::grv-kind "fadd")) (1 (isel::grv-kind "fmul")) (2 (isel::grv-kind "ffloor")) (3 (isel::grv-kind "ftrunc"))
    (4 (isel::grv-kind "fround")) (5 (isel::grv-kind "flt")) (6 (isel::grv-kind "fle")) (7 (isel::grv-kind "feq"))
    (8 (isel::grv-kind "fmad")) (9 (isel::grv-kind "fdiv")) (10 (isel::grv-kind "fmin2")) (11 (isel::grv-kind "fmax2"))
    (12 (isel::grv-kind "frcp")) (13 (isel::grv-kind "ffract")) (t (isel::grv-kind "fne"))))

(defun grvk-fsay (k)
  "float kernel K's kind's name, written"
  (declare (type u32 k))
  (case k
    (0 (host-write-string "fadd")) (1 (host-write-string "fmul")) (2 (host-write-string "ffloor"))
    (3 (host-write-string "ftrunc")) (4 (host-write-string "fround")) (5 (host-write-string "flt"))
    (6 (host-write-string "fle")) (7 (host-write-string "feq")) (8 (host-write-string "fmad"))
    (9 (host-write-string "fdiv")) (10 (host-write-string "fmin2")) (11 (host-write-string "fmax2"))
    (12 (host-write-string "frcp")) (13 (host-write-string "ffract")) (t (host-write-string "fne"))))

(defun grvk-fbool-p (k) (declare (type u32 k)) (if (or (and (>= k 5) (<= k 7)) (= k 14)) 1 0))

(defun grvk-fnode (k a b c)
  (declare (type u32 k a b c))
  (case k
    (0 (isel::grv "fadd" a b)) (1 (isel::grv "fmul" a b)) (2 (isel::grv "ffloor" a)) (3 (isel::grv "ftrunc" a))
    (4 (isel::grv "fround" a)) (5 (isel::grv "flt" a b)) (6 (isel::grv "fle" a b)) (7 (isel::grv "feq" a b))
    (8 (isel::grv "fmad" a b c)) (9 (isel::grv "fdiv" a b)) (10 (isel::grv "fmin2" a b)) (11 (isel::grv "fmax2" a b))
    (12 (isel::grv "frcp" a)) (13 (isel::grv "ffract" a)) (t (isel::grv "fne" a b))))

(defun grvk-build-float (k)
  "float kernel K's graph"
  (declare (type u32 k))
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((a (sxg-load 0 (sx (+ (param 1) (ash w 2))))) (b (sxg-load 0 (sx (+ (param 2) (ash w 2)))))
           (c (sxg-load 0 (sx (+ (param 3) (ash w 2))))) (r (grvk-fnode k a b c)))
      (declare (type u32 a b c r))
      (sxg-store 0 (sx (+ (param 4) (ash w 2)))
                 (if (= (grvk-fbool-p k) 1) (isel::grv "select" r (sxg-const 1) (sxg-const 0)) r)))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-fexact (k w)
  "lane W's word of float kernel K by GRV-FOLD (the exact meaning); FFFFFFFFh where it is undefined"
  (declare (type u32 k w))
  (let ((v (isel::grv-fold (grvk-fkind k) (aref *grvk-fops* (* 3 w)) (aref *grvk-fops* (+ (* 3 w) 1))
                           (aref *grvk-fops* (+ (* 3 w) 2)))))
    (declare (type u64 v))
    (if (= v 0) #xFFFFFFFF (wrap 32 v))))

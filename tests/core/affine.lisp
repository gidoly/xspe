;;;; affine.lisp - exhaustive verification of src/core/affine.lisp:
;;;;   1. Modular Hensel/Newton inverse (mod 2^w) & extended GCD (mod m)
;;;;   2. 1D affine forms: composition, inversion, O(log k) iteration, alignment, bounds, IR lift/emit
;;;;   3. Multi-dimensional affine forms: composition, Bareiss det, unimodular & modular inverse
;;;;   4. Stride/offset canonicalisation, multi-D range propagation, nested loop fusion
;;;;   5. Live :affine core:rules rewrite hook & core-cas-simplify
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(let ((failures 0))
  (labels
    ((check (label ok &optional detail)
       (unless ok
         (incf failures)
         (format t "FAIL ~A~@[ (~S)~]~%" label detail))))

    ;; ========================================================================
    ;; 1. Hensel/Newton modular inverse mod 2^w & extended GCD mod m
    ;; ========================================================================
    (let ((bad 0))
      ;; Exhaustive 8-bit check
      (dotimes (a 256)
        (let ((inv (affine-mod-inv a 8)))
          (if (oddp a)
              (unless (and inv (= (logand (* a inv) #xFF) 1)) (incf bad))
              (when inv (incf bad)))))
      (check "affine-mod-inv-8bit-exhaustive" (= bad 0) bad))
    (check "affine-mod-inv-wide"
           (and (loop for w in '(16 32 60 64 128)
                      for a in '(3 #x9E3779B1 #x123456789ABCDEF #x6364136223846793 #x9E3779B97F4A7C15F39CC0605CEDC835)
                      always (let ((inv (affine-mod-inv a w)))
                               (and inv (= (logand (* a inv) (affine-mask w)) 1))))
                (null (affine-mod-inv 42 64))
                (= (affine-mod-inv-m 17 1000000007) 352941179)
                (= (mod (* 17 (affine-mod-inv-m 17 1000000007)) 1000000007) 1)
                (null (affine-mod-inv-m 6 15))
                (= (affine-v2 48) 4)
                (= (affine-v2 1) 0)
                (null (affine-v2 0))))
    (format t "modular-inverse: ok~%")

    ;; ========================================================================
    ;; 2. 1D Affine transforms: compose, inverse, pow, align, range, IR
    ;; ========================================================================
    (let* ((f (aff1-make 5 13 32))
           (g (aff1-make 7 -9 32))
           (h (aff1-make 11 4 32))
           (fg (aff1-compose f g))
           (fi (aff1-inverse f))
           (id (aff1-identity 32)))
      (check "aff1-compose-assoc"
             (aff1-equal-p (aff1-compose (aff1-compose f g) h)
                           (aff1-compose f (aff1-compose g h))))
      (check "aff1-compose-eval"
             (loop for x in '(0 1 7 12345 #x7FFFFFFF #xDEADBEEF)
                   always (= (aff1-eval fg x) (aff1-eval f (aff1-eval g x)))))
      (check "aff1-inverse-mod32"
             (and (aff1-invertible-p f)
                  (not (aff1-invertible-p (aff1-make 4 3 32)))
                  (null (aff1-inverse (aff1-make 4 3 32)))
                  (aff1-equal-p (aff1-compose f fi) id)
                  (aff1-equal-p (aff1-compose fi f) id)
                  (loop for x in '(0 1 42 #xCAFEBABE #xFFFFFFFF)
                        always (= (aff1-eval fi (aff1-eval f x)) (logand x #xFFFFFFFF)))))
      ;; Unbounded Z inverse (unimodular |a| = 1)
      (let* ((fz (aff1-make -1 17 nil))
             (fzi (aff1-inverse fz)))
        (check "aff1-inverse-z"
               (and (aff1-invertible-p fz)
                    (not (aff1-invertible-p (aff1-make 3 1 nil)))
                    (aff1-equal-p (aff1-compose fz fzi) (aff1-identity nil))
                    (= (aff1-eval fzi (aff1-eval fz -99)) -99))))
      ;; O(log k) iterate f^k vs naive repetition
      (let* ((f5 (aff1-pow f 5))
             (f0 (aff1-pow f 0))
             (naive (aff1-compose f (aff1-compose f (aff1-compose f (aff1-compose f f))))))
        (check "aff1-pow"
               (and (aff1-equal-p f0 id)
                    (aff1-equal-p f5 naive)
                    (= (aff1-eval (aff1-pow (aff1-make 1 3 16) 100) 7) 307)))))

    ;; Alignment & divisibility inference
    (multiple-value-bind (m r p2) (aff1-align (aff1-make 12 8 32))
      (check "aff1-align-12x+8" (and (= m 4) (= r 0) (= p2 2)) (list m r p2)))
    (multiple-value-bind (m r p2) (aff1-align (aff1-make 12 5 nil))
      (check "aff1-align-12x+5-z" (and (= m 12) (= r 5) (= p2 0)) (list m r p2)))
    (multiple-value-bind (m r p2) (aff1-align (aff1-make 16 32 64))
      (check "aff1-align-16x+32" (and (= m 16) (= r 0) (= p2 4)) (list m r p2)))

    ;; Range / bounds propagation (unbounded, unwrapped modular, wrapped modular with split)
    (let ((rz (aff1-range (aff1-make -4 100 nil) 2 10))
          (rm-ok (aff1-range (aff1-make 4 8 8) 0 15))
          (rm-wrap (aff1-range (aff1-make 4 240 8) 0 10)))
      (check "aff1-range-z" (and (= (getf rz :lo) 60) (= (getf rz :hi) 92) (null (getf rz :wrapped))) rz)
      (check "aff1-range-mod-nowrap" (and (= (getf rm-ok :lo) 8) (= (getf rm-ok :hi) 68) (null (getf rm-ok :wrapped))) rm-ok)
      (check "aff1-range-mod-wrap-split"
             (and (getf rm-wrap :wrapped) (= (getf rm-wrap :lo) 0) (= (getf rm-wrap :hi) 255)
                  (equal (getf rm-wrap :split) '((240 . 255) (0 . 24))))
             rm-wrap))

    ;; IR lifting & strength-reduced emission
    (let* ((e '(wrap 32 (+ (* 3 (wrap 32 (+ (* 4 x) 5))) 7)))
           (af (aff1-from-expr e 'x :width 32)))
      (check "aff1-from-expr-nested"
             (and af (= (aff1-a af) 12) (= (aff1-b af) 22) (= (aff1-w af) 32)) af)
      (check "aff1-to-expr-strength-reduce"
             (and (equal (aff1-to-expr (aff1-make 8 4 nil) 'x) '(+ (ash x 3) 4))
                  (equal (aff1-to-expr (aff1-make 9 0 nil) 'x) '(+ (ash x 3) x))
                  (equal (aff1-to-expr (aff1-make 7 -1 nil) 'x) '(- (- (ash x 3) x) 1))
                  (equal (aff1-to-expr (aff1-make 0 42 32) 'x) 42)
                  (equal (aff1-to-expr (aff1-make 1 0 32) 'x) '(wrap 32 x)))))
    (format t "aff1: ok~%")

    ;; ========================================================================
    ;; 3. Multi-dimensional Affine transforms (2D, 3D, 4D: Z & Z/2^w Z)
    ;; ========================================================================
    ;; Unimodular 3x3 over Z (det = -1)
    (let* ((m3 '((1 2 0) (0 1 3) (0 0 -1)))
           (b3 '(7 -4 11))
           (f3 (affn-make m3 b3 nil))
           (f3i (affn-inverse f3))
           (id3 (affn-identity 3 nil)))
      (check "affn-3x3-unimodular-z"
             (and (= (affn-det m3 nil) -1)
                  (affn-invertible-p f3)
                  f3i
                  (affn-equal-p (affn-compose f3 f3i) id3)
                  (affn-equal-p (affn-compose f3i f3) id3)
                  (equal (affn-eval f3i (affn-eval f3 '(13 -29 5))) '(13 -29 5)))))

    ;; Non-unimodular over Z is rejected over Z, but invertible over Z/2^32 Z when det is odd!
    (let* ((m3-odd '((2 1 0) (1 3 1) (0 2 5))) ; det = 2*(15-2) - 1*(5-0) = 21 (odd!)
           (b3 '(10 20 30))
           (fz (affn-make m3-odd b3 nil))
           (fm (affn-make m3-odd b3 32))
           (fmi (affn-inverse fm))
           (id32 (affn-identity 3 32)))
      (check "affn-3x3-mod32-odd-det"
             (and (= (affn-det m3-odd nil) 21)
                  (not (affn-invertible-p fz))
                  (null (affn-inverse fz))
                  (affn-invertible-p fm)
                  fmi
                  (affn-equal-p (affn-compose fm fmi) id32)
                  (affn-equal-p (affn-compose fmi fm) id32)
                  (equal (affn-eval fmi (affn-eval fm '(100 200 300))) '(100 200 300)))))

    ;; Even-determinant matrix is non-invertible even mod 2^32
    (let ((feven (affn-make '((2 4) (1 4)) '(0 0) 32)))
      (check "affn-even-det-rejected"
             (and (not (affn-invertible-p feven)) (null (affn-inverse feven)))))

    ;; 4x4 modular affine composition & inversion over Z/2^64 Z
    (let* ((m4 '((1 0 2 0) (0 3 0 1) (0 0 1 4) (2 0 1 1))) ; det = 3*(1-0) - 2*... wait check det
           (d4 (affn-det m4 nil))
           (f4 (affn-make m4 '(100 200 300 400) 64))
           (f4i (affn-inverse f4)))
      (check "affn-4x4-mod64-inverse"
             (and (oddp d4) f4i
                  (affn-equal-p (affn-compose f4 f4i) (affn-identity 4 64))
                  (equal (affn-eval f4i (affn-eval f4 '(1 2 3 4))) '(1 2 3 4)))))
    (format t "affn: ok~%")

    ;; ========================================================================
    ;; 4. Stride/offset canonicalisation, multi-D range, and loop fusion
    ;; ========================================================================
    (let ((sc (affn-stride-canon '((j . 4) (i . 64) (j . 4) (k . 0) (z . 16)) 32)))
      (check "affn-stride-canon"
             (and (equal (getf sc :terms) '((i . 64) (z . 16) (j . 8)))
                  (= (getf sc :const) 32)
                  (= (getf sc :gcd) 8)
                  (equal (getf sc :factor-terms) '((i . 8) (z . 2) (j . 1)))
                  (= (getf sc :align-mod) 8)
                  (= (getf sc :align-rem) 0)
                  (= (getf sc :pow2-align) 3))
             sc))

    (let ((rg (affn-range '((i . 64) (j . 4)) 16 '((i 0 3) (j 0 15)) :width 32)))
      (check "affn-range-2d"
             (and (= (getf rg :lo) 16) (= (getf rg :hi) 268)
                  (null (getf rg :wrapped)) (= (getf rg :pow2-align) 2))
             rg))

    ;; Nested loop affine fusion: contiguous (coalescable) vs strided (wrap-delta)
    (let ((lf-ok (affn-loop-fuse 64 4 16 #x1000 :width 32))
          (lf-pad (affn-loop-fuse 80 4 16 #x1000 :width 32)))
      (check "affn-loop-fuse-coalescable"
             (and (getf lf-ok :coalescable)
                  (= (getf lf-ok :wrap-delta) 0)
                  (aff1-equal-p (getf lf-ok :fused-aff) (aff1-make 4 #x1000 32)))
             lf-ok)
      (check "affn-loop-fuse-strided-delta"
             (and (not (getf lf-pad :coalescable))
                  (= (getf lf-pad :wrap-delta) 16)
                  (null (getf lf-pad :fused-aff)))
             lf-pad))
    (format t "stride-range-loop: ok~%")

    ;; ========================================================================
    ;; 5. Live :affine rewrite hook & core-cas-simplify
    ;; ========================================================================
    (let ((inv5 (affine-mod-inv 5 32)))
      (check "affine-hook-mul-inverse-cancel"
             (equal (identity-rewrite `(wrap 32 (* ,inv5 (wrap 32 (* 5 x))))) '(wrap 32 x)))
      (check "affine-hook-compose-fuse"
             (equal (identity-rewrite '(wrap 32 (+ (* 3 (wrap 32 (+ (* 4 x) 5))) 7)))
                    '(wrap 32 (+ (* 12 x) 22))))
      (check "affine-hook-offset-fold"
             (equal (identity-rewrite '(wrap 16 (+ (wrap 16 (+ x 10)) 20)))
                    '(wrap 16 (+ x 30))))
      (check "affine-hook-offset-cancel"
             (equal (identity-rewrite '(wrap 8 (+ (wrap 8 (+ x 100)) 156)))
                    '(wrap 8 x)))
      (check "affine-hook-align-mask-mul"
             (eql (identity-rewrite '(logand (+ (* 16 x) 7) 15)) 7))
      (check "affine-hook-align-mask-ash"
             (eql (identity-rewrite '(logand (ash x 4) 15)) 0))
      (check "affine-hook-align-mask-var"
             (equal (identity-rewrite '(logand (+ (ash x 3) y) 7)) '(logand y 7)))
      (check "affine-cas-simplify-invert-chain"
             (let* ((f (aff1-make 5 13 32))
                    (fi (aff1-inverse f))
                    (expr `(wrap 32 (+ (* ,(aff1-a fi) (wrap 32 (+ (* 5 x) 13))) ,(aff1-b fi)))))
               (equal (core-cas-simplify expr) '(wrap 32 x)))))
    ;; Contextual facts derived from ABI/OS descriptors: stack alignment, page alignment, bounds
    (let ((ctx (derive-alg-context
                :os-desc '(:word-bits 64 :ptr-bits 64 :page-size 4096
                           :page-base-vars (page-base)
                           :var-align ((sp . 4))
                           :var-bounds ((idx 0 100))))))
      (check "affine-context-alignment"
             (and (= (alg-ctx-width ctx) 64)
                  (eql (affine-try-rewrite '(logand sp 15) :context ctx) 0)
                  (eql (affine-try-rewrite '(logand (+ sp 8) 15) :context ctx) 8)
                  (eql (affine-try-rewrite '(logand (+ page-base 64) 4095) :context ctx) 64)
                  (equal (core-cas-simplify '(logand (+ sp y) 15) :context ctx) '(logand y 15))))
      (check "affine-context-align-tightening"
             (multiple-value-bind (m r p2) (aff1-align (aff1-make 1 32 64) :var 'sp :context ctx)
               (and (= m 16) (= r 0) (= p2 4))))
      (check "affine-context-bounds-wrap-elide"
             (let ((rg (aff1-range (aff1-make 4 16 16) nil nil :var 'idx :context ctx)))
               (and (= (getf rg :lo) 16) (= (getf rg :hi) 416) (null (getf rg :wrapped))
                    (equal (affine-try-rewrite '(wrap 16 (+ (* 4 idx) 16)) :context ctx)
                           '(+ (* 4 idx) 16))))))
    ;; Derive contextual facts directly from a live Lisp ABI descriptor (no hardcoded ISA/ABI names)
    (let* ((hosts (and (fboundp 'abi-hosts) (abi-hosts)))
           (live-abi (and hosts (fboundp 'abi-of-host) (abi-of-host (first hosts)))))
      (when live-abi
        (let* ((dctx (derive-alg-context :abi live-abi))
               (sa (alg-ctx-stack-align dctx))
               (sp (abi live-abi :sp)))
          (check "affine-context-live-abi-derived"
                 (and (integerp sa) (> sa 0)
                      (integerp (alg-ctx-addr-bits dctx))
                      (or (null sp)
                          (eql (affine-try-rewrite `(logand ,sp ,(1- sa)) :context dctx) 0)))))))
    (format t "affine-rewrites: ok~%")

    (format t "core_affine failures: ~D~%" failures)
    (unless (= failures 0)
      (error "core_affine failed with ~D failures" failures))))

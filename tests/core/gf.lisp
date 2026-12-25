;;;; gf.lisp - exhaustive verification of src/core/gf.lisp and universal algebraic rules:
;;;;   1. Binary polynomials GF(2)[x]: clmul, divmod, gcd, ext-gcd, Frobenius sq, Rabin irreducibility
;;;;   2. GF(2^8), GF(2^32), and GF(2^128): mul, sq, pow, inv, Barrett & Montgomery CLMUL reduction
;;;;   3. GF(2) linear & affine bit-matrices: mul, rank, inverse, M^k, AES S-box affine derivation, IR
;;;;   4. Constant GF-multiplier matrix & shift-XOR IR decomposition
;;;;   5. General prime-power fields GF(p^n): GF(3^2), GF(5^2), GF(7^3) mul, inv, Fermat, Frobenius
;;;;   6. Live :gf rewrite hooks & universal algebraic identities in src/core/rules.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(let ((failures 0))
  (labels
    ((check (label ok &optional detail)
       (unless ok
         (incf failures)
         (format t "FAIL ~A~@[ (~S)~]~%" label detail))))

    ;; ========================================================================
    ;; 1. GF(2)[x] polynomial arithmetic & Rabin irreducibility test
    ;; ========================================================================
    (check "gf2-poly-basics"
           (and (= (gf2-poly-deg 0) -1)
                (= (gf2-poly-deg 1) 0)
                (= (gf2-poly-deg #x11B) 8)
                (= (gf2-clmul #x57 #x83) #x2B79)
                (= (gf2-sq-poly #b1011) #b1000101)
                (= (gf2-sq-poly #xAB) (gf2-clmul #xAB #xAB))))
    (multiple-value-bind (q r) (gf2-poly-divmod #x2B79 #x11B)
      (check "gf2-poly-divmod"
             (and (= (logxor (gf2-clmul q #x11B) r) #x2B79)
                  (< (gf2-poly-deg r) 8)
                  (= r (aes-gf-mul #x57 #x83)))
             (list q r)))
    (multiple-value-bind (g u v) (gf2-poly-ext-gcd #x53 #x11B)
      (check "gf2-poly-ext-gcd"
             (and (= g 1) (= (logxor (gf2-clmul u #x53) (gf2-clmul v #x11B)) 1))
             (list g u v)))
    ;; Rabin irreducibility test across small and cryptographic polynomials
    (let ((ghash-poly (logior (ash 1 128) #x87)))
      (check "gf2-irreducible-test"
             (and (gf2-poly-irreducible-p #b11)             ; x + 1
                  (gf2-poly-irreducible-p #b111)            ; x^2 + x + 1
                  (not (gf2-poly-irreducible-p #b101))      ; (x+1)^2
                  (gf2-poly-irreducible-p #x13)             ; x^4 + x + 1
                  (gf2-poly-irreducible-p #x11B)            ; AES GF(2^8)
                  (not (gf2-poly-irreducible-p #x101))      ; (x+1)^8
                  (not (gf2-poly-irreducible-p (gf2-clmul #b111 #x13))) ; reducible deg 6
                  (gf2-poly-irreducible-p #x104C11DB7)      ; IEEE CRC-32 poly
                  (gf2-poly-irreducible-p ghash-poly))))    ; GHASH GF(2^128)
    (format t "gf2-poly: ok~%")

    ;; ========================================================================
    ;; 2. GF(2^8), GF(2^32), and GF(2^128): field ops, Barrett & Montgomery
    ;; ========================================================================
    ;; Exhaustive GF(2^8) (#x11B): parity with aes-gf-mul, inv, sq, Barrett, Montgomery
    (let* ((poly8 #x11B)
           (mu8 (gf2n-barrett-mu 8 poly8))
           (mp8 (gf2n-mont-params 8 poly8))
           (pinv8 (getf mp8 :pinv))
           (r2-8 (getf mp8 :r2))
           (bad-mul 0) (bad-inv 0) (bad-bar 0) (bad-mont 0) (bad-frob 0))
      (dotimes (a 256)
        (let ((inv (gf2n-inv a 8 poly8 :zero-to-zero t)))
          (if (= a 0)
              (unless (= inv 0) (incf bad-inv))
              (unless (and (= (gf2n-mul a inv 8 poly8) 1)
                           (= (gf2n-pow a 255 8 poly8) 1)
                           (= inv (gf2n-pow a 254 8 poly8)))
                (incf bad-inv))))
        (unless (= (gf2n-sq a 8 poly8) (gf2n-mul a a 8 poly8)) (incf bad-frob))
        (dotimes (b 256)
          (let* ((ref (aes-gf-mul a b))
                 (gmul (gf2n-mul a b 8 poly8))
                 (prod (gf2-clmul a b))
                 (bar (gf2n-barrett-reduce prod 8 poly8 mu8))
                 (a-bar (gf2n-mont-mul a r2-8 8 poly8 pinv8))
                 (b-bar (gf2n-mont-mul b r2-8 8 poly8 pinv8))
                 (m-res (gf2n-mont-reduce (gf2n-mont-mul a-bar b-bar 8 poly8 pinv8) 8 poly8 pinv8)))
            (unless (= gmul ref) (incf bad-mul))
            (unless (= bar ref) (incf bad-bar))
            (unless (= m-res ref) (incf bad-mont))
            (when (= (mod (+ a b) 17) 0)
              ;; Frobenius linearity: (a + b)^2 = a^2 + b^2
              (unless (= (gf2n-sq (logxor a b) 8 poly8)
                         (logxor (gf2n-sq a 8 poly8) (gf2n-sq b 8 poly8)))
                (incf bad-frob))))))
      (check "gf2^8-mul-exhaustive-65536" (= bad-mul 0) bad-mul)
      (check "gf2^8-inv-exhaustive-256" (= bad-inv 0) bad-inv)
      (check "gf2^8-barrett-exhaustive-65536" (= bad-bar 0) bad-bar)
      (check "gf2^8-montgomery-exhaustive-65536" (= bad-mont 0) bad-mont)
      (check "gf2^8-frobenius" (= bad-frob 0) bad-frob))

    ;; GF(2^32) (IEEE CRC-32 polynomial #x104C11DB7)
    (let* ((poly32 #x104C11DB7)
           (mu32 (gf2n-barrett-mu 32 poly32))
           (mp32 (gf2n-mont-params 32 poly32))
           (pinv32 (getf mp32 :pinv))
           (r2-32 (getf mp32 :r2))
           (a #xDEADBEEF)
           (b #x12345678)
           (prod (gf2-clmul a b))
           (ref (gf2n-mul a b 32 poly32))
           (inv-a (gf2n-inv a 32 poly32))
           (bar (gf2n-barrett-reduce prod 32 poly32 mu32))
           (a-bar (gf2n-mont-mul a r2-32 32 poly32 pinv32))
           (b-bar (gf2n-mont-mul b r2-32 32 poly32 pinv32))
           (mont (gf2n-mont-reduce (gf2n-mont-mul a-bar b-bar 32 poly32 pinv32) 32 poly32 pinv32)))
      (check "gf2^32-ops-barrett-mont-frob"
             (and (= (gf2n-mul a inv-a 32 poly32) 1)
                  (= (gf2n-div ref a 32 poly32) b)
                  (= bar ref)
                  (= mont ref)
                  (= (gf2n-sq (logxor a b) 32 poly32)
                     (logxor (gf2n-sq a 32 poly32) (gf2n-sq b 32 poly32))))))

    ;; GF(2^128) (GHASH polynomial x^128 + x^7 + x^2 + x + 1)
    (let* ((poly128 (logior (ash 1 128) #x87))
           (mu128 (gf2n-barrett-mu 128 poly128))
           (mp128 (gf2n-mont-params 128 poly128))
           (pinv128 (getf mp128 :pinv))
           (r2-128 (getf mp128 :r2))
           (a #x0123456789ABCDEF0F1E2D3C4B5A6978)
           (b #xFEDCBA9876543210A5A5A5A55A5A5A5A)
           (prod (gf2-clmul a b))
           (ref (gf2n-mul a b 128 poly128))
           (inv-a (gf2n-inv a 128 poly128))
           (bar (gf2n-barrett-reduce prod 128 poly128 mu128))
           (a-bar (gf2n-mont-mul a r2-128 128 poly128 pinv128))
           (b-bar (gf2n-mont-mul b r2-128 128 poly128 pinv128))
           (mont (gf2n-mont-reduce (gf2n-mont-mul a-bar b-bar 128 poly128 pinv128) 128 poly128 pinv128)))
      (check "gf2^128-ops-barrett-mont-frob"
             (and (= (gf2n-mul a inv-a 128 poly128) 1)
                  (= (gf2n-div ref b 128 poly128) a)
                  (= bar ref)
                  (= mont ref)
                  (= (gf2n-sq (logxor a b) 128 poly128)
                     (logxor (gf2n-sq a 128 poly128) (gf2n-sq b 128 poly128))))))
    (format t "gf2n-fields: ok~%")

    ;; ========================================================================
    ;; 3. GF(2) Linear & Affine bit-matrices (incl. AES S-box affine derivation)
    ;; ========================================================================
    ;; AES S-box forward affine layer: circulant row 0 = #xF1 (bits 0,4,5,6,7), bias = #x63
    (let* ((aes-mat (loop for i below 8
                          collect (logand (logior (ash #xF1 i) (ash #xF1 (- i 8))) #xFF)))
           (aes-af (gf2-aff-make aes-mat #x63))
           (aes-af-inv (gf2-aff-inverse aes-af))
           (bad-sbox 0))
      (check "gf2-aes-affine-invertible"
             (and (= (gf2-mat-rank aes-mat 8) 8)
                  aes-af-inv
                  (gf2-aff-identity-p (gf2-aff-compose aes-af aes-af-inv))
                  (gf2-aff-identity-p (gf2-aff-compose aes-af-inv aes-af))))
      ;; Verify all 256 AES S-box and InvS-box entries derived purely from GF(2^8) inv + GF(2) affine!
      (dotimes (x 256)
        (let ((fwd (gf2-aff-apply aes-af (gf2n-inv x 8 #x11B :zero-to-zero t)))
              (inv (gf2n-inv (gf2-aff-apply aes-af-inv x) 8 #x11B :zero-to-zero t)))
          (unless (and (= fwd (aref *aes-sbox* x))
                       (= inv (aref *aes-inv-sbox* x)))
            (incf bad-sbox))))
      (check "gf2-aes-sbox-and-invsbox-256" (= bad-sbox 0) bad-sbox)
      ;; Circulant bit-matrix IR lowering emits bit rotations
      (let ((ir (gf2-aff-to-expr aes-af 'x)))
        (check "gf2-circulant-ir"
               (and (consp ir) (eq (car ir) 'logxor) (eql (third ir) #x63)) ir)))

    ;; Bit-permutation matrix & matrix power M^k
    (let* ((pmat (gf2-mat-perm '(3 0 1 2))) ; 4-bit rotate left by 1
           (p2 (gf2-mat-pow pmat 2))
           (p4 (gf2-mat-pow pmat 4))
           (pinv (gf2-mat-inverse pmat)))
      (check "gf2-mat-perm-pow-inv"
             (and (equal p4 (gf2-mat-identity 4))
                  (= (gf2-mat-apply pmat #b1001) #b0011)
                  (= (gf2-mat-apply p2 #b1001) #b0110)
                  (= (gf2-mat-apply pinv (gf2-mat-apply pmat #b1011)) #b1011)))
      ;; Singular matrix rejected
      (check "gf2-mat-singular"
             (and (= (gf2-mat-rank '(#b101 #b010 #b111) 3) 2)
                  (null (gf2-mat-inverse '(#b101 #b010 #b111))))))

    ;; Constant GF(2^8) multiplier matrix & IR decomposition
    (let ((m14 (gf2n-const-mul-matrix 14 8 #x11B))
          (m9 (gf2n-const-mul-matrix 9 8 #x11B))
          (bad-cm 0))
      (dotimes (v 256)
        (unless (and (= (gf2-mat-apply m14 v) (aref *aes-mul14* v))
                     (= (gf2-mat-apply m9 v) (aref *aes-mul9* v)))
          (incf bad-cm)))
      (check "gf2n-const-mul-matrix-256" (= bad-cm 0) bad-cm)
      (check "gf2n-const-mul-form-special"
             (and (eql (gf2n-const-mul-form 0 'x 8 #x11B) 0)
                  (equal (gf2n-const-mul-form 1 'x 8 #x11B) '(wrap 8 x))
                  (equal (gf2n-const-mul-form 2 'x 8 #x11B)
                         '(logxor (wrap 8 (ash x 1)) (if (= (bit-at x 7) 1) 27 0))))))
    (format t "gf2-matrices: ok~%")

    ;; ========================================================================
    ;; 4. General prime-power fields GF(p^n): GF(3^2), GF(5^2), GF(7^3)
    ;; ========================================================================
    ;; GF(3^2) mod (x^2 + 1) = (1 0 1) over GF(3)
    (let ((p 3) (modp '(1 0 1)) (bad-gf3 0))
      (dotimes (a0 3)
        (dotimes (a1 3)
          (let ((a (gfp-poly-norm (list a0 a1) p)))
            (when a
              (let ((ai (gfpn-inv a p modp)))
                (unless (and (equal (gfpn-mul a ai p modp) '(1))
                             (equal (gfpn-pow a 8 p modp) '(1))) ; 3^2 - 1 = 8
                  (incf bad-gf3))))
            (let ((b '(2 1)))
              ;; Frobenius in char 3: (a + b)^3 == a^3 + b^3
              (unless (equal (gfpn-frobenius (gfp-poly-add a b p) p modp)
                             (gfp-poly-add (gfpn-frobenius a p modp)
                                           (gfpn-frobenius b p modp) p))
                (incf bad-gf3))))))
      (check "gfpn-gf3^2-exhaustive" (= bad-gf3 0) bad-gf3))

    ;; GF(5^2) mod (x^2 + 2) = (2 0 1) over GF(5)
    (let* ((p 5) (modp '(2 0 1))
           (a '(3 4)) (b '(1 2))
           (ai (gfpn-inv a p modp)))
      (check "gfpn-gf5^2"
             (and (equal (gfpn-mul a ai p modp) '(1))
                  (equal (gfpn-pow a 24 p modp) '(1))
                  (equal (gfpn-frobenius (gfp-poly-add a b p) p modp)
                         (gfp-poly-add (gfpn-frobenius a p modp)
                                       (gfpn-frobenius b p modp) p)))))

    ;; GF(7^3) mod (x^3 + 3x + 2) = (2 3 0 1) over GF(7) (irreducible over GF(7))
    (let* ((p 7) (modp '(2 3 0 1))
           (a '(5 2 6)) (b '(1 4 3))
           (ai (gfpn-inv a p modp)))
      (check "gfpn-gf7^3"
             (and (equal (gfpn-mul a ai p modp) '(1))
                  (equal (gfpn-pow a 342 p modp) '(1)) ; 7^3 - 1 = 342
                  (equal (gfpn-frobenius (gfp-poly-add a b p) p modp)
                         (gfp-poly-add (gfpn-frobenius a p modp)
                                       (gfpn-frobenius b p modp) p)))))
    (format t "gfpn-fields: ok~%")

    ;; ========================================================================
    ;; 5. Live :gf rewrite hooks & universal rules.lisp algebraic identities
    ;; ========================================================================
    (let* ((m (gf2-mat-perm '(3 0 1 2)))
           (af (gf2-aff-make m #b0101))
           (afi (gf2-aff-inverse af)))
      (check "gf-hook-rewrites"
             (and (eql (identity-rewrite '(clmul 64 x 0)) 0)
                  (equal (identity-rewrite '(clmul 64 1 x)) '(wrap 64 x))
                  (eql (identity-rewrite '(clmul 8 #x57 #x83)) #x2B79)
                  (equal (identity-rewrite '(clmul 64 (logxor a b) (logxor a b)))
                         '(logxor (clmul 64 a a) (clmul 64 b b)))
                  (equal (identity-rewrite '(gf2n-mul x x 8 #x11B)) '(gf2n-sq x 8 #x11B))
                  (equal (identity-rewrite '(gf2n-sq (logxor a b) 8 #x11B))
                         '(logxor (gf2n-sq a 8 #x11B) (gf2n-sq b 8 #x11B)))
                  (equal (identity-rewrite '(gf2n-inv (gf2n-inv x 8 #x11B) 8 #x11B)) '(wrap 8 x))
                  (equal (identity-rewrite `(gf2-aff-apply ',afi (gf2-aff-apply ',af x))) 'x))))

    ;; Contextual GF(2^n) strategy selection & implicit-field rewrites
    (let ((ctx-clmul (derive-alg-context :overrides '(:has-clmul t :gf-deg 8 :gf-poly #x11B)))
          (ctx-sw (derive-alg-context :overrides '(:has-clmul nil :gf-deg 8 :gf-poly #x11B))))
      (check "gf-context-strategy"
             (and (eq (getf (gf2n-reduce-strategy 8 #x11B :context ctx-clmul) :strategy) :barrett-clmul)
                  (eq (getf (gf2n-reduce-strategy 8 #x11B :context ctx-sw) :strategy) :shift-xor)
                  (eq (getf (gf2n-reduce-strategy 8 #x11B :prefer :montgomery-clmul) :strategy) :montgomery-clmul)
                  (equal (gf-try-rewrite '(gf2n-mul x x) :context ctx-clmul) '(gf2n-sq x 8 #x11B))
                  (eql (gf-try-rewrite '(gf2n-mul #x57 #x83) :context ctx-clmul) (aes-gf-mul #x57 #x83)))))

    ;; Universal rules.lisp algebraic identities via identity-rewrite & core-cas-simplify
    (check "rules-universal-algebraic"
           (and (equal (identity-rewrite '(lognot (lognot x))) 'x)
                (equal (identity-rewrite '(logand x x)) 'x)
                (equal (identity-rewrite '(logior x x)) 'x)
                (eql (identity-rewrite '(logand x (lognot x))) 0)
                (eql (identity-rewrite '(logior x (lognot x))) -1)
                (eql (identity-rewrite '(logxor x (lognot x))) -1)
                (equal (identity-rewrite '(logior a (logand a b))) 'a)
                (equal (identity-rewrite '(logand a (logior a b))) 'a)
                (equal (identity-rewrite '(- (- x))) 'x)
                (eql (identity-rewrite '(* x 0)) 0)
                (equal (identity-rewrite '(* 1 x)) 'x)
                (equal (identity-rewrite '(ash x 0)) 'x)
                (equal (identity-rewrite '(wrap 32 (wrap 32 x))) '(wrap 32 x))
                (equal (identity-rewrite '(wrap 32 (lognot (wrap 32 x)))) '(wrap 32 (lognot x)))
                (equal (identity-rewrite '(wrap 32 (- (wrap 32 x)))) '(wrap 32 (- x)))
                (equal (core-cas-simplify '(lognot (lognot (logior a (logand a (wrap 32 (wrap 32 b)))))))
                       'a)))
    (check "rules-own-alg-bridge-set"
           (let ((rs (rewrites-with-sets (identity-cover-rewrites) '(:alg-bridge))))
             (and (assoc 'xor-as-ior-minus-and rs)
                  (assoc 'add-as-xor-plus-carry rs)
                  (assoc 'neg-as-lognot-plus-one rs)
                  (assoc 'lognot-as-sub-neg1 rs)
                  (null (assoc 'xor-as-ior-minus-and (identity-cover-rewrites))))))
    (format t "gf-and-rules: ok~%")

    (format t "core_gf failures: ~D~%" failures)
    (unless (= failures 0)
      (error "core_gf failed with ~D failures" failures))))

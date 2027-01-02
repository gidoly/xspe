;;;; sleg.lisp - unit tests for src/core/sleg.lisp (build-time slotted e-graph core, [SLEG25], #6028).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sleg-test-pkg (:use :cl))

(in-package :core)

(let ((failures 0))
  (labels
    ((check (label ok &optional detail)
       (unless ok
         (incf failures)
         (format t "FAIL ~A~@[ (~S)~]~%" label detail))))

    ;; ========================================================================
    ;; 1. Alpha-equivalence and cross-scope sharing
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (l1 (sleg-add-expr eg '(lam x (add x 1))))
           (l2 (sleg-add-expr eg '(lam y (add y 1))))
           (c1 (sleg-class-of eg l1)))
      (check "alpha-same-id" (= (sleg-app-id l1) (sleg-app-id l2)) (list l1 l2))
      (check "alpha-empty-slots" (null (sleg-class-slots c1)) (sleg-class-slots c1))
      (check "alpha-single-node" (= (hash-table-count (sleg-class-nodes c1)) 1)
             (hash-table-count (sleg-class-nodes c1)))
      (check "alpha-equiv" (sleg-equiv-p eg l1 l2)))

    (let* ((eg (make-sleg))
           (n1 (sleg-add-expr eg '(lam x (lam y (add x y)))))
           (n2 (sleg-add-expr eg '(lam u (lam v (add u v)))))
           (n3 (sleg-add-expr eg '(lam x (lam y (add y x))))))
      (check "nested-alpha-same" (= (sleg-app-id n1) (sleg-app-id n2)))
      (check "nested-swapped-distinct" (/= (sleg-app-id n1) (sleg-app-id n3))))

    ;; Cross-scope sharing (de Bruijn fails to share 0+1 and 0+2; slotted shares them in 1 class)
    (let* ((eg (make-sleg))
           (inner (sleg-add-expr eg '(lam x (add x w))))
           (stats-before (sleg-stats eg))
           (outer (sleg-add-expr eg '(lam w (pair (lam x (add x w)) (lam y (lam x (add x w)))))))
           (stats-after (sleg-stats eg)))
      (declare (ignore inner))
      ;; Only pair, inner-lam-y, outer-lam-w should be added (3 new classes, not duplicating (lam x (add x w)))
      (check "cross-scope-shared-classes"
             (= (- (getf stats-after :leaders) (getf stats-before :leaders)) 3)
             (list stats-before stats-after))
      (check "cross-scope-closed" (null (sleg-app-slots eg outer))))
    (format t "alpha: ok~%")

    ;; ========================================================================
    ;; 2. Capture-avoiding beta-reduction, explicit let-subst, and eta-guard
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (term (sleg-add-expr eg '((lam x (lam y (add x y))) y)))
           (beta (make-sleg-rule 'beta '(app (lam $x ?body) ?e) '(:subst ?body $x ?e))))
      (sleg-saturate eg (list beta) :max-iters 5)
      (let ((expected (sleg-add-expr eg '(lam z (add y z))))
            (captured (sleg-add-expr eg '(lam y (add y y)))))
        (check "beta-no-capture-equiv" (sleg-equiv-p eg term expected))
        (check "beta-not-captured" (not (sleg-equiv-p eg term captured))))
      (multiple-value-bind (ext cost) (sleg-extract eg term)
        (check "beta-extract-shape"
               (and (consp ext) (eq (car ext) 'lam)
                    (symbolp (second ext))
                    (not (eq (second ext) 'y))
                    (equal (third ext) (list 'add 'y (second ext))))
               (list ext cost))
        (check "beta-extract-roundtrip"
               (sleg-equiv-p eg term (sleg-add-expr eg ext)) ext)))

    ;; Explicit let-based capture-avoiding substitution rules ([SLEG25] Listing 1)
    (let* ((eg (make-sleg))
           (term (sleg-add-expr eg '((lam x (lam y (add x y))) y)))
           (rules
            (list
             (make-sleg-rule 'let-intro '(app (lam $x ?body) ?e) '(let ($x ?e) ?body))
             (make-sleg-rule 'let-unused '(let ($x ?e) ?b) '?b
                             :when (lambda (g m) (not (sleg-slot-free-in-p g m '$x '?b))))
             (make-sleg-rule 'let-var-same '(let ($x ?e) (var $x)) '?e)
             (make-sleg-rule 'let-add '(let ($x ?e) (add ?a ?b))
                             '(add (let ($x ?e) ?a) (let ($x ?e) ?b))
                             :when (lambda (g m)
                                     (or (sleg-slot-free-in-p g m '$x '?a)
                                         (sleg-slot-free-in-p g m '$x '?b))))
             (make-sleg-rule 'let-lam-diff '(let ($x ?e) (lam $y ?body))
                             '(lam $y (let ($x ?e) ?body))
                             :when (lambda (g m) (sleg-slot-free-in-p g m '$x '?body))))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 10)
        (declare (ignore iters stats))
        (check "let-subst-saturated" sat)
        (check "let-subst-equiv" (sleg-equiv-p eg term (sleg-add-expr eg '(lam z (add y z)))))
        (check "let-subst-no-capture" (not (sleg-equiv-p eg term (sleg-add-expr eg '(lam y (add y y))))))))

    ;; Eta-reduction side condition and automatic bound-slot escape rejection
    (let* ((eg (make-sleg))
           (good (sleg-add-expr eg '(lam x (app f x))))
           (f-var (sleg-add-expr eg 'f))
           (self-app (sleg-add-expr eg '(lam x (app x x))))
           (id-lam (sleg-add-expr eg '(lam x x)))
           (eta (make-sleg-rule 'eta '(lam $x (app ?f $x)) '?f
                                :when (lambda (g m) (not (sleg-slot-free-in-p g m '$x '?f)))))
           (bogus (make-sleg-rule 'bogus-drop-lam '(lam $x ?body) '?body)))
      (sleg-saturate eg (list eta) :max-iters 5)
      (check "eta-valid" (sleg-equiv-p eg good f-var))
      (check "eta-blocked-free" (not (sleg-equiv-p eg self-app f-var)))
      ;; Bogus rule attempting to drop binder $x when $x is free in ?body must be rejected
      (let ((changed (sleg-apply-rule eg bogus)))
        (check "escape-guard-rejected" (= changed 0) changed)
        (check "escape-guard-closed" (null (sleg-app-slots eg id-lam)))))
    (format t "beta-capture: ok~%")

    ;; ========================================================================
    ;; 3. Commutativity via symmetry groups (G) and parent symmetry propagation
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (ab (sleg-add-expr eg '(add a b)))
           (ba (sleg-add-expr eg '(add b a)))
           (neg-ab (sleg-add-expr eg '(neg (add a b))))
           (add-cls (sleg-class-of eg ab)))
      (check "comm-same-class-before" (= (sleg-app-id ab) (sleg-app-id ba)))
      (check "comm-distinct-before" (not (sleg-equiv-p eg ab ba)))
      (check "comm-order-1-before" (= (sleg-group-order (sleg-class-group add-cls)) 1))
      ;; Union (add a b) == (add b a): grows G without duplicating e-nodes!
      (sleg-union eg ab ba)
      (sleg-rebuild eg)
      (let ((cls-after (sleg-class-of eg ab)))
        (check "comm-order-2-after" (= (sleg-group-order (sleg-class-group cls-after)) 2))
        (check "comm-still-1-node" (= (hash-table-count (sleg-class-nodes cls-after)) 1)))
      ;; Fresh variables (add c d) and (add d c) are IMMEDIATELY equivalent in O(1)!
      (let* ((cd (sleg-add-expr eg '(add c d)))
             (dc (sleg-add-expr eg '(add d c)))
             (neg-cd (sleg-add-expr eg '(neg (add c d))))
             (neg-dc (sleg-add-expr eg '(neg (add d c))))
             (neg-cls (sleg-class-of eg neg-ab)))
        (check "comm-cd-immediate" (sleg-equiv-p eg cd dc))
        ;; Parent (neg (add ...)) automatically inherited the transposition symmetry on rebuild!
        (check "comm-parent-order-2" (= (sleg-group-order (sleg-class-group neg-cls)) 2))
        (check "comm-parent-immediate" (sleg-equiv-p eg neg-cd neg-dc))))

    ;; Schreier-Sims S_3 generation: transposition + 3-cycle => order 6, all 6 perms equiv
    (let* ((eg (make-sleg))
           (abc (sleg-add-expr eg '(sum3 a b c)))
           (bac (sleg-add-expr eg '(sum3 b a c)))
           (bca (sleg-add-expr eg '(sum3 b c a))))
      (sleg-union eg abc bac)
      (sleg-union eg abc bca)
      (sleg-rebuild eg)
      (let ((cls (sleg-class-of eg abc)))
        (check "s3-group-order-6" (= (sleg-group-order (sleg-class-group cls)) 6)
               (sleg-group-order (sleg-class-group cls)))
        (check "s3-single-node" (= (hash-table-count (sleg-class-nodes cls)) 1))
        (let ((pqr (sleg-add-expr eg '(sum3 p q r)))
              (perms (list '(sum3 p q r) '(sum3 p r q) '(sum3 q p r)
                           '(sum3 q r p) '(sum3 r p q) '(sum3 r q p))))
          (check "s3-all-6-perms-equiv"
                 (every (lambda (e) (sleg-equiv-p eg pqr (sleg-add-expr eg e))) perms)))))

    ;; Schreier-Sims S_4 generation (4 slots): transposition (0 1) + 4-cycle (0 1 2 3) => order 24
    (let* ((eg (make-sleg))
           (abcd (sleg-add-expr eg '(sum4 a b c d)))
           (bacd (sleg-add-expr eg '(sum4 b a c d)))
           (bcda (sleg-add-expr eg '(sum4 b c d a))))
      (sleg-union eg abcd bacd)
      (sleg-union eg abcd bcda)
      (sleg-rebuild eg)
      (let* ((cls (sleg-class-of eg abcd))
             (grp (sleg-class-group cls))
             (elems (sleg-group-elements grp)))
        (check "s4-group-order-24" (= (sleg-group-order grp) 24) (sleg-group-order grp))
        (check "s4-elements-count-24" (= (length elems) 24) (length elems))
        (check "s4-single-node" (= (hash-table-count (sleg-class-nodes cls)) 1))
        (let ((pqrs (sleg-add-expr eg '(sum4 p q r s)))
              (samples (list '(sum4 p q r s) '(sum4 s r q p) '(sum4 r p s q)
                             '(sum4 q s p r) '(sum4 s q r p) '(sum4 p s q r))))
          (check "s4-perms-equiv"
                 (every (lambda (e) (sleg-equiv-p eg pqrs (sleg-add-expr eg e))) samples)))))

    ;; Schreier-Sims D_4 generation (4 slots): 4-cycle + reflection => order 8 (strict subgroup of S_4)
    (let* ((eg (make-sleg))
           (abcd (sleg-add-expr eg '(quad a b c d)))
           (bcda (sleg-add-expr eg '(quad b c d a)))
           (dcba (sleg-add-expr eg '(quad d c b a))))
      (sleg-union eg abcd bcda)
      (sleg-union eg abcd dcba)
      (sleg-rebuild eg)
      (let* ((cls (sleg-class-of eg abcd))
             (grp (sleg-class-group cls)))
        (check "d4-group-order-8" (= (sleg-group-order grp) 8) (sleg-group-order grp))
        (check "d4-single-node" (= (hash-table-count (sleg-class-nodes cls)) 1))
        (let ((pqrs (sleg-add-expr eg '(quad p q r s))))
          (check "d4-rot180-equiv" (sleg-equiv-p eg pqrs (sleg-add-expr eg '(quad r s p q))))
          (check "d4-flip-equiv" (sleg-equiv-p eg pqrs (sleg-add-expr eg '(quad q p s r))))
          (check "d4-odd-transp-not-equiv"
                 (not (sleg-equiv-p eg pqrs (sleg-add-expr eg '(quad q p r s))))))))
    (format t "symmetry: ok~%")

    ;; ========================================================================
    ;; 4. Redundant slot dropping and orbit-closed propagation
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (mx0 (sleg-add-expr eg '(mul x 0)))
           (zero (sleg-add-expr eg 0))
           (parent-x (sleg-add-expr eg '(f (mul x 0)))))
      (check "drop-slot-before" (= (length (sleg-app-slots eg mx0)) 1))
      (check "drop-parent-before" (= (length (sleg-app-slots eg parent-x)) 1))
      (sleg-union eg mx0 zero)
      (sleg-rebuild eg)
      (check "drop-slot-nil" (null (sleg-class-slots (sleg-class-of eg mx0))))
      (check "drop-equiv-other-var" (sleg-equiv-p eg (sleg-add-expr eg '(mul y 0)) zero))
      (check "drop-parent-propagated" (null (sleg-class-slots (sleg-class-of eg parent-x))))
      (check "drop-parent-equiv"
             (sleg-equiv-p eg (sleg-add-expr eg '(f (mul a 0)))
                              (sleg-add-expr eg '(f (mul b 0))))))

    ;; Orbit closure on redundant slot drop: symmetric add(a, b) == id(a) must drop BOTH a and b
    (let* ((eg (make-sleg))
           (ab (sleg-add-expr eg '(symop a b)))
           (ba (sleg-add-expr eg '(symop b a)))
           (just-a (sleg-add-expr eg '(unary a))))
      (sleg-union eg ab ba)
      (sleg-rebuild eg)
      (check "orbit-drop-sym-2" (= (sleg-group-order (sleg-class-group (sleg-class-of eg ab))) 2))
      (sleg-union eg ab just-a)
      (sleg-rebuild eg)
      (check "orbit-drop-both-slots" (null (sleg-class-slots (sleg-class-of eg ab)))))
    (format t "slot-drop: ok~%")

    ;; ========================================================================
    ;; 5. Array map fusion and RVSDG-style theta / let loop rules
    ;; ========================================================================
    ;; 5a. Map fusion via higher-order map-fusion + beta-reduction (zero shifting rules!)
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(map (lam x (f x)) (map (lam y (g y)) xs))))
           (rules
            (list
             (make-sleg-rule 'map-fusion
                             '(map ?fn1 (map ?fn2 ?arr))
                             '(map (lam $z (app ?fn1 (app ?fn2 $z))) ?arr))
             (make-sleg-rule 'beta
                             '(app (lam $x ?body) ?e)
                             '(:subst ?body $x ?e)))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 10)
        (check "map-fusion-saturated" sat (list iters stats))
        (check "map-fusion-tiny-graph"
               (and (<= (getf stats :leaders) 25)
                    (<= (getf stats :nodes) 35))
               stats)
        (let ((fused (sleg-add-expr eg '(map (lam z (f (g z))) xs))))
          (check "map-fusion-equiv" (sleg-equiv-p eg prog fused))
          (multiple-value-bind (ext cost) (sleg-extract eg prog)
            (declare (ignore cost))
            (check "map-fusion-extracted-fused"
                   (and (consp ext) (eq (car ext) 'map)
                        (consp (second ext)) (eq (caadr ext) 'lam)
                        (eq (third ext) 'xs)
                        (sleg-equiv-p eg (sleg-add-expr eg ext) fused))
                   ext)))))

    ;; 5b. Multi-stage map fusion chain (f4 o f3) o (f2 o f1)
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(map (lam x (f4 (f3 x))) (map (lam y (f2 (f1 y))) xs))))
           (rules
            (list
             (make-sleg-rule 'map-fusion-direct
                             '(map (lam $x ?b1) (map (lam $y ?b2) ?arr))
                             '(map (lam $z (:subst ?b1 $x (:subst ?b2 $y $z))) ?arr)))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 5)
        (declare (ignore iters))
        (check "map-chain-saturated" sat)
        (check "map-chain-tiny" (<= (getf stats :nodes) 25) stats)
        (check "map-chain-equiv"
               (sleg-equiv-p eg prog (sleg-add-expr eg '(map (lam z (f4 (f3 (f2 (f1 z))))) xs))))))

    ;; 5c. RVSDG-style let-inlining into theta with colliding binder name (no capture!)
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(let (a (add k 1)) (theta (k 0) (add k a)))))
           (rules
            (list
             (make-sleg-rule 'let-inline '(let ($x ?rhs) ?body) '(:subst ?body $x ?rhs)))))
      (sleg-saturate eg rules :max-iters 5)
      (let ((expected (sleg-add-expr eg '(theta (w 0) (add w (add k 1)))))
            (captured (sleg-add-expr eg '(theta (k 0) (add k (add k 1))))))
        (check "theta-let-equiv" (sleg-equiv-p eg prog expected))
        (check "theta-let-no-capture" (not (sleg-equiv-p eg prog captured)))
        (multiple-value-bind (ext cost) (sleg-extract eg prog)
          (declare (ignore cost))
          (check "theta-let-extract-no-capture"
                 (and (consp ext) (eq (car ext) 'theta)
                      (not (eq (first (second ext)) 'k))
                      (sleg-equiv-p eg (sleg-add-expr eg ext) expected))
                 ext))))

    ;; 5d. RVSDG theta simplification + algebraic identities -> collapses to init
    (let* ((eg (make-sleg))
           (prog (sleg-add-expr eg '(theta (x init) (add x (mul y 0)))))
           (init-app (sleg-add-expr eg 'init))
           (rules
            (list
             (make-sleg-rule 'mul-zero '(mul ?a 0) '0)
             (make-sleg-rule 'add-zero '(add ?a 0) '?a)
             (make-sleg-rule 'theta-id '(theta ($x ?init) $x) '?init))))
      (multiple-value-bind (sat iters stats) (sleg-saturate eg rules :max-iters 10)
        (declare (ignore iters stats))
        (check "theta-collapse-saturated" sat)
        (check "theta-collapse-equiv" (sleg-equiv-p eg prog init-app))
        (check "theta-collapse-dropped-y"
               (equal (sleg-app-slots eg prog) (sleg-app-slots eg init-app)))
        (multiple-value-bind (ext cost) (sleg-extract eg prog)
          (check "theta-collapse-extract" (and (eq ext 'init) (= cost 1)) (list ext cost)))))
    (format t "fusion-theta: ok~%")

    ;; ========================================================================
    ;; 6. Cost-based extraction with custom cost models
    ;; ========================================================================
    (let* ((eg (make-sleg))
           (expr (sleg-add-expr eg '(mul x 2)))
           (rules (list (make-sleg-rule 'mul2-to-add '(mul ?a 2) '(add ?a ?a)))))
      (sleg-saturate eg rules :max-iters 5)
      ;; Cost model A: mul costs 10, add costs 1 -> prefers (add x x)
      (multiple-value-bind (e-add c-add)
          (sleg-extract eg expr
                        :cost-fn (lambda (op args ccs)
                                   (declare (ignore args))
                                   (+ (case op
                                        (mul 10)
                                        (add 1)
                                        (t 1))
                                      (reduce #'+ ccs :initial-value 0))))
        (check "cost-prefers-add" (and (equal e-add '(add x x)) (= c-add 3)) (list e-add c-add)))
      ;; Cost model B: add costs 10, mul costs 1 -> prefers (mul x 2)
      (multiple-value-bind (e-mul c-mul)
          (sleg-extract eg expr
                        :cost-fn (lambda (op args ccs)
                                   (declare (ignore args))
                                   (+ (case op
                                        (add 10)
                                        (mul 1)
                                        (t 1))
                                      (reduce #'+ ccs :initial-value 0))))
        (check "cost-prefers-mul" (and (equal e-mul '(mul x 2)) (= c-mul 3)) (list e-mul c-mul))))
    (format t "extract-cost: ok~%")

    ;; ========================================================================
    ;; 7. Congruence closure when repair merges into an already-repaired leader
    ;; ========================================================================
    ;; 7a. Counterexample: Q (3 nodes) < P (2 nodes) < R (1 node); union X = Y
    (let* ((eg (make-sleg))
           (y (sleg-add-expr eg '(ky)))
           (x (sleg-add-expr eg '(kx)))
           (w (sleg-add-expr eg '(kw)))
           (fy (sleg-add-expr eg '(f (ky))))
           (h1w (sleg-add-expr eg '(h1 (kw))))
           (h2w (sleg-add-expr eg '(h2 (kw))))
           (fx (sleg-add-expr eg '(f (kx))))
           (gx (sleg-add-expr eg '(g (kx))))
           (gy (sleg-add-expr eg '(g (ky)))))
      (declare (ignore w))
      ;; Build Q = {(f Y), (h1 W), (h2 W)}, P = {(f X), (g X)}, R = {(g Y)}
      (sleg-union eg fy h1w)
      (sleg-union eg fy h2w)
      (sleg-union eg fx gx)
      (sleg-rebuild eg)
      (check "merge-repair-321-distinct-before" (not (sleg-equiv-p eg fy gy)))
      ;; Union X = Y (making Y the leader) and rebuild -> P merges into Q, Q must self-repair (g X)
      (sleg-union eg y x)
      (sleg-rebuild eg)
      (check "merge-repair-321-equiv" (sleg-equiv-p eg fy gy)))

    ;; 7b. Hash-order-independent counterexample: Q (3 nodes) and R (3 nodes) both < P (2 nodes)
    (let* ((eg (make-sleg))
           (y (sleg-add-expr eg '(ky)))
           (x (sleg-add-expr eg '(kx)))
           (fy (sleg-add-expr eg '(f (ky))))
           (h1w (sleg-add-expr eg '(h1 (kw))))
           (h2w (sleg-add-expr eg '(h2 (kw))))
           (gy (sleg-add-expr eg '(g (ky))))
           (k1w (sleg-add-expr eg '(k1 (kw))))
           (k2w (sleg-add-expr eg '(k2 (kw))))
           (fx (sleg-add-expr eg '(f (kx))))
           (gx (sleg-add-expr eg '(g (kx)))))
      (sleg-union eg fy h1w)
      (sleg-union eg fy h2w)
      (sleg-union eg gy k1w)
      (sleg-union eg gy k2w)
      (sleg-union eg fx gx)
      (sleg-rebuild eg)
      (check "merge-repair-332-distinct-before" (not (sleg-equiv-p eg fy gy)))
      (sleg-union eg y x)
      (sleg-rebuild eg)
      (check "merge-repair-332-equiv" (sleg-equiv-p eg fy gy))
      ;; Verify no leader class retains any non-leader child id in its node shapes
      (let ((stale nil))
        (maphash (lambda (cid cls)
                   (when (sleg-leader-p eg cid)
                     (maphash (lambda (sh ren)
                                (declare (ignore ren))
                                (dolist (arg (cdr sh))
                                  (when (and (eq (car arg) :app)
                                             (not (sleg-leader-p eg (second arg))))
                                    (push (list cid sh arg) stale))))
                              (sleg-class-nodes cls))))
                 (sleg-classes eg))
        (check "merge-repair-332-no-stale-children" (null stale) stale)))
    (format t "congruence-repair: ok~%")

    ;; ========================================================================
    ;; 8. Truncation caps, escaping RHS zero-pollution, call patterns, :slot subst
    ;; ========================================================================
    ;; 8a. Bounded canonicalization retains winning perms per child & records truncation count
    (let* ((eg (make-sleg :max-sym-enum 16 :max-group-enum 2))
           (abc (sleg-add-expr eg '(sum3 a b c)))
           (bac (sleg-add-expr eg '(sum3 b a c)))
           (bca (sleg-add-expr eg '(sum3 b c a))))
      (sleg-union eg abc bac)
      (sleg-union eg abc bca)
      (sleg-rebuild eg)
      (check "caps-zero-trunc-before"
             (and (= (getf (sleg-stats eg) :canon-truncations) 0)
                  (= (getf (sleg-stats eg) :ematch-truncations) 0))
             (sleg-stats eg))
      ;; Product of child symmetry orders = 6 * 6 = 36 > max-sym-enum (16):
      ;; both children must retain their winning permutations to match canonical shape!
      (let* ((e1 (sleg-add-expr eg '(t4 a b (sum3 c b a) (sum3 c b a))))
             (e2 (sleg-add-expr eg '(t4 a b (sum3 a b c) (sum3 a b c))))
             (st1 (sleg-stats eg)))
        (check "caps-canon-winning-perm-retained" (sleg-equiv-p eg e1 e2) (list e1 e2))
        (check "caps-canon-trunc-recorded" (> (getf st1 :canon-truncations) 0) st1))
      ;; E-matching an S_3 class (order 6) with max-group-enum = 2 records truncation
      (let ((ms (sleg-ematch eg '(sum3 ?u ?v ?w)))
            (st2 (sleg-stats eg)))
        (check "caps-ematch-found-some" (> (length ms) 0) (length ms))
        (check "caps-ematch-trunc-recorded" (> (getf st2 :ematch-truncations) 0) st2)))

    ;; 8b. Rejected compound escaping RHS does not pollute e-graph (zero new leaders/nodes)
    (let* ((eg (make-sleg))
           (l1 (sleg-add-expr eg '(lam x (add x 1))))
           (l2 (sleg-add-expr eg '(lam x (f x))))
           (st-before (sleg-stats eg))
           (bogus-compound (make-sleg-rule 'bogus-compound
                                           '(lam $x ?body)
                                           '(pair (wrap ?body) (g $x)))))
      (declare (ignore l1 l2))
      (let ((ch1 (sleg-apply-rule eg bogus-compound))
            (st-mid (sleg-stats eg)))
        (check "escape-compound-apply-zero-changes" (= ch1 0) ch1)
        (check "escape-compound-apply-no-pollution"
               (and (= (getf st-mid :leaders) (getf st-before :leaders))
                    (= (getf st-mid :classes) (getf st-before :classes))
                    (= (getf st-mid :nodes) (getf st-before :nodes)))
               (list st-before st-mid)))
      (multiple-value-bind (sat iters st-after) (sleg-saturate eg (list bogus-compound) :max-iters 3)
        (declare (ignore iters))
        (check "escape-compound-sat-done" sat)
        (check "escape-compound-sat-no-pollution"
               (and (= (getf st-after :leaders) (getf st-before :leaders))
                    (= (getf st-after :classes) (getf st-before :classes))
                    (= (getf st-after :nodes) (getf st-before :nodes)))
               (list st-before st-after))))

    ;; 8c. Pattern compilation of (?f ?x) and ($f ?x) heads as curried APP
    (let* ((eg (make-sleg))
           (eta-good (sleg-add-expr eg '(lam x (app f x))))
           (f-var (sleg-add-expr eg 'f))
           (hof (sleg-add-expr eg '(lam f (f 42))))
           (eta-rule (make-sleg-rule 'eta-call '(lam $x (?f $x)) '?f
                                     :when (lambda (g m) (not (sleg-slot-free-in-p g m '$x '?f)))))
           (call-matches (sleg-ematch eg '(lam $f ($f ?arg)))))
      (declare (ignore hof))
      (sleg-saturate eg (list eta-rule) :max-iters 5)
      (check "pat-pvar-head-eta" (sleg-equiv-p eg eta-good f-var))
      (check "pat-pslot-head-match" (= (length call-matches) 1) (length call-matches))
      (when (= (length call-matches) 1)
        (let ((arg-app (cdr (assoc '?arg (sleg-match-subst (first call-matches)) :test #'eq))))
          (check "pat-pslot-head-arg"
                 (sleg-equiv-p eg arg-app (sleg-add-expr eg 42))
                 arg-app))))

    ;; 8d. Direct (:slot s) argument substitution in sleg-subst
    (let* ((eg (make-sleg))
           (x-app (sleg-add-expr eg 'x))
           (y-app (sleg-add-expr eg 'y))
           (c42 (sleg-add-expr eg 42))
           (sx (first (sleg-app-slots eg x-app)))
           (sy (first (sleg-app-slots eg y-app)))
           (node-x (sleg-add-node eg (list 'slotop (list :slot sx)
                                           (sleg-app->arg (sleg-add-expr eg '(f x))))))
           (node-y (sleg-add-node eg (list 'slotop (list :slot sy)
                                           (sleg-app->arg (sleg-add-expr eg '(f y))))))
           (sub-var (sleg-subst eg node-x sx y-app)))
      (check "subst-direct-slot-var" (sleg-equiv-p eg sub-var node-y) (list sub-var node-y))
      (let ((res (let ((*sleg-error-tag* 'sleg-err))
                   (catch 'sleg-err (sleg-subst eg node-x sx c42)))))
        (check "subst-direct-slot-nonvar-errors"
               (and (consp res) (eq (car res) :sleg-error))
               res)))
    (format t "caps-and-patterns: ok~%")

    ;; ========================================================================
    ;; 9. Cross-package extraction, deterministic tie-breaking, cyclic classes
    ;; ========================================================================
    ;; 9a. Cross-package binder capture avoidance in sleg-extract
    (let* ((pkg (find-package :sleg-test-pkg))
           (px (intern "X" pkg))
           (pa (intern "A" pkg))
           (pb (intern "B" pkg))
           (padd (intern "ADD" pkg))
           (eg (make-sleg))
           (term (sleg-add-expr eg (list (list 'lam pa (list 'lam pb (list padd pa pb))) px)))
           (beta (make-sleg-rule 'beta '(app (lam $x ?body) ?e) '(:subst ?body $x ?e))))
      (sleg-saturate eg (list beta) :max-iters 5)
      ;; Extract while *package* is :sleg-test-pkg
      (let ((*package* pkg))
        (multiple-value-bind (ext cost) (sleg-extract eg term)
          (declare (ignore cost))
          (check "cross-pkg-no-capture-name"
                 (and (consp ext) (sleg-sym-named-p (car ext) "LAM")
                      (symbolp (second ext))
                      (not (string= (symbol-name (second ext)) "X"))
                      (eq (symbol-package (second ext)) pkg)
                      (equal (third ext) (list padd px (second ext))))
                 ext)
          (check "cross-pkg-roundtrip"
                 (sleg-equiv-p eg term (sleg-add-expr eg ext))
                 ext)))
      ;; Extract while *package* is :core: still must not pick core::x (collides by symbol-name)
      (multiple-value-bind (ext2 cost2) (sleg-extract eg term)
        (declare (ignore cost2))
        (check "cross-pkg-core-no-capture-name"
               (and (consp ext2) (sleg-sym-named-p (car ext2) "LAM")
                    (not (string= (symbol-name (second ext2)) "X"))
                    (equal (third ext2) (list padd px (second ext2))))
               ext2)))

    ;; 9b. Deterministic equal-cost tie-breaking regardless of insertion order
    (let* ((eg1 (make-sleg))
           (a1 (sleg-add-expr eg1 '(op1 x)))
           (b1 (sleg-add-expr eg1 '(op2 x)))
           (eg2 (make-sleg))
           (b2 (sleg-add-expr eg2 '(op2 x)))
           (a2 (sleg-add-expr eg2 '(op1 x))))
      (sleg-union eg1 a1 b1)
      (sleg-rebuild eg1)
      (sleg-union eg2 b2 a2)
      (sleg-rebuild eg2)
      (multiple-value-bind (e1 c1) (sleg-extract eg1 a1)
        (multiple-value-bind (e2 c2) (sleg-extract eg2 b2)
          (check "tiebreak-deterministic"
                 (and (equal e1 '(op1 x)) (equal e2 '(op1 x)) (= c1 2) (= c2 2))
                 (list e1 c1 e2 c2)))))

    ;; 9c. Cyclic e-classes: finite base extracts cleanly; purely cyclic errors cleanly
    (let* ((eg (make-sleg))
           (x (sleg-add-expr eg 'x))
           (fx (sleg-add-expr eg '(f x))))
      (sleg-union eg x fx)
      (sleg-rebuild eg)
      (multiple-value-bind (ext cost) (sleg-extract eg fx)
        (check "cyclic-with-base-extracts" (and (eq ext 'x) (= cost 1)) (list ext cost))))

    (let* ((eg (make-sleg))
           (k (sleg-add-expr eg '(k)))
           (ck (sleg-add-expr eg '(cyc (k)))))
      (sleg-union eg k ck)
      (sleg-rebuild eg)
      ;; Remove base node (k) so the class becomes purely cyclic: (cyc cid) -> cid
      (let* ((cls (sleg-class-of eg k))
             (nodes (sleg-class-nodes cls)))
        (remhash '(k) nodes))
      (let ((res (let ((*sleg-error-tag* 'sleg-err))
                   (catch 'sleg-err (sleg-extract eg k)))))
        (check "purely-cyclic-extract-errors"
               (and (consp res) (eq (car res) :sleg-error))
               res)))

    (let* ((eg (make-sleg))
           (x (sleg-add-expr eg 'x))
           (y (sleg-add-expr eg 'y))
           (sx (first (sleg-app-slots eg x)))
           (px (sleg-add-expr eg '(p x)))
           (cpx (sleg-add-expr eg '(cyc2 (p x)))))
      (sleg-union eg px cpx)
      (sleg-rebuild eg)
      ;; Remove acyclic node (p (:app var ...)) leaving only (cyc2 self)
      (let* ((cls (sleg-class-of eg px))
             (nodes (sleg-class-nodes cls))
             (drop nil))
        (maphash (lambda (sh ren)
                   (declare (ignore ren))
                   (when (eq (car sh) 'p) (push sh drop)))
                 nodes)
        (dolist (sh drop) (remhash sh nodes)))
      (let ((res (let ((*sleg-error-tag* 'sleg-err))
                   (catch 'sleg-err (sleg-subst eg px sx y)))))
        (check "purely-cyclic-subst-errors"
               (and (consp res) (eq (car res) :sleg-error))
               res)))
    (format t "extract-edge: ok~%")

    (format t "core_sleg failures: ~D~%" failures)
    (when (> failures 0)
      (error "core_sleg failed with ~D failures" failures))))

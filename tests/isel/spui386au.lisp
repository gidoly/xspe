;;;; spui386au.lisp - SPU -> IA-32 generalized 128 -> 4x32 split, aliasing guards, and autopair tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun assert-true (cond fmt &rest args)
    (unless cond
      (error "spui386au assertion failed: ~A" (apply #'format nil fmt args))))

  ;; 1. Verify guest-wide-spec for SPU -> i386 selects 4x32 packed sequential mode.
  (multiple-value-bind (l n stride reg-limb seq) (guest-wide-spec 'isa.spu::spu (isel-host :i386))
    (assert-true (and (= l 32) (= n 4) (= stride 128) (functionp reg-limb) seq)
                 "unexpected guest-wide-spec for SPU -> i386: ~S"
                 (list l n stride reg-limb seq)))

  ;; 2. Direct 128 -> 4x32 split + SAT proof across vector/lane/mem/rotate forms.
  (let* ((reg-fn (wide-packed-reg-limb 4))
         (slots '((npc . 32) (pc . 32) (fpscr . 32)))
         (fields '((rt . 7) (ra . 7) (rb . 7)))
         (cases
           `((vmap32 (vmap 32 (lambda (x y) (wrap 32 (+ x y))) (:reg ra) (:reg rb)) (ra rb))
             (vmap16-ceq (vmap 16 (lambda (x y) (if (= x y) #xFFFF 0)) (:reg ra) (:reg rb)) (ra rb))
             (vmap8-add (vmap 8 (lambda (x y) (wrap 8 (+ x y))) (:reg ra) (:reg rb)) (ra rb))
             (vmap64-sext (vmap 64 (lambda (x) (wrap 64 (sext 32 x))) (:reg ra)) (ra))
             (vsplat16 (vsplat 16 (wrap 16 (:reg ra))) (ra))
             (vsplat8 (vsplat 8 (wrap 8 (ash (:reg ra) -8))) (ra))
             (lane-le32-dyn (lane-le 32 (:reg ra) (wrap 2 (:reg rb))) (ra rb))
             (set-lane-le32-stat (set-lane-le 32 (:reg ra) 2 (wrap 32 (:reg rb))) (ra rb))
             (set-lane-le16-stat (set-lane-le 16 (:reg ra) 5 (wrap 16 (:reg rb))) (ra rb))
             (smem128-bswap (bswap 128 (x86-smem 128 (logand (+ (wrap 32 (ash (:reg ra) -96)) #x10) #x3FFF0) 18)) (ra))
             (rotl128-32 (rotl 128 (:reg ra) 32) (ra))
             (rotl128-16 (rotl 128 (:reg ra) 16) (ra)))))
    (dolist (c cases)
      (destructuring-bind (name expr regs) c
        (let* ((parts (wide-split expr :limb-width 32 :limbs 4 :reg-stride 128 :reg-limb reg-fn))
               (r (and parts
                       (wide-prove-split expr parts :limb-width 32 :reg-fields regs :reg-stride 128
                                         :reg-limb reg-fn :fields fields :slots slots))))
          (assert-true (and parts (= (length parts) 4) r (eq (car r) :proved))
                       "wide-split/prove failed for ~A: parts=~S proof=~S" name parts r)))))

  ;; 3. Unit check for wide-sequential-guards (alias guard synthesis vs self-alias refusal).
  (multiple-value-bind (ok guards)
      (wide-sequential-guards 'rt '(0 0 0 (logior (:reg (* 4 ra)) (:reg (+ (* 4 ra) 1)) (:reg (+ (* 4 ra) 3))))
                              :reg-stride 128)
    (assert-true (and ok (equal guards '((/= rt ra))))
                 "expected ((/= rt ra)), got ok=~S guards=~S" ok guards))
  (multiple-value-bind (ok self-guards)
      (wide-sequential-guards 'rt '(0 0 0 (:reg (* 4 rt))) :reg-stride 128)
    (assert-true (and (not ok) (null self-guards))
                 "expected self-alias rejection, got ok=~S guards=~S" ok self-guards))

  ;; 4. Run full SPU -> i386 autopair via frontwide + split (no pair file) and verify aliasing guards & coverage.
  (let ((host (isel-host :i386)))
    (multiple-value-bind (plans refusals) (guest-plans 'isa.spu::spu host)
      (print-auto-pair "spu -> i386 (autopair)" 'isa.spu::spu plans refusals)
      (assert-true (>= (length plans) 80)
                   "expected at least 80 covered SPU ops on i386, got ~D" (length plans))
      (flet ((find-op (op)
               (find op plans :key (lambda (e) (symbol-name (first e))) :test #'string=)))
        (dolist (op '("A" "AI" "SF" "AND" "OR" "XOR" "CEQ" "CEQH" "CEQI" "ORX"
                      "LQD" "LQX" "STQD" "BRZ" "BRHZ" "IL" "ILA" "ADDX" "MPY" "FMA"))
          (assert-true (find-op op) "expected SPU op ~A in autopair plans" op))

        ;; Sequential aliasing guard check per op:
        ;; orx MUST carry (/= rt ra), MUST prove with it, and MUST fail SAT proof if stripped.
        (let* ((orx (find-op "ORX"))
               (v (second orx))
               (g (second v))
               (w (third v)))
          (assert-true (every (lambda (x) (eq (caar x) :gpr-then)) w)
                       "orx writes should all be :gpr-then: ~S" w)
          (assert-true (some (lambda (x) (and (consp x) (eq (car x) '/=))) g)
                       "orx should require an aliasing guard, got guards=~S" g)
          (let ((ok-proof (prove-guest-wide-variant 'isa.spu::spu host (first orx) v 32 4 128))
                (unguarded (list (first v)
                                 (remove-if (lambda (x) (and (consp x) (eq (car x) '/=))) g)
                                 w (fourth v))))
            (assert-true (eq (car ok-proof) :proved)
                         "guarded orx proof failed: ~S" ok-proof)
            (let ((bad-proof (prove-guest-wide-variant 'isa.spu::spu host (first orx) unguarded 32 4 128)))
              (assert-true (not (eq (car bad-proof) :proved))
                           "unguarded orx unexpectedly proved (aliasing model missing!): ~S" bad-proof))))

        ;; Ops whose word k only reads words >= k (a, ai, addx, lqd) must prove WITHOUT (/= rt ...).
        (dolist (op '("A" "AI" "ADDX" "LQD"))
          (let* ((entry (find-op op))
                 (v (second entry))
                 (g (second v)))
            (assert-true (not (some (lambda (x) (and (consp x) (eq (car x) '/=))) g))
                         "~A should not need an aliasing guard, got ~S" op g)
            (let ((r (prove-guest-wide-variant 'isa.spu::spu host (first entry) v 32 4 128)))
              (assert-true (eq (car r) :proved)
                           "~A unconditional sequential proof failed: ~S" op r))))))))

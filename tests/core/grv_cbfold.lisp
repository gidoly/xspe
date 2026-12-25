;;;; grv_cbfold.lisp - deterministic regression & perf test for priced RVSDG constant-bank word folding (Refs #4231).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded with ONLY XSPE_CORE + XSPE_CORE_GRV (100% architecture-neutral):
;;;;   1. Zero-overhead no-op guarantee when *GRV-CBFOLD-N* = 0.
;;;;   2. Value eligibility filter: {0, 1.0f (#x3F800000), 1..255} accepted; all others rejected.
;;;;   3. Priced strategy acceptance & refusal:
;;;;        - Fragment stage on ALU-bound GPU -> accepted (net benefit > 0).
;;;;        - Fragment stage on fast CPU-bound discrete GPU -> refused (+GRV-CBFOLD-REFUSE-CPU-BOUND+).
;;;;        - Vertex / non-fragment stage -> refused (+GRV-CBFOLD-REFUSE-STAGE+).
;;;;        - Too few draws to amortize compile cost -> refused (+GRV-CBFOLD-REFUSE-UNPROFITABLE+).
;;;;   4. Stability counter (4 consecutive submits, same-submit dedup, hash reset) and 3-stage
;;;;      variant lifecycle (loads -> 2 by-value variants -> agreement-only variant -> none cap),
;;;;      plus GPU-owned/unreadable word guard (never folded, fails hold check without readback).
;;;;   5. End-to-end RVSDG constant-bank folding inside GRV-P-OPTIMIZE: dead gamma branch
;;;;      elimination, float identity folding (fmul by 1.0f, fadd by 0.0f), live node reduction,
;;;;      and RVSDG invariant preservation.

(in-package :core)

(defparameter *gcbf-checks* 0)

(defun gcbf-assert (cond msg)
  (unless cond (error "core_grv_cbfold FAIL: ~A" msg))
  (setq *gcbf-checks* (+ *gcbf-checks* 1)))

;;; Helper: build a fragment-like RVSDG reading 4 static words from cbank 1:
;;;   w0 = specular enable flag (0 or 1) -> gates a gamma branch with 6 ALU ops
;;;   w1 = albedo scale (1.0f or 0.5f)   -> multiplies input 0
;;;   w2 = light count (0..4)            -> scales specular term
;;;   w3 = dynamic tint (0x3F000000)     -> added to result (non-eligible value, stays a load)
(defun gcbf-build-fragment-graph ()
  (grv-reset)
  (let* ((in0 (grv "input" :imm 0))
         (in1 (grv "input" :imm 1))
         (st0 (grv "state0"))
         (w0 (grv "cbank" (grv "const" :imm 0) :imm 1))
         (w1 (grv "cbank" (grv "const" :imm 1) :imm 1))
         (w2 (grv "cbank" (grv "const" :imm 2) :imm 1))
         (w3 (grv "cbank" (grv "const" :imm 3) :imm 1))
         (base (grv "fmul" in0 w1))
         (cond-spec (grv "ne" w0 (grv "const" :imm 0)))
         (rt (grv-region-open))
         (t0 (grv "fmul" in1 in1))
         (t1 (grv "fmul" t0 (grv "u2f" w2)))
         (t2 (grv "fadd" base t1))
         (_ (progn (grv-stage 0 t2) (grv-region-close rt 1)))
         (re (grv-region-open))
         (_2 (progn (grv-stage 0 base) (grv-region-close re 1)))
         (g (grv-gamma cond-spec rt re))
         (lit (grv-out g 0 +grv-u32+))
         (tinted (grv "fadd" lit w3))
         (out-st (grv "output" st0 tinted :imm 0)))
    (declare (ignore _ _2))
    (grv-root out-st)))

(defun gcbf-count-live-cbanks ()
  (let ((n 0) (k-cb (grv-kind "cbank")))
    (dotimes (x *grv-n* n)
      (when (and (grv-live-p x) (= (aref *grv-kind* x) k-cb))
        (setq n (+ n 1))))))

;;; 1. Value eligibility filter

(defun test-value-filter ()
  (gcbf-assert (= (grv-cbfold-value-p 0) 1) "0 is eligible")
  (gcbf-assert (= (grv-cbfold-value-p 1) 1) "1 is eligible")
  (gcbf-assert (= (grv-cbfold-value-p 255) 1) "255 is eligible")
  (gcbf-assert (= (grv-cbfold-value-p +grv-cbfold-f32-one+) 1) "1.0f (#x3F800000) is eligible")
  (gcbf-assert (= (grv-cbfold-value-p 256) 0) "256 rejected")
  (gcbf-assert (= (grv-cbfold-value-p #x3F000000) 0) "0.5f rejected")
  (gcbf-assert (= (grv-cbfold-value-p #x40000000) 0) "2.0f rejected")
  (gcbf-assert (= (grv-cbfold-value-p #xFFFFFFFF) 0) "0xFFFFFFFF rejected"))

;;; 2. Priced strategy acceptance & refusal

(defun test-priced-strategy ()
  ;; Fragment-ALU-bound / integrated GPU: 250 ns/word saved vs 53 ns/word check, 200 us compile over 1000 draws
  (let ((igpu (make-grv-cbfold-cost :stage-fragment-p 1 :discrete-cpu-bound-p 0
                                    :gpu-alu-ns-per-word 250 :cpu-check-ns-per-word 53
                                    :compile-cost-ns 200000 :expected-draws 1000)))
    (gcbf-assert (= (grv-cbfold-decide igpu 3) +grv-cbfold-accept+)
                 "ALU-bound fragment stage accepted")
    (gcbf-assert (> (grv-cbfold-net-benefit-ns igpu 3) 0)
                 "ALU-bound net benefit > 0")
    (gcbf-assert (= (grv-cbfold-decide igpu 0) +grv-cbfold-refuse-empty+)
                 "0 foldable words refused"))
  ;; Fast CPU-bound discrete GPU: explicitly refused
  (let ((dgpu (make-grv-cbfold-cost :stage-fragment-p 1 :discrete-cpu-bound-p 1
                                    :gpu-alu-ns-per-word 250 :cpu-check-ns-per-word 53
                                    :compile-cost-ns 200000 :expected-draws 1000)))
    (gcbf-assert (= (grv-cbfold-decide dgpu 3) +grv-cbfold-refuse-cpu-bound+)
                 "CPU-bound discrete GPU refused"))
  ;; Vertex stage: explicitly refused
  (let ((vs (make-grv-cbfold-cost :stage-fragment-p 0 :discrete-cpu-bound-p 0
                                  :gpu-alu-ns-per-word 250 :cpu-check-ns-per-word 53
                                  :compile-cost-ns 200000 :expected-draws 1000)))
    (gcbf-assert (= (grv-cbfold-decide vs 3) +grv-cbfold-refuse-stage+)
                 "non-fragment stage refused"))
  ;; Too few draws to amortize compile cost -> refused
  (let ((short-lived (make-grv-cbfold-cost :stage-fragment-p 1 :discrete-cpu-bound-p 0
                                           :gpu-alu-ns-per-word 100 :cpu-check-ns-per-word 53
                                           :compile-cost-ns 200000 :expected-draws 100)))
    (gcbf-assert (= (grv-cbfold-decide short-lived 3) +grv-cbfold-refuse-unprofitable+)
                 "unprofitable short-lived variant refused")
    (gcbf-assert (<= (grv-cbfold-net-benefit-ns short-lived 3) 0)
                 "unprofitable net benefit <= 0")))

;;; 3. Stability tracker & 3-stage variant lifecycle + GPU-owned guard

(defun test-lifecycle-and-guards ()
  ;; Mode transitions
  (gcbf-assert (= (grv-cbfold-mode 0) +grv-cbfold-mode-values+) "made 0 -> values")
  (gcbf-assert (= (grv-cbfold-mode 1) +grv-cbfold-mode-values+) "made 1 -> values")
  (gcbf-assert (= (grv-cbfold-mode 2) +grv-cbfold-mode-agree+) "made 2 -> agree")
  (gcbf-assert (= (grv-cbfold-mode 3) +grv-cbfold-mode-none+) "made 3 -> none")
  ;; Stability counter
  (let ((st (make-grv-cbfold-stable)))
    (gcbf-assert (= (grv-cbfold-stable-note st 10 #x1111) +grv-cbfold-stable-wait+) "submit 1 -> wait")
    (gcbf-assert (= (grv-cbfold-stable-note st 10 #x1111) +grv-cbfold-stable-wait+) "dup submit -> wait")
    (gcbf-assert (= (grvcfs-same st) 1) "dup submit did not double-count")
    (gcbf-assert (= (grv-cbfold-stable-note st 11 #x1111) +grv-cbfold-stable-wait+) "submit 2 -> wait")
    (gcbf-assert (= (grv-cbfold-stable-note st 12 #x1111) +grv-cbfold-stable-wait+) "submit 3 -> wait")
    (gcbf-assert (= (grv-cbfold-stable-note st 13 #x1111) +grv-cbfold-stable-now+) "submit 4 -> now")
    ;; Changing hash resets count to 1
    (gcbf-assert (= (grv-cbfold-stable-note st 14 #x2222) +grv-cbfold-stable-wait+) "hash change -> wait")
    (gcbf-assert (= (grvcfs-same st) 1) "hash change reset same to 1")
    ;; 0 hash resets to none
    (gcbf-assert (= (grv-cbfold-stable-note st 15 0) +grv-cbfold-stable-none+) "0 hash -> none"))
  ;; Variant building: baseline, values A, values B, agree C, plus GPU-owned guard
  (let ((banks (make-array 4 :element-type 'u16 :initial-element 1))
        (words (make-array 4 :element-type 'u32 :initial-element 0))
        (vals-a (make-array 4 :element-type 'u32 :initial-element 0))
        (vals-b (make-array 4 :element-type 'u32 :initial-element 0))
        (ok-all (make-array 4 :element-type 'u8 :initial-element 1))
        (ok-gpu (make-array 4 :element-type 'u8 :initial-element 1))
        (v-base (make-grv-cbfold-variant))
        (v-a (make-grv-cbfold-variant))
        (v-b (make-grv-cbfold-variant))
        (v-agree (make-grv-cbfold-variant))
        (v-gpu (make-grv-cbfold-variant)))
    (setf (aref words 0) 0 (aref words 1) 1 (aref words 2) 2 (aref words 3) 3)
    ;; Material A: w0=0, w1=1.0f, w2=2, w3=0.5f (ineligible)
    (setf (aref vals-a 0) 0 (aref vals-a 1) +grv-cbfold-f32-one+ (aref vals-a 2) 2 (aref vals-a 3) #x3F000000)
    ;; Material B: w0=1 (differs!), w1=1.0f (agrees!), w2=2 (agrees!), w3=0.5f (ineligible)
    (setf (aref vals-b 0) 1 (aref vals-b 1) +grv-cbfold-f32-one+ (aref vals-b 2) 2 (aref vals-b 3) #x3F000000)
    ;; GPU-owned word 1: ok=0
    (setf (aref ok-gpu 1) 0)

    (gcbf-assert (= (grv-cbfold-build-variant v-base +grv-cbfold-mode-loads+ banks words 4 vals-a ok-all v-base v-base) 0)
                 "loads mode folds 0 words")
    (gcbf-assert (= (grv-cbfold-build-variant v-a +grv-cbfold-mode-values+ banks words 4 vals-a ok-all v-base v-base) 3)
                 "values A folds 3 eligible words (skips 0.5f)")
    (gcbf-assert (= (grv-cbfold-build-variant v-b +grv-cbfold-mode-values+ banks words 4 vals-b ok-all v-base v-base) 3)
                 "values B folds 3 eligible words")
    (gcbf-assert (/= (grvcfv-hash v-a) (grvcfv-hash v-b))
                 "distinct folded values produce distinct hashes")
    ;; Agreement variant folds ONLY w1 and w2 (w0 differed: 0 vs 1)
    (gcbf-assert (= (grv-cbfold-build-variant v-agree +grv-cbfold-mode-agree+ banks words 4 vals-b ok-all v-a v-b) 2)
                 "agree mode folds only the 2 agreed words")
    (gcbf-assert (= (aref (grvcfv-kind v-agree) 0) +grv-cbfold-k-load+) "disagreed w0 stays a load")
    (gcbf-assert (= (aref (grvcfv-kind v-agree) 1) +grv-cbfold-k-fold+) "agreed w1 folded")
    (gcbf-assert (= (aref (grvcfv-kind v-agree) 2) +grv-cbfold-k-fold+) "agreed w2 folded")
    ;; GPU-owned word 1 must NOT be folded
    (gcbf-assert (= (grv-cbfold-build-variant v-gpu +grv-cbfold-mode-values+ banks words 4 vals-a ok-gpu v-base v-base) 2)
                 "GPU-owned word skipped during fold")
    (gcbf-assert (= (aref (grvcfv-kind v-gpu) 1) +grv-cbfold-k-load+) "GPU-owned w1 stays a load")

    ;; Flat hold-check: bank 1 matches vals-a -> v-a holds, v-b does not, v-agree holds
    (let ((flat (make-array 32 :element-type 'u32 :initial-element 0)))
      (setf (aref flat 8) 0 (aref flat 9) +grv-cbfold-f32-one+ (aref flat 10) 2 (aref flat 11) #x3F000000)
      ;; bank 1 ok bit = (ash 1 1) = 2, stride = 8
      (gcbf-assert (= (grv-cbfold-holds-flat-p v-a flat 8 4 2) 1) "v-a holds on matching bank 1")
      (gcbf-assert (= (grv-cbfold-holds-flat-p v-b flat 8 4 2) 0) "v-b rejected when w0 differs")
      (gcbf-assert (= (grv-cbfold-holds-flat-p v-agree flat 8 4 2) 1) "v-agree holds on bank 1")
      ;; Mark bank 1 as GPU-owned (mask = 0) -> v-a MUST NOT hold (no forced readback)
      (gcbf-assert (= (grv-cbfold-holds-flat-p v-a flat 8 4 0) 0) "v-a fails hold check when bank is GPU-owned")
      (gcbf-assert (= (grv-cbfold-holds-flat-p v-base flat 8 4 0) 1) "baseline loads variant always holds"))))

;;; 4. End-to-end RVSDG folding + live node reduction (perf regression proof)

(defun test-rvsdg-folding ()
  (grv-cbfold-clear)
  ;; Baseline: *grv-cbfold-n* = 0 -> zero folds, all 4 cbank loads remain
  (gcbf-build-fragment-graph)
  (let ((banks (make-array 16 :element-type 'u16 :initial-element 0))
        (words (make-array 16 :element-type 'u32 :initial-element 0))
        (scanned 0)
        (live-before 0)
        (cb-before 0)
        (live-after 0)
        (cb-after 0))
    (setq live-before (grv-p-optimize)
          cb-before (gcbf-count-live-cbanks))
    (gcbf-assert (= *grv-cbfold-hits* 0) "baseline has 0 cbank fold hits")
    (gcbf-assert (= cb-before 4) "baseline retains all 4 cbank loads")
    (setq scanned (grv-cbfold-scan-graph banks words 16))
    (gcbf-assert (= scanned 4) "graph scanner found all 4 static cbank loads")
    (gcbf-assert (and (= (aref banks 0) 1) (= (aref words 0) 0)
                      (= (aref banks 3) 1) (= (aref words 3) 3))
                 "graph scanner sorted (bank, word) coordinates")

    ;; Build variant A (w0=0 disables specular branch, w1=1.0f, w2=2, w3=0.5f kept as load)
    (let ((vals (make-array 4 :element-type 'u32 :initial-element 0))
          (ok (make-array 4 :element-type 'u8 :initial-element 1))
          (v (make-grv-cbfold-variant))
          (empty (make-grv-cbfold-variant)))
      (setf (aref vals 0) 0 (aref vals 1) +grv-cbfold-f32-one+ (aref vals 2) 2 (aref vals 3) #x3F000000)
      (grv-cbfold-build-variant v +grv-cbfold-mode-values+ banks words 4 vals ok empty empty)
      ;; Re-build graph, activate variant, optimize
      (gcbf-build-fragment-graph)
      (gcbf-assert (= (grv-cbfold-activate v) 3) "activated 3 folded words")
      (setq live-after (grv-p-optimize)
            cb-after (gcbf-count-live-cbanks))
      (gcbf-assert (>= *grv-cbfold-hits* 2) "at least 2 live cbank nodes folded (w2 dead after branch fold)")
      (gcbf-assert (= cb-after 1) "only non-eligible w3 cbank load remains")
      (gcbf-assert (< live-after live-before)
                   "folded fragment RVSDG has strictly fewer live nodes than baseline")
      (gcbf-assert (grv-verify-invariants) "RVSDG invariants valid after cbank folding")
      (let ((hits *grv-cbfold-hits*))
        (grv-cbfold-clear)
        (format t "core_grv_cbfold: ~D checks passed (live nodes ~D -> ~D, cbanks ~D -> ~D, hits=~D)~%"
                *gcbf-checks* live-before live-after cb-before cb-after hits)))))

(test-value-filter)
(test-priced-strategy)
(test-lifecycle-and-guards)
(test-rvsdg-folding)

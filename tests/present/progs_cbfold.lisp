;;;; progs_cbfold.lisp - end-to-end presenter + progs runtime wiring test for grvcbfold (Refs #4231).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies the shared core:gfx/progscbfold.lisp + progs.lisp + vkgfx.lisp wiring:
;;;;   1. Baseline fragment program compiles with 4 static cbank loads and registers in *PROGS-CBFOLD*.
;;;;   2. Non-fragment stages and CPU-bound discrete GPU profiles are refused by GRV-CBFOLD-DECIDE.
;;;;   3. After 4 stable submits (PROGS-ADVANCE-SUBMIT) with eligible {0, 1.0f, 1..255} words,
;;;;      specialized variant A compiles via PROGS-CBFOLD-BEGIN-COMPILE -> GRV-P-OPTIMIZE
;;;;      (strict live RVSDG node & cbank load reduction) and hits on matching draws.
;;;;   4. Mismatched words fall back cleanly to baseline and drive the 3-stage variant lifecycle
;;;;      (by-value A -> by-value B -> agreement-only C -> variant cap).
;;;;   5. GPU-owned words (bank-ok-mask bit = 0) fail hold checks and skip folding cleanly
;;;;      without forcing any GPU-to-CPU readback.
;;;;   6. Code invalidation (PROGS-INVALIDATE-CODE) and cache resets (PROGS-RESET / PRESENT-VKGFX-RESET)
;;;;      invalidate and clear tracked fold state.

(in-package :present)

(defparameter *pcbf-checks* 0)

(defun pcbf-assert (cond msg)
  (unless cond (error "present_progs_cbfold FAIL: ~A" msg))
  (setq *pcbf-checks* (+ *pcbf-checks* 1)))

(defun pcbf-build-frag-graph ()
  "Build a fragment RVSDG reading 4 static words from cbank 1 (w0=flag, w1=scale, w2=count, w3=tint)."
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

(defun pcbf-count-cbanks ()
  (let ((n 0) (k-cb (grv-kind "cbank")))
    (dotimes (x *grv-n* n)
      (when (and (grv-live-p x) (= (aref *grv-kind* x) k-cb))
        (setq n (+ n 1))))))

(defun pcbf-set-bank1 (flat w0 w1 w2 w3)
  (setf (aref flat 8) w0
        (aref flat 9) w1
        (aref flat 10) w2
        (aref flat 11) w3)
  nil)

(defun pcbf-main ()
  (progs-reset)
  (present-vkgfx-reset *vkgfx* 0)
  (setf *progs-cbfold-enabled* 1)
  (setf (grvcfc-stage-fragment-p *progs-cbfold-cost*) 1
        (grvcfc-discrete-cpu-bound-p *progs-cbfold-cost*) 0
        (grvcfc-gpu-alu-ns-per-word *progs-cbfold-cost*) 250
        (grvcfc-cpu-check-ns-per-word *progs-cbfold-cost*) 53
        (grvcfc-compile-cost-ns *progs-cbfold-cost*) 200000
        (grvcfc-expected-draws *progs-cbfold-cost*) 1000)

  (let* ((vs-stage (gfx-code shade-stage vertex))
         (fs-stage (gfx-code shade-stage fragment))
         (addr #x80001000)
         (key #x12345678)
         (flat (make-array 32 :element-type 'u32 :initial-element 0))
         (live-base 0)
         (cb-base 0)
         (live-a 0)
         (cb-a 0)
         (base-slot 0)
         (vslot-a 0)
         (vslot-b 0)
         (vslot-c 0))
    ;; 1. Baseline fragment compile with cbank loads
    (grv-cbfold-clear)
    (pcbf-build-frag-graph)
    (setq live-base (grv-p-optimize)
          cb-base (pcbf-count-cbanks))
    (pcbf-assert (= cb-base 4) "baseline fragment keeps all 4 cbank loads")
    (pcbf-assert (= *grv-cbfold-hits* 0) "baseline compile has 0 fold hits")
    (setq base-slot (progs-store addr 0 fs-stage key #xAA01 addr 64 #x1001 2 0))
    (pcbf-assert (= (progs-cbfold-record-baseline addr 0 vs-stage key base-slot) 0)
                 "vertex stage refused at baseline registration")
    (pcbf-assert (= (pcf-last-decision *progs-cbfold*) +grv-cbfold-refuse-stage+)
                 "vertex stage records refuse-stage decision")
    (pcbf-assert (= (progs-cbfold-record-baseline addr 0 fs-stage key base-slot) 4)
                 "fragment baseline scans and tracks 4 static cbank loads")
    (pcbf-assert (= (pcf-tracked *progs-cbfold*) 1) "1 fragment program tracked")

    ;; 2. Stage refusal & CPU-bound discrete GPU refusal via GRV-CBFOLD-DECIDE
    (pcbf-set-bank1 flat 0 +grv-cbfold-f32-one+ 2 #x3F000000)
    (pcbf-assert (= (progs-cbfold-select addr 0 vs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "vertex stage select falls back to baseline")
    (pcbf-assert (= (pcf-last-decision *progs-cbfold*) +grv-cbfold-refuse-stage+)
                 "vertex stage select decision is refuse-stage")
    (setf (grvcfc-discrete-cpu-bound-p *progs-cbfold-cost*) 1)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "CPU-bound discrete GPU falls back to baseline")
    (pcbf-assert (= (pcf-last-decision *progs-cbfold*) +grv-cbfold-refuse-cpu-bound+)
                 "CPU-bound discrete GPU decision is refuse-cpu-bound")
    (setf (grvcfc-discrete-cpu-bound-p *progs-cbfold-cost*) 0)

    ;; 3. 4-submit stability -> compile specialized variant A & hit on matching draws
    ;; Submit 1 (plus duplicate draw on same submit)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "submit 1 -> wait on baseline")
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "dup draw same submit -> still wait")
    ;; Submit 2
    (progs-advance-submit)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "submit 2 -> wait on baseline")
    ;; Submit 3
    (progs-advance-submit)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "submit 3 -> wait on baseline")
    ;; Submit 4 -> triggers specialized compile!
    (progs-advance-submit)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-compile+)
                 "submit 4 -> triggers specialized variant A compile")
    (let ((act-n (progs-cbfold-begin-compile)))
      (pcbf-assert (= act-n 3) "variant A activates 3 eligible folded words")
      (pcbf-build-frag-graph)
      (setq live-a (grv-p-optimize)
            cb-a (pcbf-count-cbanks))
      (pcbf-assert (< live-a live-base) "variant A has strictly fewer live RVSDG nodes")
      (pcbf-assert (= cb-a 1) "variant A retains only ineligible w3 cbank load")
      (pcbf-assert (>= *grv-cbfold-hits* 2) "variant A folded live cbank nodes")
      (pcbf-assert (grv-verify-invariants) "RVSDG invariants valid after variant A fold")
      (progs-cbfold-end-compile)
      (pcbf-assert (= *grv-cbfold-n* 0) "end-compile clears *grv-cbfold-n*")
      (setq vslot-a (progs-store addr 0 fs-stage (progs-cbfold-selected-key) #xAA01 addr 64 #x2001 2 0))
      (pcbf-assert (= (progs-cbfold-commit-variant vslot-a) 1) "commit variant A succeeds"))
    (pcbf-assert (= (pcf-variants-made *progs-cbfold*) 1) "1 specialized variant made")

    ;; Matching draw hits variant A!
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-hit+)
                 "matching Material A draw hits specialized variant A")
    (pcbf-assert (= (progs-cbfold-selected-slot) vslot-a) "selected slot is variant A")
    (pcbf-assert (= (progs-handle (progs-cbfold-selected-slot)) #x2001) "variant A handle matches")

    ;; 4. GPU-owned bank (bank-ok-mask = 0) falls back cleanly without GPU->CPU readback!
    (let ((skips-before (pcf-gpu-owned-skips *progs-cbfold*)))
      (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 0) +progs-cbfold-act-base+)
                   "GPU-owned bank falls back to baseline without readback")
      (pcbf-assert (> (pcf-gpu-owned-skips *progs-cbfold*) skips-before)
                   "GPU-owned skip counter incremented"))

    ;; 5. Mismatched word (Material B: w0=1) falls back cleanly -> 4 submits -> variant B
    (pcbf-set-bank1 flat 1 +grv-cbfold-f32-one+ 2 #x3F000000)
    (dotimes (s 3)
      (progs-advance-submit)
      (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                   "Material B waits for 4-submit stability"))
    (progs-advance-submit)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-compile+)
                 "Material B triggers variant B compile on submit 4")
    (pcbf-assert (= (progs-cbfold-begin-compile) 3) "variant B activates 3 words")
    (pcbf-build-frag-graph)
    (grv-p-optimize)
    (progs-cbfold-end-compile)
    (setq vslot-b (progs-store addr 0 fs-stage (progs-cbfold-selected-key) #xAA01 addr 64 #x2002 2 0))
    (pcbf-assert (= (progs-cbfold-commit-variant vslot-b) 1) "commit variant B succeeds")
    ;; Both A and B hit their respective variants
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-hit+)
                 "Material B hits variant B")
    (pcbf-assert (= (progs-cbfold-selected-slot) vslot-b) "selected slot is variant B")
    (pcbf-set-bank1 flat 0 +grv-cbfold-f32-one+ 2 #x3F000000)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-hit+)
                 "Material A still hits variant A")
    (pcbf-assert (= (progs-cbfold-selected-slot) vslot-a) "selected slot is variant A")

    ;; 6. Material C (w0=2, agrees on w1=1.0f, w2=2) -> agreement-only variant C (only 2 words folded)
    (pcbf-set-bank1 flat 2 +grv-cbfold-f32-one+ 2 #x3F000000)
    (dotimes (s 3)
      (progs-advance-submit)
      (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                   "Material C waits for 4-submit stability"))
    (progs-advance-submit)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-compile+)
                 "Material C triggers agreement-only variant C compile")
    (pcbf-assert (= (progs-cbfold-begin-compile) 2) "agreement variant C activates only 2 agreed words")
    (pcbf-build-frag-graph)
    (grv-p-optimize)
    (pcbf-assert (= (pcbf-count-cbanks) 2) "agreement variant C keeps w0 and w3 as cbank loads")
    (progs-cbfold-end-compile)
    (setq vslot-c (progs-store addr 0 fs-stage (progs-cbfold-selected-key) #xAA01 addr 64 #x2003 2 0))
    (pcbf-assert (= (progs-cbfold-commit-variant vslot-c) 1) "commit agreement variant C succeeds")
    ;; Novel Material D (w0=7, same agreed w1=1.0f, w2=2) hits agreement variant C!
    (pcbf-set-bank1 flat 7 +grv-cbfold-f32-one+ 2 #x3F000000)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-hit+)
                 "Material D hits agreement-only variant C")
    (pcbf-assert (= (progs-cbfold-selected-slot) vslot-c) "selected slot is agreement variant C")
    ;; Novel Material E (disagrees on w1/w2) hits variant cap -> clean baseline fallback
    (pcbf-set-bank1 flat 7 #x40000000 9 #x3F000000)
    (progs-advance-submit)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "variant cap falls back cleanly to baseline")

    ;; 7. Code invalidation & auto-reset on PROGS-RESET
    (progs-invalidate-code)
    (pcbf-set-bank1 flat 0 +grv-cbfold-f32-one+ 2 #x3F000000)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "progs-invalidate-code invalidates tracked variants")
    (progs-reset)
    (pcbf-assert (= (progs-cbfold-select addr 0 fs-stage key flat 8 4 2) +progs-cbfold-act-base+)
                 "progs-reset auto-resets *progs-cbfold*")
    (pcbf-assert (= (pcf-tracked *progs-cbfold*) 0) "tracked reset to 0 after progs-reset")

    (format t "present_progs_cbfold: ~D checks passed (live nodes ~D -> ~D, cbanks ~D -> ~D, variants=3)~%"
            *pcbf-checks* live-base live-a cb-base cb-a)))

(pcbf-main)

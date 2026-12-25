;;;; progscbfold.lisp - host-agnostic presenter/progs runtime wiring for core:grvcbfold (Refs #4231).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bridges the shared RVSDG constant-bank word folding strategy (src/core/grvcbfold.lisp)
;;;; into the shared program cache (src/core/gfx/progs.lisp) and presenter submit lifecycle
;;;; so every GPU host backend shares one zero-allocation specialization manager:
;;;;   - Tracks static cbank (bank, word) coordinates scanned from baseline fragment RVSDGs.
;;;;   - Enforces GRV-CBFOLD-DECIDE (fragment stage only, priced profitable, CPU-bound refusal).
;;;;   - Advances 4-submit stability via PROGS-SUBMIT-GEN (bumped on every presenter flush/frame-end).
;;;;   - Drives the 3-stage variant lifecycle (baseline loads -> 2 by-value -> 1 agreement -> cap).
;;;;   - Guards GPU-owned / non-CPU-readable constant banks (bank-ok-mask bit = 0) so hold checks
;;;;     and variant builds fall back cleanly to baseline without forcing a GPU-to-CPU readback.

(in-package :present)

(defconstant +progs-cbfold-progs+ 64 "maximum baseline fragment programs tracked concurrently")
(defconstant +progs-cbfold-max-vars+ 3 "maximum specialized variants per baseline program (2 values + 1 agree)")
(defconstant +progs-cbfold-words+ 64 "maximum tracked static cbank loads per program (matches +GRV-CBFOLD-MAX+)")

(defconstant +progs-cbfold-act-base+ 0 "use baseline program (no variant holds or refused/not yet stable)")
(defconstant +progs-cbfold-act-hit+ 1 "specialized variant holds; PROGS-CBFOLD-SELECTED-SLOT is its *PROGS* slot")
(defconstant +progs-cbfold-act-compile+ 2 "stability + cost gate passed; compile candidate in *PROGS-CBFOLD*")

(defstruct (progs-cbfold (:conc-name pcf-))
  ;; Synced with *PROGS* reset-gen so PROGS-RESET automatically invalidates tracked variants
  (reset-gen 0 :type u32)
  ;; Per-tracked-program metadata (0 .. +PROGS-CBFOLD-PROGS+ - 1)
  (valid (make-array 64 :element-type 'u8 :initial-element 0) :type (simple-array u8 (64)))
  (address (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (prefix (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (key (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (base-slot (make-array 64 :element-type 'u32 :initial-element 512) :type (simple-array u32 (64)))
  (base-gen (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (nloads (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (made (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (failed (make-array 64 :element-type 'u8 :initial-element 0) :type (simple-array u8 (64)))
  ;; Per-program stability state (mirrored through scratch GRV-CBFOLD-STABLE)
  (stable-words (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (stable-submit (make-array 64 :element-type 'u64 :initial-element 0) :type (simple-array u64 (64)))
  (stable-same (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  ;; Flat static cbank load coordinates: index = prog * 64 + i (4096 entries)
  (load-bank (make-array 4096 :element-type 'u16 :initial-element 0) :type (simple-array u16 (4096)))
  (load-word (make-array 4096 :element-type 'u32 :initial-element 0) :type (simple-array u32 (4096)))
  ;; Per-variant metadata: index = prog * 3 + vi (192 variants)
  (var-slot (make-array 192 :element-type 'u32 :initial-element 512) :type (simple-array u32 (192)))
  (var-hash (make-array 192 :element-type 'u64 :initial-element 0) :type (simple-array u64 (192)))
  (var-n (make-array 192 :element-type 'u32 :initial-element 0) :type (simple-array u32 (192)))
  (var-fc (make-array 192 :element-type 'u32 :initial-element 0) :type (simple-array u32 (192)))
  ;; Flat variant word entries: index = (prog * 3 + vi) * 64 + i (12288 entries)
  (var-kind (make-array 12288 :element-type 'u8 :initial-element 0) :type (simple-array u8 (12288)))
  (var-bank (make-array 12288 :element-type 'u16 :initial-element 0) :type (simple-array u16 (12288)))
  (var-word (make-array 12288 :element-type 'u32 :initial-element 0) :type (simple-array u32 (12288)))
  (var-val (make-array 12288 :element-type 'u32 :initial-element 0) :type (simple-array u32 (12288)))
  ;; Reusable zero-alloc scratch buffers for core:grv-cbfold-* calls
  (sc-banks (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (sc-words (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (sc-vals (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (sc-ok (make-array 64 :element-type 'u8 :initial-element 0) :type (simple-array u8 (64)))
  (sc-stable (make-grv-cbfold-stable) :type grv-cbfold-stable)
  (sc-var (make-grv-cbfold-variant) :type grv-cbfold-variant)
  (sc-prior-a (make-grv-cbfold-variant) :type grv-cbfold-variant)
  (sc-prior-b (make-grv-cbfold-variant) :type grv-cbfold-variant)
  (sc-cost (make-grv-cbfold-cost) :type grv-cbfold-cost)
  ;; Selection output registers populated by PROGS-CBFOLD-SELECT
  (sel-entry 0 :type u32)
  (sel-slot 512 :type u32)
  (sel-key 0 :type u64)
  (next-evict 0 :type u32)
  ;; Diagnostics & performance counters
  (tracked 0 :type u32)
  (variants-made 0 :type u32)
  (variant-hits 0 :type u32)
  (base-fallbacks 0 :type u32)
  (gpu-owned-skips 0 :type u32)
  (refused 0 :type u32)
  (compile-fails 0 :type u32)
  (last-decision 0 :type u32))

(declaim (type progs-cbfold *progs-cbfold*)
         (type u8 *progs-cbfold-enabled*)
         (type grv-cbfold-cost *progs-cbfold-cost*))
(defparameter *progs-cbfold* (make-progs-cbfold))
(defparameter *progs-cbfold-enabled* 1
  "1: runtime constant-bank word folding active (gated by GRV-CBFOLD-DECIDE); 0: disabled")
(defparameter *progs-cbfold-cost* (make-grv-cbfold-cost)
  "Active priced strategy cost profile for fragment constant-bank folding")

(defun progs-cbfold-reset ()
  "Reset all tracked baseline fragment programs, variants, scratch state, and counters."
  (let ((c *progs-cbfold*))
    (dotimes (e +progs-cbfold-progs+)
      (setf (aref (pcf-valid c) e) 0
            (aref (pcf-address c) e) 0
            (aref (pcf-prefix c) e) 0
            (aref (pcf-key c) e) 0
            (aref (pcf-base-slot c) e) (+progs-entries+)
            (aref (pcf-base-gen c) e) 0
            (aref (pcf-nloads c) e) 0
            (aref (pcf-made c) e) 0
            (aref (pcf-failed c) e) 0
            (aref (pcf-stable-words c) e) 0
            (aref (pcf-stable-submit c) e) 0
            (aref (pcf-stable-same c) e) 0))
    (dotimes (v (* +progs-cbfold-progs+ +progs-cbfold-max-vars+))
      (setf (aref (pcf-var-slot c) v) (+progs-entries+)
            (aref (pcf-var-hash c) v) 0
            (aref (pcf-var-n c) v) 0
            (aref (pcf-var-fc c) v) 0))
    (grv-cbfold-variant-reset (pcf-sc-var c))
    (grv-cbfold-variant-reset (pcf-sc-prior-a c))
    (grv-cbfold-variant-reset (pcf-sc-prior-b c))
    (grv-cbfold-stable-reset (pcf-sc-stable c))
    (grv-cbfold-clear)
    (setf (pcf-reset-gen c) (pgc-reset-gen *progs*)
          (pcf-sel-entry c) 0
          (pcf-sel-slot c) (+progs-entries+)
          (pcf-sel-key c) 0
          (pcf-next-evict c) 0
          (pcf-tracked c) 0
          (pcf-variants-made c) 0
          (pcf-variant-hits c) 0
          (pcf-base-fallbacks c) 0
          (pcf-gpu-owned-skips c) 0
          (pcf-refused c) 0
          (pcf-compile-fails c) 0
          (pcf-last-decision c) +grv-cbfold-accept+))
  nil)

(defun progs-cbfold-sync-reset ()
  "Auto-reset *PROGS-CBFOLD* whenever *PROGS* has been reset."
  (when (/= (pcf-reset-gen *progs-cbfold*) (pgc-reset-gen *progs*))
    (progs-cbfold-reset))
  nil)

(defun progs-cbfold-find (address prefix key)
  "Find tracked baseline program slot for (ADDRESS, PREFIX, KEY) -> 0..63 or +PROGS-CBFOLD-PROGS+."
  (declare (type u64 address prefix key))
  (let ((c *progs-cbfold*))
    (dotimes (e +progs-cbfold-progs+ +progs-cbfold-progs+)
      (when (and (/= (aref (pcf-valid c) e) 0)
                 (= (aref (pcf-address c) e) address)
                 (= (aref (pcf-prefix c) e) prefix)
                 (= (aref (pcf-key c) e) key))
        (return-from progs-cbfold-find e)))))

(defun progs-cbfold-load-variant (c e vi dst)
  "Copy stored variant VI (0..2) of tracked program E into scratch descriptor DST."
  (declare (type progs-cbfold c) (type u32 e vi) (type grv-cbfold-variant dst))
  (let* ((vidx (+ (* e +progs-cbfold-max-vars+) vi))
         (n (aref (pcf-var-n c) vidx))
         (base (* vidx +progs-cbfold-words+))
         (dk (grvcfv-kind dst))
         (db (grvcfv-bank dst))
         (dw (grvcfv-word dst))
         (dv (grvcfv-val dst))
         (sk (pcf-var-kind c))
         (sb (pcf-var-bank c))
         (sw (pcf-var-word c))
         (sv (pcf-var-val c)))
    (declare (type u32 vidx n base))
    (setf (grvcfv-n dst) n
          (grvcfv-fold-count dst) (aref (pcf-var-fc c) vidx)
          (grvcfv-hash dst) (aref (pcf-var-hash c) vidx))
    (dotimes (i n)
      (let ((at (+ base i)))
        (declare (type u32 at))
        (setf (aref dk i) (aref sk at)
              (aref db i) (aref sb at)
              (aref dw i) (aref sw at)
              (aref dv i) (aref sv at)))))
  nil)

(defun progs-cbfold-store-variant (c e vi src vslot)
  "Persist variant descriptor SRC and its *PROGS* slot VSLOT into tracked program E, slot VI."
  (declare (type progs-cbfold c) (type u32 e vi vslot) (type grv-cbfold-variant src))
  (let* ((vidx (+ (* e +progs-cbfold-max-vars+) vi))
         (n (grvcfv-n src))
         (base (* vidx +progs-cbfold-words+))
         (sk (grvcfv-kind src))
         (sb (grvcfv-bank src))
         (sw (grvcfv-word src))
         (sv (grvcfv-val src))
         (dk (pcf-var-kind c))
         (db (pcf-var-bank c))
         (dw (pcf-var-word c))
         (dv (pcf-var-val c)))
    (declare (type u32 vidx n base))
    (setf (aref (pcf-var-slot c) vidx) vslot
          (aref (pcf-var-hash c) vidx) (grvcfv-hash src)
          (aref (pcf-var-n c) vidx) n
          (aref (pcf-var-fc c) vidx) (grvcfv-fold-count src))
    (dotimes (i n)
      (let ((at (+ base i)))
        (declare (type u32 at))
        (setf (aref dk at) (aref sk i)
              (aref db at) (aref sb i)
              (aref dw at) (aref sw i)
              (aref dv at) (aref sv i)))))
  nil)

(defun progs-cbfold-slot-valid-p (vslot address prefix stage vkey)
  "1 when *PROGS* slot VSLOT still holds the live compiled module for (ADDRESS, PREFIX, STAGE, VKEY)."
  (declare (type u32 vslot) (type u64 address prefix vkey) (type u8 stage))
  (if (and (< vslot (+progs-entries+))
           (/= (progs-handle vslot) 0)
           (= (aref (pgc-address *progs*) vslot) address)
           (= (aref (pgc-prefix *progs*) vslot) prefix)
           (= (aref (pgc-key *progs*) vslot) (logxor vkey stage))
           (= (aref (pgc-entry-gen *progs*) vslot) (pgc-code-gen *progs*)))
      1
      0))

(defun progs-cbfold-record-loads (address prefix stage key base-slot banks words n)
  "Register (ADDRESS, PREFIX, KEY) for folding using N static cbank load coordinates in BANKS/WORDS.
   Non-fragment stages are refused (+GRV-CBFOLD-REFUSE-STAGE+). Returns number of tracked loads."
  (declare (type u64 address prefix key) (type u8 stage) (type u32 base-slot n)
           (type (simple-array u16 (64)) banks)
           (type (simple-array u32 (64)) words))
  (progs-cbfold-sync-reset)
  (let ((c *progs-cbfold*))
    (when (/= stage (gfx-code shade-stage fragment))
      (setf (pcf-last-decision c) +grv-cbfold-refuse-stage+)
      (return-from progs-cbfold-record-loads 0))
    (let ((cnt (min n +progs-cbfold-words+)))
      (declare (type u32 cnt))
      (when (= cnt 0)
        (return-from progs-cbfold-record-loads 0))
      (let ((e (progs-cbfold-find address prefix key)))
        (declare (type u32 e))
        (when (= e +progs-cbfold-progs+)
          ;; Find first free slot or round-robin evict
          (dotimes (i +progs-cbfold-progs+)
            (when (= (aref (pcf-valid c) i) 0)
              (setq e i)
              (return)))
          (when (= e +progs-cbfold-progs+)
            (setq e (pcf-next-evict c))
            (setf (pcf-next-evict c) (mod (+ e 1) +progs-cbfold-progs+)))
          (setf (pcf-tracked c) (+ (pcf-tracked c) 1)))
        (setf (aref (pcf-valid c) e) 1
              (aref (pcf-address c) e) address
              (aref (pcf-prefix c) e) prefix
              (aref (pcf-key c) e) key
              (aref (pcf-base-slot c) e) base-slot
              (aref (pcf-base-gen c) e) (pgc-code-gen *progs*)
              (aref (pcf-nloads c) e) cnt
              (aref (pcf-made c) e) 0
              (aref (pcf-failed c) e) 0
              (aref (pcf-stable-words c) e) 0
              (aref (pcf-stable-submit c) e) 0
              (aref (pcf-stable-same c) e) 0)
        (dotimes (vi +progs-cbfold-max-vars+)
          (let ((vidx (+ (* e +progs-cbfold-max-vars+) vi)))
            (declare (type u32 vidx))
            (setf (aref (pcf-var-slot c) vidx) (+progs-entries+)
                  (aref (pcf-var-hash c) vidx) 0
                  (aref (pcf-var-n c) vidx) 0
                  (aref (pcf-var-fc c) vidx) 0)))
        (let ((base (* e +progs-cbfold-words+))
              (lb (pcf-load-bank c))
              (lw (pcf-load-word c)))
          (declare (type u32 base))
          (dotimes (i cnt)
            (setf (aref lb (+ base i)) (aref banks i)
                  (aref lw (+ base i)) (aref words i))))
        cnt))))

(defun progs-cbfold-record-baseline (address prefix stage key base-slot)
  "Scan static cbank loads from the live baseline RVSDG and register (ADDRESS, PREFIX, KEY) for folding.
   Non-fragment stages are refused (+GRV-CBFOLD-REFUSE-STAGE+). Returns number of static cbank loads."
  (declare (type u64 address prefix key) (type u8 stage) (type u32 base-slot))
  (progs-cbfold-sync-reset)
  (let ((c *progs-cbfold*))
    (when (/= stage (gfx-code shade-stage fragment))
      (setf (pcf-last-decision c) +grv-cbfold-refuse-stage+)
      (return-from progs-cbfold-record-baseline 0))
    (let* ((sb (pcf-sc-banks c))
           (sw (pcf-sc-words c))
           (n (grv-cbfold-scan-graph sb sw +progs-cbfold-words+)))
      (declare (type u32 n))
      (progs-cbfold-record-loads address prefix stage key base-slot sb sw n))))

(defun progs-cbfold-record-from-disk (address prefix stage key base-slot)
  "Register a disk-cached fragment program in *PROGS-CBFOLD* using unpacked *PROGS-DISK-META* loads."
  (declare (type u64 address prefix key) (type u8 stage) (type u32 base-slot))
  (let ((m *progs-disk-meta*))
    (progs-cbfold-record-loads address prefix stage key base-slot
                               (pdk-cbfold-bank m) (pdk-cbfold-word m) (pdk-cbfold-n m))))

(defun progs-cbfold-export-disk-meta (address prefix key)
  "Copy tracked static cbank loads for (ADDRESS, PREFIX, KEY) into *PROGS-DISK-META* before disk save -> count."
  (declare (type u64 address prefix key))
  (let* ((c *progs-cbfold*)
         (m *progs-disk-meta*)
         (e (progs-cbfold-find address prefix key)))
    (declare (type u32 e))
    (when (= e +progs-cbfold-progs+)
      (setf (pdk-cbfold-n m) 0)
      (return-from progs-cbfold-export-disk-meta 0))
    (let* ((n (min (aref (pcf-nloads c) e) +progs-cbfold-words+))
           (base (* e +progs-cbfold-words+))
           (lb (pcf-load-bank c))
           (lw (pcf-load-word c))
           (db (pdk-cbfold-bank m))
           (dw (pdk-cbfold-word m)))
      (declare (type u32 n base))
      (setf (pdk-cbfold-n m) n)
      (dotimes (i n)
        (setf (aref db i) (aref lb (+ base i))
              (aref dw i) (aref lw (+ base i))))
      n)))

(defun progs-cbfold-eval-cost (stage fc)
  "Evaluate GRV-CBFOLD-DECIDE for STAGE and FC folded words against *PROGS-CBFOLD-COST*."
  (declare (type u8 stage) (type u32 fc))
  (let ((sc (pcf-sc-cost *progs-cbfold*))
        (src *progs-cbfold-cost*))
    (setf (grvcfc-stage-fragment-p sc) (if (= stage (gfx-code shade-stage fragment)) 1 0)
          (grvcfc-discrete-cpu-bound-p sc) (grvcfc-discrete-cpu-bound-p src)
          (grvcfc-gpu-alu-ns-per-word sc) (grvcfc-gpu-alu-ns-per-word src)
          (grvcfc-cpu-check-ns-per-word sc) (grvcfc-cpu-check-ns-per-word src)
          (grvcfc-cpu-check-base-ns sc) (grvcfc-cpu-check-base-ns src)
          (grvcfc-compile-cost-ns sc) (grvcfc-compile-cost-ns src)
          (grvcfc-expected-draws sc) (grvcfc-expected-draws src))
    (grv-cbfold-decide sc fc)))

(defun progs-cbfold-select (address prefix stage key bank-words bank-stride nbanks bank-ok-mask)
  "Select baseline or specialized variant for (ADDRESS, PREFIX, STAGE, KEY) given live flat BANK-WORDS.
   BANK-OK-MASK bit b = 1 when bank b is CPU-readable (0 = GPU-owned; never triggers readback).
   Returns +PROGS-CBFOLD-ACT-BASE+ (0), +PROGS-CBFOLD-ACT-HIT+ (1), or +PROGS-CBFOLD-ACT-COMPILE+ (2)."
  (declare (type u64 address prefix key bank-ok-mask)
           (type u8 stage)
           (type (simple-array u32 (*)) bank-words)
           (type u32 bank-stride nbanks))
  (progs-cbfold-sync-reset)
  (let ((c *progs-cbfold*))
    (setf (pcf-sel-slot c) (+progs-entries+)
          (pcf-sel-key c) key)
    (when (= *progs-cbfold-enabled* 0)
      (setf (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
      (return-from progs-cbfold-select +progs-cbfold-act-base+))
    (when (/= stage (gfx-code shade-stage fragment))
      (setf (pcf-last-decision c) (progs-cbfold-eval-cost stage 1)
            (pcf-refused c) (+ (pcf-refused c) 1)
            (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
      (return-from progs-cbfold-select +progs-cbfold-act-base+))
    (let ((e (progs-cbfold-find address prefix key)))
      (declare (type u32 e))
      (when (or (= e +progs-cbfold-progs+)
                (= (aref (pcf-nloads c) e) 0)
                (/= (aref (pcf-base-gen c) e) (pgc-code-gen *progs*)))
        (setf (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
        (return-from progs-cbfold-select +progs-cbfold-act-base+))
      ;; 1. Fast path: test existing specialized variants via GRV-CBFOLD-HOLDS-FLAT-P
      (let ((made (aref (pcf-made c) e))
            (sv (pcf-sc-var c))
            (saw-gpu-owned 0))
        (declare (type u32 made) (type u8 saw-gpu-owned))
        (dotimes (vi made)
          (progs-cbfold-load-variant c e vi sv)
          (when (= (grv-cbfold-holds-flat-p sv bank-words bank-stride nbanks bank-ok-mask) 1)
            (let* ((vidx (+ (* e +progs-cbfold-max-vars+) vi))
                   (vslot (aref (pcf-var-slot c) vidx))
                   (vkey (logxor key (aref (pcf-var-hash c) vidx))))
              (declare (type u32 vidx vslot) (type u64 vkey))
              (when (= (progs-cbfold-slot-valid-p vslot address prefix stage vkey) 1)
                (setf (pcf-sel-entry c) e
                      (pcf-sel-slot c) vslot
                      (pcf-sel-key c) vkey
                      (pcf-variant-hits c) (+ (pcf-variant-hits c) 1))
                (return-from progs-cbfold-select +progs-cbfold-act-hit+)))))
        ;; 2. No variant held: skip if a prior specialization compile failed on this program
        (when (/= (aref (pcf-failed c) e) 0)
          (setf (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
          (return-from progs-cbfold-select +progs-cbfold-act-base+))
        ;; Check lifecycle mode & observe stability for candidate specialization
        (let ((mode (grv-cbfold-mode made)))
          (declare (type u32 mode))
          (when (= mode +grv-cbfold-mode-none+)
            (setf (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
            (return-from progs-cbfold-select +progs-cbfold-act-base+))
          (let ((nloads (aref (pcf-nloads c) e))
                (base (* e +progs-cbfold-words+))
                (lb (pcf-load-bank c))
                (lw (pcf-load-word c))
                (sb (pcf-sc-banks c))
                (sw (pcf-sc-words c))
                (svals (pcf-sc-vals c))
                (sok (pcf-sc-ok c)))
            (declare (type u32 nloads base))
            (dotimes (i nloads)
              (let ((b (aref lb (+ base i)))
                    (w (aref lw (+ base i))))
                (declare (type u32 b w))
                (setf (aref sb i) (logand b #xFFFF)
                      (aref sw i) w)
                (if (and (< b nbanks)
                         (< w bank-stride)
                         (/= (logand (ash bank-ok-mask (- b)) 1) 0))
                    (setf (aref sok i) 1
                          (aref svals i) (aref bank-words (+ (* b bank-stride) w)))
                    (progn
                      (setf (aref sok i) 0
                            (aref svals i) 0
                            saw-gpu-owned 1)))))
            (let ((pa (pcf-sc-prior-a c))
                  (pb (pcf-sc-prior-b c)))
              (if (= mode +grv-cbfold-mode-agree+)
                  (progn
                    (progs-cbfold-load-variant c e 0 pa)
                    (progs-cbfold-load-variant c e 1 pb))
                  (progn
                    (grv-cbfold-variant-reset pa)
                    (grv-cbfold-variant-reset pb)))
              (let* ((fc (grv-cbfold-build-variant sv mode sb sw nloads svals sok pa pb))
                     (vh (grvcfv-hash sv))
                     (dec (progs-cbfold-eval-cost stage fc)))
                (declare (type u32 fc dec) (type u64 vh))
                (setf (pcf-last-decision c) dec)
                (when (/= saw-gpu-owned 0)
                  (setf (pcf-gpu-owned-skips c) (+ (pcf-gpu-owned-skips c) 1)))
                (when (/= dec +grv-cbfold-accept+)
                  (setf (pcf-refused c) (+ (pcf-refused c) 1)
                        (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
                  (return-from progs-cbfold-select +progs-cbfold-act-base+))
                ;; Do not re-emit a variant whose folded hash already exists on this program
                (dotimes (vi made)
                  (when (= (aref (pcf-var-hash c) (+ (* e +progs-cbfold-max-vars+) vi)) vh)
                    (setf (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
                    (return-from progs-cbfold-select +progs-cbfold-act-base+)))
                ;; Advance 4-submit stability tracker using *PROGS* submit generation
                (let ((st (pcf-sc-stable c)))
                  (setf (grvcfs-words st) (aref (pcf-stable-words c) e)
                        (grvcfs-submit st) (aref (pcf-stable-submit c) e)
                        (grvcfs-same st) (aref (pcf-stable-same c) e))
                  (let ((sres (grv-cbfold-stable-note st (progs-submit-gen) vh)))
                    (declare (type u32 sres))
                    (setf (aref (pcf-stable-words c) e) (grvcfs-words st)
                          (aref (pcf-stable-submit c) e) (grvcfs-submit st)
                          (aref (pcf-stable-same c) e) (grvcfs-same st))
                    (when (= sres +grv-cbfold-stable-now+)
                      ;; Reset stability window so the next lifecycle stage starts fresh
                      (setf (aref (pcf-stable-words c) e) 0
                            (aref (pcf-stable-submit c) e) 0
                            (aref (pcf-stable-same c) e) 0
                            (pcf-sel-entry c) e
                            (pcf-sel-key c) (logxor key vh))
                      (return-from progs-cbfold-select +progs-cbfold-act-compile+))))
                (setf (pcf-base-fallbacks c) (+ (pcf-base-fallbacks c) 1))
                +progs-cbfold-act-base+))))))))

(defun progs-cbfold-selected-entry ()
  "Tracked program index populated by PROGS-CBFOLD-SELECT."
  (pcf-sel-entry *progs-cbfold*))

(defun progs-cbfold-selected-slot ()
  "*PROGS* slot index populated by PROGS-CBFOLD-SELECT on +PROGS-CBFOLD-ACT-HIT+."
  (pcf-sel-slot *progs-cbfold*))

(defun progs-cbfold-selected-key ()
  "Specialized *PROGS* cache key populated by PROGS-CBFOLD-SELECT on +PROGS-CBFOLD-ACT-COMPILE+."
  (pcf-sel-key *progs-cbfold*))

(defun progs-cbfold-begin-compile ()
  "Activate candidate variant folded constants into *GRV-CBFOLD-* before GRV-P-OPTIMIZE -> count."
  (grv-cbfold-activate (pcf-sc-var *progs-cbfold*)))

(defun progs-cbfold-end-compile ()
  "Clear *GRV-CBFOLD-* after specialized compilation so subsequent compiles are unaffected."
  (grv-cbfold-clear)
  nil)

(defun progs-cbfold-commit-variant (vslot)
  "Commit the compiled specialized variant in *PROGS* slot VSLOT into the selected tracked program -> 1/0."
  (declare (type u32 vslot))
  (let* ((c *progs-cbfold*)
         (e (pcf-sel-entry c))
         (made (aref (pcf-made c) e)))
    (declare (type u32 e made))
    (when (or (>= e +progs-cbfold-progs+) (>= made +progs-cbfold-max-vars+) (>= vslot (+progs-entries+)))
      (return-from progs-cbfold-commit-variant 0))
    (progs-cbfold-store-variant c e made (pcf-sc-var c) vslot)
    (setf (aref (pcf-made c) e) (+ made 1)
          (pcf-variants-made c) (+ (pcf-variants-made c) 1))
    1))

(defun progs-cbfold-fail-compile ()
  "Mark the selected tracked program after a failed specialized compile so it is not retried -> 1/0."
  (let* ((c *progs-cbfold*)
         (e (pcf-sel-entry c)))
    (declare (type u32 e))
    (when (>= e +progs-cbfold-progs+)
      (return-from progs-cbfold-fail-compile 0))
    (setf (aref (pcf-failed c) e) 1
          (pcf-compile-fails c) (+ (pcf-compile-fails c) 1))
    1))

(defun progs-cbfold-stats ()
  "Log summary counters for runtime constant-bank word folding."
  (let ((c *progs-cbfold*))
    (host-write-string "present: progs-cbfold tracked ") (host-write-udec (pcf-tracked c))
    (host-write-string ", variants ") (host-write-udec (pcf-variants-made c))
    (host-write-string ", hits ") (host-write-udec (pcf-variant-hits c))
    (host-write-string ", fallbacks ") (host-write-udec (pcf-base-fallbacks c))
    (host-write-string ", gpu-owned-skips ") (host-write-udec (pcf-gpu-owned-skips c))
    (host-write-string ", refused ") (host-write-udec (pcf-refused c))
    (host-write-string ", fails ") (host-write-udec (pcf-compile-fails c))
    (host-newline))
  nil)

(defun progs-cbfold-summary ()
  "Emit PROGS-CBFOLD-STATS in the run summary when constant-bank folding tracked or evaluated any program."
  (let ((c *progs-cbfold*))
    (when (or (> (pcf-tracked c) 0)
              (> (pcf-variants-made c) 0)
              (> (pcf-variant-hits c) 0)
              (> (pcf-compile-fails c) 0)
              (> (pcf-refused c) 0))
      (progs-cbfold-stats)))
  nil)

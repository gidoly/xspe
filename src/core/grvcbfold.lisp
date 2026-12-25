;;;; grvcbfold.lisp - priced RVSDG constant-bank word folding strategy & variant lifecycle (Refs #4231).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Architecture-neutral, zero-allocation static-subset Lisp implementation of constant-bank
;;;; word folding as a priced solver strategy over the shared RVSDG (grv.lisp / grvpass.lisp).
;;;;
;;;; Background (see ScarletNX docs/layers/gpu/constant-buffer-folds.md and cb_fold.c):
;;;;   - Fragment programs load most constant-bank words at static (bank, offset) coordinates.
;;;;     Folding only {0, 1.0f (#x3F800000), 1..255} captures ~85% of full constant-folding
;;;;     benefit (~21.8% fewer instructions across 465 fragment programs, 0 regressions) while
;;;;     tracking only ~1/3 of static loads.
;;;;   - Vertex programs save only ~4.1% instructions and regress on 105 programs -> refused.
;;;;   - On fast CPU-bound discrete GPUs, per-draw hold-check overhead (+180 ns/draw for ~3.4
;;;;     words) can exceed GPU fragment savings -> the priced strategy explicitly refuses.
;;;;   - Variant lifecycle:
;;;;       0. Baseline (+GRV-CBFOLD-MODE-LOADS+): folds nothing, records static cbank loads.
;;;;       1. First +GRV-CBFOLD-VARIANTS+ (2) specialized variants (+GRV-CBFOLD-MODE-VALUES+):
;;;;          fold eligible words after +GRV-CBFOLD-STABLE+ (4) consecutive submits with the
;;;;          same foldable word hash.
;;;;       2. Next variant (+GRV-CBFOLD-MODE-AGREE+): folds only words that both prior variants
;;;;          folded to the identical value.
;;;;       3. Further variants refused (+GRV-CBFOLD-MODE-NONE+).
;;;;   - Words whose backing buffer is GPU-owned / not CPU-readable (ok = 0) are never folded
;;;;     and fail hold checks without forcing a GPU-to-CPU readback.

(in-package :core)

(defconstant +grv-cbfold-variants+ 2 "number of by-value fold variants before agreement-only mode")
(defconstant +grv-cbfold-stable+ 4 "consecutive submits with identical foldable words before emitting a variant")
(defconstant +grv-cbfold-f32-one+ #x3F800000 "IEEE 754 binary32 bit pattern for 1.0f")

(defconstant +grv-cbfold-mode-loads+ 0 "record static cbank loads without folding")
(defconstant +grv-cbfold-mode-values+ 1 "fold all CPU-readable words matching GRV-CBFOLD-VALUE-P")
(defconstant +grv-cbfold-mode-agree+ 2 "fold only words agreed upon by prior by-value variants")
(defconstant +grv-cbfold-mode-none+ 3 "variant cap reached: emit no further fold variants")

(defconstant +grv-cbfold-k-load+ 0 "recorded static cbank load (unfolded)")
(defconstant +grv-cbfold-k-fold+ 1 "folded constant-bank word (guarded by value check)")

(defconstant +grv-cbfold-stable-none+ 0 "no foldable words observed")
(defconstant +grv-cbfold-stable-wait+ 1 "observing stability; not yet at threshold")
(defconstant +grv-cbfold-stable-now+ 2 "stability threshold reached; ready to emit variant")

(defconstant +grv-cbfold-accept+ 0 "priced strategy accepted constant-bank folding")
(defconstant +grv-cbfold-refuse-stage+ 1 "refused: non-fragment shader stage")
(defconstant +grv-cbfold-refuse-empty+ 2 "refused: zero foldable constant-bank words")
(defconstant +grv-cbfold-refuse-cpu-bound+ 3 "refused: host render thread is CPU-bound")
(defconstant +grv-cbfold-refuse-unprofitable+ 4 "refused: check + compile overhead exceeds GPU savings")

(defconstant +grv-cbfold-fnv-basis+ #xCBF29CE484222325)
(defconstant +grv-cbfold-fnv-prime+ #x100000001B3)

;;; ---- 1. Value eligibility & RVSDG static cbank load scanner ------------------------------------

(defun grv-cbfold-value-p (v)
  "1 when 32-bit word V is eligible for constant-bank folding: 0, 1.0f (#x3F800000), or 1..255"
  (declare (type u32 v))
  (if (or (<= v 255) (= v +grv-cbfold-f32-one+)) 1 0))

(defun grv-cbfold-fnv-mix32 (h w)
  "mix 32-bit word W into 64-bit FNV-1a hash H"
  (declare (type u64 h) (type u32 w))
  (let ((x h))
    (declare (type u64 x))
    (setq x (wrap 64 (* (logxor x (logand w #xFF)) +grv-cbfold-fnv-prime+)))
    (setq x (wrap 64 (* (logxor x (logand (ash w -8) #xFF)) +grv-cbfold-fnv-prime+)))
    (setq x (wrap 64 (* (logxor x (logand (ash w -16) #xFF)) +grv-cbfold-fnv-prime+)))
    (wrap 64 (* (logxor x (logand (ash w -24) #xFF)) +grv-cbfold-fnv-prime+))))

(defun grv-cbfold-scan-graph (banks words max-entries)
  "scan current live RVSDG for distinct constant-index cbank loads into BANKS/WORDS sorted by (bank, word) -> count"
  (declare (type (simple-array u16 (*)) banks)
           (type (simple-array u32 (*)) words)
           (type u32 max-entries))
  (let ((n 0)
        (k-cb (grv-kind "cbank")))
    (declare (type u32 n k-cb))
    (dotimes (x *grv-n*)
      (when (and (grv-live-p x)
                 (= (aref *grv-kind* x) k-cb)
                 (= (aref *grv-nargs* x) 1))
        (let ((idx (grv-arg-of x 0)))
          (declare (type u32 idx))
          (when (grv-const-p idx)
            (let ((b (logand (wrap 32 (aref *grv-imm* x)) #xFFFF))
                  (w (wrap 32 (grv-imm-of idx)))
                  (dup 0))
              (declare (type u32 b w) (type u8 dup))
              (dotimes (i n)
                (when (and (= (aref banks i) b) (= (aref words i) w))
                  (setq dup 1)
                  (return)))
              (when (and (= dup 0) (< n max-entries))
                ;; insertion sort by (bank, word)
                (let ((at n))
                  (declare (type u32 at))
                  (loop
                    (when (= at 0) (return))
                    (let ((pb (aref banks (- at 1)))
                          (pw (aref words (- at 1))))
                      (declare (type u32 pb pw))
                      (if (or (< b pb) (and (= b pb) (< w pw)))
                          (progn
                            (setf (aref banks at) pb
                                  (aref words at) pw)
                            (setq at (- at 1)))
                          (return))))
                  (setf (aref banks at) b
                        (aref words at) w)
                  (setq n (+ n 1)))))))))
    n))

;;; ---- 2. Priced strategy cost model & refusal gate ----------------------------------------------

(defstruct (grv-cbfold-cost (:conc-name grvcfc-))
  (stage-fragment-p 1 :type u8)
  (discrete-cpu-bound-p 0 :type u8)
  (gpu-alu-ns-per-word 250 :type u32)
  (cpu-check-ns-per-word 53 :type u32)
  (cpu-check-base-ns 0 :type u32)
  (compile-cost-ns 200000 :type u64)
  (expected-draws 1000 :type u32))

(defun grv-cbfold-net-benefit-ns (cost nwords)
  "signed 64-bit net time savings (nanoseconds) over EXPECTED-DRAWS for folding NWORDS constant-bank words"
  (declare (type grv-cbfold-cost cost) (type u32 nwords))
  (let* ((draws (grvcfc-expected-draws cost))
         (gpu-per-draw (* (the u64 nwords) (the u64 (grvcfc-gpu-alu-ns-per-word cost))))
         (cpu-per-draw (+ (the u64 (grvcfc-cpu-check-base-ns cost))
                          (* (the u64 nwords) (the u64 (grvcfc-cpu-check-ns-per-word cost)))))
         (savings (* gpu-per-draw (the u64 draws)))
         (overhead (+ (* cpu-per-draw (the u64 draws)) (grvcfc-compile-cost-ns cost))))
    (declare (type u32 draws) (type u64 gpu-per-draw cpu-per-draw savings overhead))
    (- (the s64 savings) (the s64 overhead))))

(defun grv-cbfold-decide (cost nwords)
  "evaluate priced constant-bank folding strategy -> +GRV-CBFOLD-ACCEPT+ (0) or a refusal code (1..4)"
  (declare (type grv-cbfold-cost cost) (type u32 nwords))
  (cond ((= (grvcfc-stage-fragment-p cost) 0) +grv-cbfold-refuse-stage+)
        ((= nwords 0) +grv-cbfold-refuse-empty+)
        ((/= (grvcfc-discrete-cpu-bound-p cost) 0) +grv-cbfold-refuse-cpu-bound+)
        ((<= (grv-cbfold-net-benefit-ns cost nwords) 0) +grv-cbfold-refuse-unprofitable+)
        (t +grv-cbfold-accept+)))

;;; ---- 3. Stability tracker & variant mode state machine -----------------------------------------

(defstruct (grv-cbfold-stable (:conc-name grvcfs-))
  (words 0 :type u64)
  (submit 0 :type u64)
  (same 0 :type u32))

(defun grv-cbfold-stable-reset (st)
  "reset stability tracker ST"
  (declare (type grv-cbfold-stable st))
  (setf (grvcfs-words st) 0 (grvcfs-submit st) 0 (grvcfs-same st) 0)
  nil)

(defun grv-cbfold-mode (made)
  "next fold mode given MADE existing specialized variants"
  (declare (type u32 made))
  (cond ((< made +grv-cbfold-variants+) +grv-cbfold-mode-values+)
        ((= made +grv-cbfold-variants+) +grv-cbfold-mode-agree+)
        (t +grv-cbfold-mode-none+)))

(defun grv-cbfold-stable-note (st submit words-hash)
  "advance stability tracker ST for SUBMIT and foldable WORDS-HASH -> +GRV-CBFOLD-STABLE-{NONE,WAIT,NOW}+"
  (declare (type grv-cbfold-stable st) (type u64 submit words-hash))
  (when (and (/= (grvcfs-same st) 0) (= (grvcfs-submit st) submit))
    (return-from grv-cbfold-stable-note +grv-cbfold-stable-wait+))
  (when (= words-hash 0)
    (grv-cbfold-stable-reset st)
    (return-from grv-cbfold-stable-note +grv-cbfold-stable-none+))
  (let ((next-same (if (and (/= (grvcfs-same st) 0) (= (grvcfs-words st) words-hash))
                       (+ (grvcfs-same st) 1)
                       1)))
    (declare (type u32 next-same))
    (setf (grvcfs-same st) next-same
          (grvcfs-words st) words-hash
          (grvcfs-submit st) submit)
    (if (>= next-same +grv-cbfold-stable+)
        +grv-cbfold-stable-now+
        +grv-cbfold-stable-wait+)))

;;; ---- 4. Variant descriptor, agreement filter, hold check, & RVSDG activation -------------------

(defstruct (grv-cbfold-variant (:conc-name grvcfv-))
  (n 0 :type u32)
  (fold-count 0 :type u32)
  (hash 0 :type u64)
  (kind (make-array 64 :element-type 'u8 :initial-element 0) :type (simple-array u8 (64)))
  (bank (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (word (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (val (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64))))

(defun grv-cbfold-variant-reset (v)
  "clear variant descriptor V"
  (declare (type grv-cbfold-variant v))
  (setf (grvcfv-n v) 0 (grvcfv-fold-count v) 0 (grvcfv-hash v) 0)
  nil)

(defun grv-cbfold-variant-find (v bank word)
  "find (BANK, WORD) in variant V -> slot index, or +GRV-CBFOLD-MAX+ if absent"
  (declare (type grv-cbfold-variant v) (type u32 bank word))
  (let ((n (grvcfv-n v))
        (vb (grvcfv-bank v))
        (vw (grvcfv-word v)))
    (declare (type u32 n))
    (dotimes (i n +grv-cbfold-max+)
      (when (and (= (aref vb i) bank) (= (aref vw i) word))
        (return-from grv-cbfold-variant-find i)))))

(defun grv-cbfold-agree-ok-p (prior bank word val)
  "1 when PRIOR variant either did not record (BANK, WORD) or folded it to exact value VAL"
  (declare (type grv-cbfold-variant prior) (type u32 bank word val))
  (let ((slot (grv-cbfold-variant-find prior bank word)))
    (declare (type u32 slot))
    (if (= slot +grv-cbfold-max+)
        1
        (if (and (= (aref (grvcfv-kind prior) slot) +grv-cbfold-k-fold+)
                 (= (aref (grvcfv-val prior) slot) val))
            1
            0))))

(defun grv-cbfold-build-variant (dst mode banks words nvals read-vals read-ok prior-a prior-b)
  "populate variant DST from NVALS static loads under MODE (+GRV-CBFOLD-MODE-*+); returns folded word count.
   Words with READ-OK[i] = 0 (GPU-owned / unreadable) are never folded."
  (declare (type grv-cbfold-variant dst prior-a prior-b)
           (type u32 mode nvals)
           (type (simple-array u16 (*)) banks)
           (type (simple-array u32 (*)) words read-vals)
           (type (simple-array u8 (*)) read-ok))
  (grv-cbfold-variant-reset dst)
  (let ((lim (if (< nvals +grv-cbfold-max+) nvals +grv-cbfold-max+))
        (fc 0)
        (h +grv-cbfold-fnv-basis+)
        (dk (grvcfv-kind dst))
        (db (grvcfv-bank dst))
        (dw (grvcfv-word dst))
        (dv (grvcfv-val dst)))
    (declare (type u32 lim fc) (type u64 h))
    (dotimes (i lim)
      (let* ((b (aref banks i))
             (w (aref words i))
             (ok (aref read-ok i))
             (v (if (/= ok 0) (aref read-vals i) 0))
             (takes 0))
        (declare (type u32 b w v) (type u8 ok takes))
        (when (and (/= ok 0)
                   (= (grv-cbfold-value-p v) 1)
                   (or (= mode +grv-cbfold-mode-values+)
                       (and (= mode +grv-cbfold-mode-agree+)
                            (= (grv-cbfold-agree-ok-p prior-a b w v) 1)
                            (= (grv-cbfold-agree-ok-p prior-b b w v) 1))))
          (setq takes 1))
        (setf (aref dk i) (if (= takes 1) +grv-cbfold-k-fold+ +grv-cbfold-k-load+)
              (aref db i) (logand b #xFFFF)
              (aref dw i) w
              (aref dv i) (if (= takes 1) v 0))
        (when (= takes 1)
          (setq fc (+ fc 1))
          (setq h (grv-cbfold-fnv-mix32 h b))
          (setq h (grv-cbfold-fnv-mix32 h w))
          (setq h (grv-cbfold-fnv-mix32 h v)))))
    (setf (grvcfv-n dst) lim
          (grvcfv-fold-count dst) fc
          (grvcfv-hash dst) (if (> fc 0) (logior h 1) 0))
    fc))

(defun grv-cbfold-holds-flat-p (var bank-words bank-stride nbanks bank-ok-mask)
  "1 when every folded entry in VAR still holds in flat BANK-WORDS (indexed by bank*BANK-STRIDE + word)
   and its bank bit is set in BANK-OK-MASK (0 = GPU-owned/unbound, never forces readback)"
  (declare (type grv-cbfold-variant var)
           (type (simple-array u32 (*)) bank-words)
           (type u32 bank-stride nbanks)
           (type u64 bank-ok-mask))
  (let ((n (grvcfv-n var))
        (vk (grvcfv-kind var))
        (vb (grvcfv-bank var))
        (vw (grvcfv-word var))
        (vv (grvcfv-val var)))
    (declare (type u32 n))
    (dotimes (i n 1)
      (when (= (aref vk i) +grv-cbfold-k-fold+)
        (let ((b (aref vb i))
              (w (aref vw i)))
          (declare (type u32 b w))
          (when (or (>= b nbanks)
                    (>= w bank-stride)
                    (= (logand (ash bank-ok-mask (- b)) 1) 0))
            (return-from grv-cbfold-holds-flat-p 0))
          (when (/= (aref bank-words (+ (* b bank-stride) w)) (aref vv i))
            (return-from grv-cbfold-holds-flat-p 0)))))))

(defun grv-cbfold-activate (var)
  "load all folded entries of VAR into *GRV-CBFOLD-* for GRV-P-OPTIMIZE -> count activated"
  (declare (type grv-cbfold-variant var))
  (grv-cbfold-clear)
  (let ((n (grvcfv-n var))
        (vk (grvcfv-kind var))
        (vb (grvcfv-bank var))
        (vw (grvcfv-word var))
        (vv (grvcfv-val var))
        (added 0))
    (declare (type u32 n added))
    (dotimes (i n added)
      (when (= (aref vk i) +grv-cbfold-k-fold+)
        (when (/= (grv-cbfold-add (aref vb i) (aref vw i) (aref vv i)) 0)
          (setq added (+ added 1)))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((syms '(+grv-cbfold-variants+ +grv-cbfold-stable+ +grv-cbfold-f32-one+
                +grv-cbfold-mode-loads+ +grv-cbfold-mode-values+ +grv-cbfold-mode-agree+ +grv-cbfold-mode-none+
                +grv-cbfold-k-load+ +grv-cbfold-k-fold+
                +grv-cbfold-stable-none+ +grv-cbfold-stable-wait+ +grv-cbfold-stable-now+
                +grv-cbfold-accept+ +grv-cbfold-refuse-stage+ +grv-cbfold-refuse-empty+
                +grv-cbfold-refuse-cpu-bound+ +grv-cbfold-refuse-unprofitable+
                grv-cbfold-value-p grv-cbfold-fnv-mix32 grv-cbfold-scan-graph
                grv-cbfold-cost make-grv-cbfold-cost grv-cbfold-cost-p
                grvcfc-stage-fragment-p grvcfc-discrete-cpu-bound-p
                grvcfc-gpu-alu-ns-per-word grvcfc-cpu-check-ns-per-word
                grvcfc-cpu-check-base-ns grvcfc-compile-cost-ns grvcfc-expected-draws
                grv-cbfold-net-benefit-ns grv-cbfold-decide
                grv-cbfold-stable make-grv-cbfold-stable grv-cbfold-stable-p
                grvcfs-words grvcfs-submit grvcfs-same
                grv-cbfold-stable-reset grv-cbfold-mode grv-cbfold-stable-note
                grv-cbfold-variant make-grv-cbfold-variant grv-cbfold-variant-p
                grvcfv-n grvcfv-fold-count grvcfv-hash
                grvcfv-kind grvcfv-bank grvcfv-word grvcfv-val
                grv-cbfold-variant-reset grv-cbfold-variant-find grv-cbfold-agree-ok-p
                grv-cbfold-build-variant grv-cbfold-holds-flat-p grv-cbfold-activate)))
    (export syms :core)
    (when (find-package :isel)
      (export syms :isel))))

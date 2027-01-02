;;;; lperm.lisp - arch-neutral symbolic lane-permutation tracking, shuffle-chain fusion
;;;; and cost-guided minimal-depth permutation synthesis.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Provides three composable layers over an arch-neutral N-lane vector representation
;;;; (N = 2, 4, 8, 16, 32, 64 across 8/16/32/64/128-bit lanes and 128/256/512-bit vectors):
;;;;   1. Canonical lane-map algebra (LPERM-MAKE, LPERM-COMPOSE, LPERM-INVERSE,
;;;;      LPERM-EQUAL-P, LPERM-SATISFIES-P, LPERM-IDENTITY-P, LPERM-COARSEN,
;;;;      LPERM-REFINE, LPERM-SIMPLIFY-CHAIN) plus standard constructors (bswap,
;;;;      broadcast, rotate, reverse, unpack-lo/hi, zip/unzip, blend, zero-mask,
;;;;      block-perm, matrix transpose, and AES ShiftRows / InvShiftRows).
;;;;   2. Pipeline lane-tracking pass (LPERM-TRACK-PIPELINE, LPERM-PIPELINE-VERIFY):
;;;;      propagates lane permutations forward/backward across lane-commuting and
;;;;      128-bit-block-commuting pure operations (bitwise, elementwise arithmetic,
;;;;      bytewise S-box, column mix, block-cipher round ops), folds bijective
;;;;      permutations into static constants, cancels inverse pairs (e.g., counter
;;;;      bswap or multi-block interleave/de-interleave across a full zero-copy
;;;;      AES-CTR / AES-XTS decrypt pipeline), and symbolically verifies equivalence.
;;;;   3. Cost-guided minimal-depth permutation synthesizer (LPERM-SYNTHESIZE):
;;;;      finds minimum-cost 0/1/2/3/4-step decompositions against an arch-neutral
;;;;      capability profile priced directly or through portcost/cost models, verifying
;;;;      every synthesized sequence by symbolic composition.
;;;;
;;;; Nothing in this file names any CPU/GPU architecture, vendor, or opcode.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(lperm make-lperm lperm-p copy-lperm lp-lane-bits lp-lanes
            lperm-make lperm-lane-bits lperm-count lperm-vec-bits lperm-ref
            lperm-sources lperm-unary-p lperm-binary-p lperm-uses-zero-p
            lperm-uses-undef-p lperm-bijective-p lperm-remap-sources
            lperm-identity lperm-zero lperm-undef lperm-broadcast lperm-rotate
            lperm-reverse lperm-bswap lperm-unpack-lo lperm-unpack-hi
            lperm-zip lperm-unzip lperm-blend lperm-zero-mask
            lperm-aes-shift-rows lperm-transpose lperm-block-perm
            lperm-refine lperm-coarsen lperm-equal-p lperm-satisfies-p
            lperm-identity-p lperm-zero-p lperm-compose lperm-inverse
            lperm-simplify-chain lperm-in-block-p lperm-block-aligned-p
            lperm-block-sources lperm-factor-block
            lperm-op-commutation-info lperm-commutes-with-op-p
            lperm-track-pipeline lperm-pipeline-verify
            lperm-make-profile lperm-profile-narrow-128 lperm-profile-split-256
            lperm-profile-wide-512 lperm-sequence-cost lperm-eval-plan
            lperm-synthesize
            lperm-from-ir-node lperm-to-ir simplify-shuffle-ir))

  (defconstant +lperm-eps+ 1.0d-9)

  ;; ---- 1. Canonical lane-map representation & constructors ----

  (defstruct (lperm (:conc-name lp-))
    (lane-bits 8 :type integer)
    (lanes #() :type simple-vector))

  (defun lperm-valid-lane-bits-p (w)
    (and (integerp w) (>= w 8) (zerop (logand w (1- w)))))

  (defun lperm-canon-entry (entry count)
    (cond
      ((or (eq entry :zero) (eq entry :undef)) entry)
      ((integerp entry)
       (unless (and (>= entry 0) (< entry count))
         (error "lperm: lane index ~S out of range [0, ~D)" entry count))
       (cons 0 entry))
      ((and (consp entry) (integerp (car entry)) (integerp (cdr entry)))
       (unless (and (>= (car entry) 0) (>= (cdr entry) 0) (< (cdr entry) count))
         (error "lperm: lane entry ~S out of range (count ~D)" entry count))
       (cons (car entry) (cdr entry)))
      (t (error "lperm: invalid lane entry ~S" entry))))

  (defun lperm-make (lane-bits entries)
    "Construct a canonical LPERM with LANE-BITS width per lane from ENTRIES (list or vector).
     Each entry is (src-id . src-lane), integer src-lane (shorthand for (0 . src-lane)),
     :zero, or :undef."
    (unless (lperm-valid-lane-bits-p lane-bits)
      (error "lperm: invalid lane-bits ~S" lane-bits))
    (let* ((n (length entries))
           (v (make-array n)))
      (unless (> n 0)
        (error "lperm: lane count must be positive"))
      (if (listp entries)
          (let ((i 0))
            (dolist (e entries)
              (setf (svref v i) (lperm-canon-entry e n))
              (incf i)))
          (dotimes (i n)
            (setf (svref v i) (lperm-canon-entry (aref entries i) n))))
      (make-lperm :lane-bits lane-bits :lanes v)))

  (defun lperm-lane-bits (p) (lp-lane-bits p))
  (defun lperm-count (p) (length (lp-lanes p)))
  (defun lperm-vec-bits (p) (* (lp-lane-bits p) (length (lp-lanes p))))
  (defun lperm-ref (p i) (svref (lp-lanes p) i))

  (defun lperm-entry-equal-p (a b)
    (or (eq a b)
        (and (consp a) (consp b) (= (car a) (car b)) (= (cdr a) (cdr b)))))

  (defun lperm-sources (p)
    "Sorted list of distinct source ids referenced by P."
    (let ((srcs nil)
          (v (lp-lanes p)))
      (dotimes (i (length v))
        (let ((e (svref v i)))
          (when (consp e)
            (let ((s (car e)))
              (unless (member s srcs)
                (push s srcs))))))
      (sort srcs #'<)))

  (defun lperm-unary-p (p)
    (<= (length (lperm-sources p)) 1))

  (defun lperm-binary-p (p)
    (= (length (lperm-sources p)) 2))

  (defun lperm-uses-zero-p (p)
    (let ((v (lp-lanes p)))
      (dotimes (i (length v) nil)
        (when (eq (svref v i) :zero) (return t)))))

  (defun lperm-uses-undef-p (p)
    (let ((v (lp-lanes p)))
      (dotimes (i (length v) nil)
        (when (eq (svref v i) :undef) (return t)))))

  (defun lperm-bijective-p (p)
    "True when P is a bijection from a single source onto all N lanes (no :zero, :undef, or duplicates)."
    (let* ((v (lp-lanes p))
           (n (length v))
           (seen (make-array n :initial-element nil))
           (src nil))
      (dotimes (i n t)
        (let ((e (svref v i)))
          (unless (consp e) (return nil))
          (if (null src)
              (setq src (car e))
              (unless (= src (car e)) (return nil)))
          (let ((idx (cdr e)))
            (when (svref seen idx) (return nil))
            (setf (svref seen idx) t))))))

  (defun lperm-remap-sources (p src-map)
    "Remap source ids in P using alist SRC-MAP ((old-src . new-src) ...)."
    (let* ((v (lp-lanes p))
           (n (length v))
           (out (make-array n)))
      (dotimes (i n (make-lperm :lane-bits (lp-lane-bits p) :lanes out))
        (let ((e (svref v i)))
          (setf (svref out i)
                (if (consp e)
                    (let ((hit (assoc (car e) src-map)))
                      (if hit (cons (cdr hit) (cdr e)) (cons (car e) (cdr e))))
                    e))))))

  ;; ---- Standard constructors ----

  (defun lperm-identity (lane-bits count &optional (src 0))
    (let ((v (make-array count)))
      (dotimes (i count (lperm-make lane-bits v))
        (setf (svref v i) (cons src i)))))

  (defun lperm-zero (lane-bits count)
    (lperm-make lane-bits (make-array count :initial-element :zero)))

  (defun lperm-undef (lane-bits count)
    (lperm-make lane-bits (make-array count :initial-element :undef)))

  (defun lperm-broadcast (lane-bits count src-lane &optional (src 0))
    (unless (and (integerp src-lane) (>= src-lane 0) (< src-lane count))
      (error "lperm-broadcast: lane ~S out of range [0, ~D)" src-lane count))
    (let ((v (make-array count)))
      (dotimes (i count (lperm-make lane-bits v))
        (setf (svref v i) (cons src src-lane)))))

  (defun lperm-rotate (lane-bits count k &optional (src 0))
    "Lane i reads (src . (mod (+ i k) count))."
    (let ((v (make-array count)))
      (dotimes (i count (lperm-make lane-bits v))
        (setf (svref v i) (cons src (mod (+ i k) count))))))

  (defun lperm-reverse (lane-bits count &optional (src 0))
    "Lane i reads (src . (- count 1 i))."
    (let ((v (make-array count)))
      (dotimes (i count (lperm-make lane-bits v))
        (setf (svref v i) (cons src (- count 1 i))))))

  (defun lperm-bswap (vec-bits &key (group-bits vec-bits) (src 0))
    "Byte-reversal within each GROUP-BITS chunk of a VEC-BITS vector."
    (unless (and (integerp vec-bits) (integerp group-bits)
                 (>= group-bits 8) (zerop (mod group-bits 8))
                 (zerop (mod vec-bits group-bits)))
      (error "lperm-bswap: invalid vec-bits ~S / group-bits ~S" vec-bits group-bits))
    (let* ((n (floor vec-bits 8))
           (g (floor group-bits 8))
           (v (make-array n)))
      (dotimes (i n (lperm-make 8 v))
        (let* ((base (* g (floor i g)))
               (off (mod i g)))
          (setf (svref v i) (cons src (+ base (- g 1 off))))))))

  (defun lperm-unpack-internal (lane-bits count block-bits hi-p src0 src1)
    (let* ((vec-bits (* lane-bits count))
           (blk (or block-bits vec-bits)))
      (unless (and (zerop (mod vec-bits blk))
                   (zerop (mod blk (* 2 lane-bits))))
        (error "lperm-unpack: invalid block-bits ~S for ~D x ~Db" blk count lane-bits))
      (let* ((b-lanes (floor blk lane-bits))
             (half (floor b-lanes 2))
             (nblocks (floor count b-lanes))
             (v (make-array count)))
        (dotimes (b nblocks (lperm-make lane-bits v))
          (let ((base (* b b-lanes))
                (start (if hi-p half 0)))
            (dotimes (k half)
              (setf (svref v (+ base (* 2 k))) (cons src0 (+ base start k))
                    (svref v (+ base (* 2 k) 1)) (cons src1 (+ base start k)))))))))

  (defun lperm-unpack-lo (lane-bits count &key block-bits (src0 0) (src1 1))
    (lperm-unpack-internal lane-bits count block-bits nil src0 src1))

  (defun lperm-unpack-hi (lane-bits count &key block-bits (src0 0) (src1 1))
    (lperm-unpack-internal lane-bits count block-bits t src0 src1))

  (defun lperm-zip (lane-bits count &key (part :lo) (src0 0) (src1 1))
    "Full-vector interleave of low (:lo) or high (:hi) halves from SRC0 and SRC1."
    (ecase part
      (:lo (lperm-unpack-internal lane-bits count (* lane-bits count) nil src0 src1))
      (:hi (lperm-unpack-internal lane-bits count (* lane-bits count) t src0 src1))))

  (defun lperm-unzip (lane-bits count &key (part :even) (src0 0) (src1 1))
    "Full-vector de-interleave of :even or :odd lanes from SRC0 followed by SRC1."
    (unless (evenp count)
      (error "lperm-unzip: count ~D must be even" count))
    (let* ((half (floor count 2))
           (off (ecase part (:even 0) (:odd 1)))
           (v (make-array count)))
      (dotimes (k half (lperm-make lane-bits v))
        (setf (svref v k) (cons src0 (+ (* 2 k) off))
              (svref v (+ half k)) (cons src1 (+ (* 2 k) off))))))

  (defun lperm-blend (lane-bits count mask-bits &optional (src0 0) (src1 1))
    "Lane i takes (src0 . i) if bit i of MASK-BITS is 0, else (src1 . i)."
    (let ((v (make-array count)))
      (dotimes (i count (lperm-make lane-bits v))
        (setf (svref v i) (cons (if (logbitp i mask-bits) src1 src0) i)))))

  (defun lperm-zero-mask (lane-bits count keep-mask &optional (src 0))
    "Lane i keeps (src . i) if bit i of KEEP-MASK is 1, else :zero."
    (let ((v (make-array count)))
      (dotimes (i count (lperm-make lane-bits v))
        (setf (svref v i) (if (logbitp i keep-mask) (cons src i) :zero)))))

  (defun lperm-aes-shift-rows (&key (blocks 1) (dir 1) (src 0))
    "Exact byte permutation for BLOCKS parallel 128-bit AES ShiftRows (DIR 1) or InvShiftRows (DIR -1)."
    (unless (and (integerp blocks) (> blocks 0) (member dir '(1 -1)))
      (error "lperm-aes-shift-rows: invalid blocks ~S / dir ~S" blocks dir))
    (let ((v (make-array (* 16 blocks))))
      (dotimes (b blocks (lperm-make 8 v))
        (let ((base (* 16 b)))
          (dotimes (j 16)
            (let* ((col (floor j 4))
                   (row (mod j 4))
                   (src-col (mod (+ col (* dir row)) 4))
                   (src-j (+ (* 4 src-col) row)))
              (setf (svref v (+ base j)) (cons src (+ base src-j)))))))))

  (defun lperm-transpose (rows cols lane-bits &key (block-count 1) (src 0))
    "Matrix transpose of BLOCK-COUNT parallel ROWS x COLS row-major tiles of LANE-BITS elements.
     Output element (c * ROWS + r) reads input element (r * COLS + c)."
    (unless (and (> rows 0) (> cols 0) (> block-count 0))
      (error "lperm-transpose: invalid dimensions ~Dx~D x ~D" rows cols block-count))
    (let* ((tile (* rows cols))
           (v (make-array (* tile block-count))))
      (dotimes (b block-count (lperm-make lane-bits v))
        (let ((base (* b tile)))
          (dotimes (r rows)
            (dotimes (c cols)
              (setf (svref v (+ base (* c rows) r))
                    (cons src (+ base (* r cols) c)))))))))

  (defun lperm-block-perm (lane-bits count block-bits block-order &optional (src 0))
    "Permute whole BLOCK-BITS chunks according to BLOCK-ORDER (each entry: block-idx, (src . sb), :zero, or :undef)."
    (let* ((vec-bits (* lane-bits count)))
      (unless (and (zerop (mod vec-bits block-bits))
                   (zerop (mod block-bits lane-bits)))
        (error "lperm-block-perm: block-bits ~S incompatible with ~D x ~Db" block-bits count lane-bits))
      (let* ((b-lanes (floor block-bits lane-bits))
             (nblocks (floor count b-lanes))
             (v (make-array count)))
        (unless (= (length block-order) nblocks)
          (error "lperm-block-perm: block-order length ~D /= nblocks ~D" (length block-order) nblocks))
        (dotimes (b nblocks (lperm-make lane-bits v))
          (let ((spec (if (listp block-order) (nth b block-order) (aref block-order b)))
                (dst-base (* b b-lanes)))
            (cond
              ((or (eq spec :zero) (eq spec :undef))
               (dotimes (k b-lanes) (setf (svref v (+ dst-base k)) spec)))
              ((integerp spec)
               (unless (and (>= spec 0) (< spec nblocks))
                 (error "lperm-block-perm: block ~S out of [0, ~D)" spec nblocks))
               (let ((src-base (* spec b-lanes)))
                 (dotimes (k b-lanes) (setf (svref v (+ dst-base k)) (cons src (+ src-base k))))))
              ((and (consp spec) (integerp (car spec)) (integerp (cdr spec)))
               (unless (and (>= (car spec) 0) (>= (cdr spec) 0) (< (cdr spec) nblocks))
                 (error "lperm-block-perm: block spec ~S out of range" spec))
               (let ((s (car spec))
                     (src-base (* (cdr spec) b-lanes)))
                 (dotimes (k b-lanes) (setf (svref v (+ dst-base k)) (cons s (+ src-base k))))))
              (t (error "lperm-block-perm: invalid block spec ~S" spec))))))))

  ;; ---- 2. Granularity refinement/coarsening, equality, composition, inverse & fusion ----

  (defun lperm-refine (p new-lane-bits)
    "Refine P to a finer lane width NEW-LANE-BITS dividing (lperm-lane-bits P)."
    (let ((old (lp-lane-bits p)))
      (cond
        ((= old new-lane-bits) p)
        ((and (lperm-valid-lane-bits-p new-lane-bits)
              (< new-lane-bits old)
              (zerop (mod old new-lane-bits)))
         (let* ((factor (floor old new-lane-bits))
                (v (lp-lanes p))
                (n (length v))
                (out (make-array (* n factor))))
           (dotimes (i n (make-lperm :lane-bits new-lane-bits :lanes out))
             (let ((e (svref v i))
                   (dbase (* i factor)))
               (if (consp e)
                   (let ((s (car e))
                         (sbase (* (cdr e) factor)))
                     (dotimes (k factor)
                       (setf (svref out (+ dbase k)) (cons s (+ sbase k)))))
                   (dotimes (k factor)
                     (setf (svref out (+ dbase k)) e)))))))
        (t (error "lperm-refine: cannot refine ~Db to ~Db" old new-lane-bits)))))

  (defun lperm-can-double-p (p)
    (let* ((v (lp-lanes p))
           (n (length v)))
      (and (evenp n)
           (>= n 2)
           (loop for j below (floor n 2)
                 for a = (svref v (* 2 j))
                 for b = (svref v (1+ (* 2 j)))
                 always (or (and (eq a :zero) (eq b :zero))
                            (and (eq a :undef) (eq b :undef))
                            (and (consp a) (consp b)
                                 (= (car a) (car b))
                                 (evenp (cdr a))
                                 (= (cdr b) (1+ (cdr a)))))))))

  (defun lperm-double-once (p)
    (let* ((v (lp-lanes p))
           (half (floor (length v) 2))
           (out (make-array half)))
      (dotimes (j half (make-lperm :lane-bits (* 2 (lp-lane-bits p)) :lanes out))
        (let ((a (svref v (* 2 j))))
          (setf (svref out j)
                (if (consp a)
                    (cons (car a) (floor (cdr a) 2))
                    a))))))

  (defun lperm-coarsen (p &optional max-lane-bits)
    "Coarsen P to the largest aligned lane width (up to MAX-LANE-BITS or vec-bits) preserving exactness."
    (let ((cur p)
          (cap (or max-lane-bits (lperm-vec-bits p))))
      (loop while (and (<= (* 2 (lp-lane-bits cur)) cap)
                       (lperm-can-double-p cur))
            do (setq cur (lperm-double-once cur)))
      cur))

  (defun lperm-align-pair (a b)
    (unless (= (lperm-vec-bits a) (lperm-vec-bits b))
      (error "lperm: vector width mismatch (~Db vs ~Db)" (lperm-vec-bits a) (lperm-vec-bits b)))
    (let ((g (gcd (lp-lane-bits a) (lp-lane-bits b))))
      (values (lperm-refine a g) (lperm-refine b g))))

  (defun lperm-equal-p (a b &key (allow-undef nil))
    "Exact equality of A and B (auto-aligning lane granularity). With ALLOW-UNDEF, :undef matches any lane."
    (and (= (lperm-vec-bits a) (lperm-vec-bits b))
         (multiple-value-bind (ra rb) (lperm-align-pair a b)
           (let ((va (lp-lanes ra))
                 (vb (lp-lanes rb)))
             (dotimes (i (length va) t)
               (let ((ea (svref va i))
                     (eb (svref vb i)))
                 (unless (or (lperm-entry-equal-p ea eb)
                             (and allow-undef (or (eq ea :undef) (eq eb :undef))))
                   (return nil))))))))

  (defun lperm-satisfies-p (actual target)
    "True iff ACTUAL matches TARGET on every non-:undef lane of TARGET."
    (and (= (lperm-vec-bits actual) (lperm-vec-bits target))
         (multiple-value-bind (ra rt) (lperm-align-pair actual target)
           (let ((va (lp-lanes ra))
                 (vt (lp-lanes rt)))
             (dotimes (i (length vt) t)
               (let ((et (svref vt i)))
                 (unless (or (eq et :undef)
                             (lperm-entry-equal-p (svref va i) et))
                   (return nil))))))))

  (defun lperm-identity-p (p &key (src 0) (allow-undef nil))
    "True when every lane i of P is (SRC . i) (or :undef when ALLOW-UNDEF is true)."
    (let ((v (lp-lanes p)))
      (dotimes (i (length v) t)
        (let ((e (svref v i)))
          (unless (or (and (consp e) (= (car e) src) (= (cdr e) i))
                      (and allow-undef (eq e :undef)))
            (return nil))))))

  (defun lperm-zero-p (p &key (allow-undef nil))
    "True when every lane of P is :zero (or :undef when ALLOW-UNDEF is true)."
    (let ((v (lp-lanes p)))
      (dotimes (i (length v) t)
        (let ((e (svref v i)))
          (unless (or (eq e :zero)
                      (and allow-undef (eq e :undef)))
            (return nil))))))

  (defun lperm-compose (outer &rest inputs)
    "Compose OUTER over INPUTS.
     INPUTS may be:
       - one or more LPERM objects for source ids 0, 1, ..., or
       - a single alist ((src-id . lperm) ...).
     Lane widths are automatically refined to their GCD."
    (let* ((alist (if (and (= (length inputs) 1)
                           (listp (first inputs))
                           (or (null (first inputs))
                               (and (consp (first (first inputs)))
                                    (integerp (car (first (first inputs)))))))
                      (first inputs)
                      (loop for p in inputs for idx from 0 collect (cons idx p))))
           (vbits (lperm-vec-bits outer))
           (g (lp-lane-bits outer)))
      (dolist (pair alist)
        (let ((p (cdr pair)))
          (unless (= (lperm-vec-bits p) vbits)
            (error "lperm-compose: vector width mismatch (~Db vs ~Db)" vbits (lperm-vec-bits p)))
          (setq g (gcd g (lp-lane-bits p)))))
      (let* ((ro (lperm-refine outer g))
             (rinputs (mapcar (lambda (pair) (cons (car pair) (lperm-refine (cdr pair) g))) alist))
             (vo (lp-lanes ro))
             (n (length vo))
             (out (make-array n)))
        (dotimes (i n (make-lperm :lane-bits g :lanes out))
          (let ((e (svref vo i)))
            (setf (svref out i)
                  (if (consp e)
                      (let ((hit (assoc (car e) rinputs)))
                        (if hit
                            (svref (lp-lanes (cdr hit)) (cdr e))
                            (cons (car e) (cdr e))))
                      e)))))))

  (defun lperm-inverse (p)
    "Exact inverse of bijective single-source LPERM P, or NIL if P is not bijective."
    (when (lperm-bijective-p p)
      (let* ((v (lp-lanes p))
             (n (length v))
             (src (car (svref v 0)))
             (out (make-array n)))
        (dotimes (i n (make-lperm :lane-bits (lp-lane-bits p) :lanes out))
          (setf (svref out (cdr (svref v i))) (cons src i))))))

  (defun lperm-simplify-chain (perms)
    "Fuse a left-to-right chain (P1 P2 ... PK) (P1 applied first, PK last) into one canonical LPERM.
     Returns (values fused-perm identity-p original-count reduced-count)."
    (let ((k (length perms)))
      (when (= k 0)
        (return-from lperm-simplify-chain (values nil t 0 0)))
      (let ((acc (first perms)))
        (dolist (p (rest perms))
          (setq acc (lperm-compose p acc)))
        (let* ((coarsed (lperm-coarsen acc))
               (id-p (lperm-identity-p coarsed :src 0 :allow-undef nil)))
          (values acc id-p k (if id-p 0 1))))))

  ;; ---- Structural predicates for cross-lane / in-lane analysis ----

  (defun lperm-in-block-p (p block-bits)
    "True when every non-:zero/non-:undef lane in output block b reads from the same block b."
    (let ((vbits (lperm-vec-bits p)))
      (when (and (> block-bits 0) (zerop (mod vbits block-bits)))
        (let* ((rp (if (> (lp-lane-bits p) block-bits)
                       (lperm-refine p block-bits)
                       p))
               (b-lanes (floor block-bits (lp-lane-bits rp)))
               (v (lp-lanes rp)))
          (dotimes (i (length v) t)
            (let ((e (svref v i)))
              (when (consp e)
                (unless (= (floor i b-lanes) (floor (cdr e) b-lanes))
                  (return nil)))))))))

  (defun lperm-block-aligned-p (p block-bits)
    "True when every BLOCK-BITS output chunk is an unpermuted whole source block, all :zero, or :undef."
    (let ((vbits (lperm-vec-bits p)))
      (when (and (> block-bits 0) (zerop (mod vbits block-bits)))
        (let* ((rp (if (> (lp-lane-bits p) block-bits)
                       (lperm-refine p block-bits)
                       p))
               (b-lanes (floor block-bits (lp-lane-bits rp)))
               (nblocks (floor (length (lp-lanes rp)) b-lanes))
               (v (lp-lanes rp)))
          (dotimes (b nblocks t)
            (let ((base (* b b-lanes))
                  (kind nil)
                  (blk-spec nil))
              (dotimes (k b-lanes)
                (let ((e (svref v (+ base k))))
                  (cond
                    ((eq e :undef) nil)
                    ((eq e :zero)
                     (if (null kind)
                         (setq kind :zero)
                         (unless (eq kind :zero) (return-from lperm-block-aligned-p nil))))
                    ((consp e)
                     (let ((sb (floor (cdr e) b-lanes))
                           (off (mod (cdr e) b-lanes)))
                       (unless (= off k)
                         (return-from lperm-block-aligned-p nil))
                       (if (null kind)
                           (setq kind :src blk-spec (cons (car e) sb))
                           (unless (and (eq kind :src)
                                        (= (car blk-spec) (car e))
                                        (= (cdr blk-spec) sb))
                             (return-from lperm-block-aligned-p nil))))))))))))))

  (defun lperm-block-sources (p block-bits)
    "Return a vector of length (vec-bits / block-bits); entry b is the distinct list of
     (src-id . src-block) pairs referenced by concrete lanes in output block b."
    (let* ((rp (if (> (lp-lane-bits p) block-bits) (lperm-refine p block-bits) p))
           (b-lanes (floor block-bits (lp-lane-bits rp)))
           (nblocks (floor (length (lp-lanes rp)) b-lanes))
           (v (lp-lanes rp))
           (out (make-array nblocks :initial-element nil)))
      (dotimes (b nblocks out)
        (let ((base (* b b-lanes))
              (srcs nil))
          (dotimes (k b-lanes)
            (let ((e (svref v (+ base k))))
              (when (consp e)
                (let ((pair (cons (car e) (floor (cdr e) b-lanes))))
                  (unless (member pair srcs :test #'lperm-entry-equal-p)
                    (push pair srcs))))))
          (setf (svref out b) (nreverse srcs))))))

  (defun lperm-aligned-to-p (p min-lane-bits)
    "True when P can be expressed at granularity >= MIN-LANE-BITS (treating :undef as wildcard)."
    (let ((vbits (lperm-vec-bits p)))
      (when (and (> min-lane-bits 0) (zerop (mod vbits min-lane-bits)))
        (if (>= (lp-lane-bits p) min-lane-bits)
            t
            (lperm-block-aligned-p p min-lane-bits)))))

  (defun lperm-factor-block (p block-bits)
    "If single-source P maps each BLOCK-BITS output block from a unique distinct source block,
     factor P = (lperm-compose block-perm in-block-perm) where BLOCK-PERM is bijective and
     BLOCK-BITS-aligned, and IN-BLOCK-PERM is strictly within each BLOCK-BITS block.
     Returns (values block-perm in-block-perm) or (values nil nil)."
    (let ((vbits (lperm-vec-bits p)))
      (when (and (lperm-unary-p p)
                 (not (lperm-uses-undef-p p))
                 (> block-bits 0) (< block-bits vbits)
                 (zerop (mod vbits block-bits)))
        (let* ((rp (if (> (lp-lane-bits p) block-bits) (lperm-refine p block-bits) p))
               (bsrcs (lperm-block-sources rp block-bits))
               (nblocks (length bsrcs)))
          (when (every (lambda (bs) (= (length bs) 1)) (coerce bsrcs 'list))
            (let* ((order (make-array nblocks))
                   (seen (make-array nblocks :initial-element nil)))
              (dotimes (b nblocks)
                (let ((sb (cdr (first (svref bsrcs b)))))
                  (when (svref seen sb) (return-from lperm-factor-block (values nil nil)))
                  (setf (svref seen sb) t
                        (svref order b) sb)))
              (let* ((bp (lperm-block-perm (lp-lane-bits rp) (lperm-count rp) block-bits order 0))
                     (bp-inv (lperm-inverse bp))
                     (ilp (lperm-compose bp-inv rp)))
                (when (and bp-inv (lperm-in-block-p ilp block-bits))
                  (values bp ilp)))))))))

  ;; ---- 3. Pipeline lane-tracking pass & symbolic verification ----

  (defun lperm-op-commutation-info (op-kind &optional lane-bits commutes-override)
    "Return (values mode min-lane-bits zero-preserving-p) describing which lane permutations
     commute with OP-KIND.
     MODE is :any-lane, :block-128, or :none."
    (cond
      ((eq commutes-override :none) (values :none nil nil))
      ((eq commutes-override :any-lane) (values :any-lane (or lane-bits 8) t))
      ((eq commutes-override :any-lane-nonzero) (values :any-lane (or lane-bits 8) nil))
      ((eq commutes-override :block-128) (values :block-128 128 nil))
      ((member op-kind '(:xor :and :or :andnot :bit-select))
       (values :any-lane 8 t))
      ((eq op-kind :not)
       (values :any-lane 8 nil))
      ((member op-kind '(:aes-sub-bytes :aes-inv-sub-bytes :sbox))
       (values :any-lane 8 nil))
      ((member op-kind '(:add :sub :mul :min :max :abs :neg))
       (values :any-lane (or lane-bits 32) t))
      ((member op-kind '(:aes-mix-columns :aes-inv-mix-columns))
       (values :any-lane 32 t))
      ((member op-kind '(:aesenc :aesenclast :aesdec :aesdeclast :aesimc
                         :clmul :ghash-mul :ctr-add-be :ctr-add-le :xts-tweak-mul))
       (values :block-128 128 nil))
      (t (values :none nil nil))))

  (defun lperm-commutes-with-op-p (perm op-kind &key lane-bits commutes)
    "True when unary LPERM PERM commutes with OP-KIND."
    (multiple-value-bind (mode min-w zero-ok)
        (lperm-op-commutation-info op-kind lane-bits commutes)
      (and (not (eq mode :none))
           (lperm-unary-p perm)
           (not (lperm-uses-undef-p perm))
           (or zero-ok (not (lperm-uses-zero-p perm)))
           (lperm-aligned-to-p perm min-w)
           (if (eq mode :block-128)
               (and (lperm-block-aligned-p perm 128)
                    (or zero-ok (not (lperm-uses-zero-p perm))))
               t))))

  (defun lperm-node-args (node)
    (cond
      ((getf node :args) (copy-list (getf node :args)))
      ((getf node :arg1) (list (getf node :arg) (getf node :arg1)))
      ((getf node :arg) (list (getf node :arg)))
      (t nil)))

  (defun lperm-normalize-node (node)
    (let ((copy (copy-list node))
          (args (lperm-node-args node)))
      (remf copy :arg)
      (remf copy :arg1)
      (when args (setf (getf copy :args) args))
      copy))

  (defun lperm-node-by-id (nodes id)
    (find id nodes :key (lambda (n) (getf n :id)) :test #'eq))

  (defun lperm-node-vec-bits (nodes node)
    (or (getf node :vec-bits)
        (and (getf node :perm) (lperm-vec-bits (getf node :perm)))
        (let ((a (first (lperm-node-args node))))
          (when a
            (let ((an (lperm-node-by-id nodes a)))
              (when an (lperm-node-vec-bits nodes an)))))
        128))

  (defun lperm-dce-nodes (nodes)
    "Remove nodes not transitively reachable from :output nodes (preserving inputs/outputs)."
    (let ((live (make-hash-table :test #'eq))
          (work nil))
      (dolist (n nodes)
        (when (eq (getf n :op) :output)
          (setf (gethash (getf n :id) live) t)
          (push (getf n :id) work)))
      (loop while work do
        (let* ((id (pop work))
               (n (lperm-node-by-id nodes id)))
          (when n
            (dolist (a (getf n :args))
              (unless (gethash a live)
                (setf (gethash a live) t)
                (push a work))))))
      (remove-if-not (lambda (n)
                       (or (eq (getf n :op) :input)
                           (gethash (getf n :id) live)))
                     nodes)))

  (defun lperm-count-perms (nodes)
    (count :perm nodes :key (lambda (n) (getf n :op))))

  (defun lperm-use-counts (nodes)
    (let ((ht (make-hash-table :test #'eq)))
      (dolist (n nodes ht)
        (dolist (a (getf n :args))
          (incf (gethash a ht 0))))))

  (defun lperm-reaches-perm-p (nodes start-id perm)
    "True when START-ID can forward PERM (or its outer 128-bit block factor) through commuting
     ops to a downstream :perm node."
    (let ((visited (make-hash-table :test 'eq))
          (work (list (cons start-id perm))))
      (setf (gethash start-id visited) t)
      (loop while work do
        (let* ((item (pop work))
               (cur (car item))
               (cp (cdr item)))
          (dolist (n nodes)
            (when (member cur (getf n :args) :test #'eq)
              (let ((op (getf n :op))
                    (nid (getf n :id)))
                (cond
                  ((eq op :perm) (return-from lperm-reaches-perm-p t))
                  ((gethash nid visited) nil)
                  ((lperm-commutes-with-op-p cp op
                                             :lane-bits (getf n :lane-bits)
                                             :commutes (getf n :commutes))
                   (setf (gethash nid visited) t)
                   (push (cons nid cp) work))
                  (t
                   (multiple-value-bind (mode min-w zero-ok)
                       (lperm-op-commutation-info op (getf n :lane-bits) (getf n :commutes))
                     (declare (ignore zero-ok))
                     (when (and (eq mode :block-128) (eql min-w 128) (> (lperm-vec-bits cp) 128))
                       (multiple-value-bind (bp ilp) (lperm-factor-block cp 128)
                         (declare (ignore ilp))
                         (when (and bp
                                    (not (lperm-identity-p bp :src 0 :allow-undef nil))
                                    (lperm-commutes-with-op-p bp op
                                                              :lane-bits (getf n :lane-bits)
                                                              :commutes (getf n :commutes)))
                           (setf (gethash nid visited) t)
                           (push (cons nid bp) work))))))))))))
      nil))

  (defun lperm-fresh-id (prefix counter)
    (intern (format nil "~A-~D" prefix counter) :core))

  (defun lperm-track-pipeline (raw-nodes)
    "Optimize a declarative vector pipeline RAW-NODES by tracking, fusing, hoisting/sinking,
     const-folding, and cancelling lane permutations across commuting pure operations.
     Returns a plist (:nodes :before-perms :after-perms :eliminated :const-folded :verified)."
    (let* ((orig (mapcar #'lperm-normalize-node raw-nodes))
           (before (lperm-count-perms orig))
           (nodes (lperm-dce-nodes orig))
           (best-nodes nodes)
           (best-perms (lperm-count-perms nodes))
           (best-cf 0)
           (const-folded 0)
           (gen-seq 0)
           (changed t)
           (iter 0))
      (loop while (and changed (< iter 128)) do
        (setq changed nil)
        (incf iter)
        ;; Pass A: identity elimination, perm-perm fusion, perm-of-const folding
        (let ((next nil)
              (subst-ht (make-hash-table :test 'eq)))
          (labels ((resolve-id (x)
                     (loop for nxt = (gethash x subst-ht)
                           while nxt do (setq x nxt))
                     x)
                   (rewrite-args (node)
                     (let ((as (getf node :args)))
                       (if (and as (some (lambda (a) (gethash a subst-ht)) as))
                           (let ((c (copy-list node)))
                             (setf (getf c :args) (mapcar #'resolve-id as))
                             c)
                           node))))
            (dolist (raw-n nodes)
              (let ((n (rewrite-args raw-n)))
                (if (not (eq (getf n :op) :perm))
                    (push n next)
                    (let* ((id (getf n :id))
                           (args (getf n :args))
                           (p (getf n :perm))
                           (a0 (first args))
                           (a0-node (and a0 (or (lperm-node-by-id next a0)
                                                (lperm-node-by-id nodes a0)))))
                      (cond
                        ;; Identity perm on single source 0
                        ((and (= (length args) 1)
                              (lperm-identity-p p :src 0 :allow-undef nil))
                         (setf (gethash id subst-ht) a0)
                         (setq changed t))
                        ;; Perm of a :const -> fold into a static :const node
                        ((and (= (length args) 1)
                              a0-node
                              (eq (getf a0-node :op) :const)
                              (lperm-unary-p p)
                              (not (lperm-uses-undef-p p)))
                         (let* ((vbits (lperm-vec-bits p))
                                (base-p (or (getf a0-node :perm)
                                            (lperm-identity (lp-lane-bits p) (lperm-count p) 0)))
                                (folded (lperm-compose p base-p))
                                (new-const (list :id id
                                                 :op :const
                                                 :vec-bits vbits
                                                 :orig-const (or (getf a0-node :orig-const) (getf a0-node :id))
                                                 :tag (getf a0-node :tag)
                                                 :perm folded)))
                           (incf const-folded)
                           (push new-const next)
                           (setq changed t)))
                        ;; Unary perm of a unary perm -> fuse immediately
                        ((and (= (length args) 1)
                              a0-node
                              (eq (getf a0-node :op) :perm)
                              (= (length (getf a0-node :args)) 1))
                         (let* ((u (resolve-id (first (getf a0-node :args))))
                                (q (getf a0-node :perm))
                                (fused (lperm-compose p q)))
                           (if (lperm-identity-p fused :src 0 :allow-undef nil)
                               (progn
                                 (setf (gethash id subst-ht) u)
                                 (setq changed t))
                               (let ((new-n (copy-list n)))
                                 (setf (getf new-n :args) (list u)
                                       (getf new-n :perm) fused)
                                 (push new-n next)
                                 (setq changed t)))))
                        ;; Binary perm where one or both inputs are unary perms
                        ((and (= (length args) 2)
                              (let* ((n0 (or (lperm-node-by-id next (first args))
                                             (lperm-node-by-id nodes (first args))))
                                     (n1 (or (lperm-node-by-id next (second args))
                                             (lperm-node-by-id nodes (second args)))))
                                (or (and n0 (eq (getf n0 :op) :perm) (= (length (getf n0 :args)) 1))
                                    (and n1 (eq (getf n1 :op) :perm) (= (length (getf n1 :args)) 1)))))
                         (let* ((n0 (or (lperm-node-by-id next (first args))
                                        (lperm-node-by-id nodes (first args))))
                                (n1 (or (lperm-node-by-id next (second args))
                                        (lperm-node-by-id nodes (second args))))
                                (p0-p (and n0 (eq (getf n0 :op) :perm) (= (length (getf n0 :args)) 1)))
                                (p1-p (and n1 (eq (getf n1 :op) :perm) (= (length (getf n1 :args)) 1)))
                                (u0 (if p0-p (resolve-id (first (getf n0 :args))) (first args)))
                                (u1 (if p1-p (resolve-id (first (getf n1 :args))) (second args)))
                                (in0 (if p0-p
                                         (getf n0 :perm)
                                         (lperm-identity (lp-lane-bits p) (lperm-count p) 0)))
                                (in1 (lperm-remap-sources
                                      (if p1-p
                                          (getf n1 :perm)
                                          (lperm-identity (lp-lane-bits p) (lperm-count p) 0))
                                      '((0 . 1))))
                                (fused (lperm-compose p (list (cons 0 in0) (cons 1 in1)))))
                           (cond
                             ((eq u0 u1)
                              (let ((unary-f (lperm-remap-sources fused '((1 . 0)))))
                                (if (lperm-identity-p unary-f :src 0 :allow-undef nil)
                                    (progn
                                      (setf (gethash id subst-ht) u0)
                                      (setq changed t))
                                    (let ((new-n (copy-list n)))
                                      (setf (getf new-n :args) (list u0)
                                            (getf new-n :perm) unary-f)
                                      (push new-n next)
                                      (setq changed t)))))
                             (t
                              (let ((new-n (copy-list n)))
                                (setf (getf new-n :args) (list u0 u1)
                                      (getf new-n :perm) fused)
                                (push new-n next)
                                (setq changed t))))))
                        (t (push n next))))))))
          (setq nodes (lperm-dce-nodes (nreverse next))))

        ;; Pass B: forward-hoist common permutation across commuting pure ops (with const absorption)
        (unless changed
          (let ((rebuilt nil))
            (dolist (n nodes)
              (let ((op (getf n :op)))
                (if (or changed (member op '(:input :const :perm :output)))
                    (push n rebuilt)
                    (let* ((args (getf n :args))
                           (non-consts nil)
                           (consts nil)
                           (common-p nil)
                           (all-same t))
                      (dolist (a args)
                        (let ((an (lperm-node-by-id nodes a)))
                          (cond
                            ((and an (eq (getf an :op) :const))
                             (push (cons a an) consts))
                            ((and an (eq (getf an :op) :perm) (= (length (getf an :args)) 1))
                             (let ((ap (getf an :perm)))
                               (if (null common-p)
                                   (setq common-p ap)
                                   (unless (lperm-equal-p common-p ap)
                                     (setq all-same nil)))
                               (push (cons a an) non-consts)))
                            (t (setq all-same nil)))))
                      (let* ((comm-ok (and all-same common-p
                                           (> (length non-consts) 0)
                                           (lperm-commutes-with-op-p common-p op
                                                                     :lane-bits (getf n :lane-bits)
                                                                     :commutes (getf n :commutes))))
                             ;; If common-p does not directly commute (e.g. block-interleave o bswap128
                             ;; hitting a :block-128 op like :aesenc), factor common-p = B o L so the
                             ;; outer 128-bit block permutation B can hoist across the block op!
                             (factored-bp nil)
                             (factored-ilp nil))
                        (when (and all-same common-p (not comm-ok) (> (length non-consts) 0))
                          (multiple-value-bind (mode min-w zero-ok)
                              (lperm-op-commutation-info op (getf n :lane-bits) (getf n :commutes))
                            (declare (ignore zero-ok))
                            (when (and (eq mode :block-128) (eql min-w 128)
                                       (> (lperm-vec-bits common-p) 128))
                              (multiple-value-bind (bp ilp) (lperm-factor-block common-p 128)
                                (when (and bp ilp
                                           (not (lperm-identity-p bp :src 0 :allow-undef nil))
                                           (lperm-commutes-with-op-p bp op
                                                                     :lane-bits (getf n :lane-bits)
                                                                     :commutes (getf n :commutes))
                                           (lperm-reaches-perm-p nodes (getf n :id) bp))
                                  (setq factored-bp bp factored-ilp ilp))))))
                        (let* ((hoist-p (cond (comm-ok common-p)
                                              (factored-bp factored-bp)
                                              (t nil)))
                               (inv-p (and hoist-p (lperm-inverse hoist-p))))
                          (if (and hoist-p
                                   (or (null consts) inv-p)
                                   (or factored-bp
                                       (>= (length non-consts) 2)
                                       (lperm-reaches-perm-p nodes (getf n :id) hoist-p)))
                              (let* ((id (getf n :id))
                                     (inner-id (lperm-fresh-id "LPERM-HOIST" (incf gen-seq)))
                                     (new-args nil))
                                (dolist (a args)
                                  (let ((an (lperm-node-by-id nodes a)))
                                    (cond
                                      ((and an (eq (getf an :op) :perm))
                                       (if factored-ilp
                                           (let ((il-id (lperm-fresh-id "LPERM-IL" (incf gen-seq))))
                                             (push (list :id il-id
                                                         :op :perm
                                                         :args (list (first (getf an :args)))
                                                         :perm factored-ilp
                                                         :vec-bits (lperm-vec-bits factored-ilp))
                                                   rebuilt)
                                             (push il-id new-args))
                                           (push (first (getf an :args)) new-args)))
                                      ((and an (eq (getf an :op) :const))
                                       (let* ((cid (lperm-fresh-id "LPERM-CK" (incf gen-seq)))
                                              (base-p (or (getf an :perm)
                                                          (lperm-identity (lp-lane-bits inv-p)
                                                                          (lperm-count inv-p) 0)))
                                              (cperm (lperm-compose inv-p base-p))
                                              (cnode (list :id cid
                                                           :op :const
                                                           :vec-bits (lperm-vec-bits inv-p)
                                                           :orig-const (or (getf an :orig-const) (getf an :id))
                                                           :tag (getf an :tag)
                                                           :perm cperm)))
                                         (incf const-folded)
                                         (push cnode rebuilt)
                                         (push cid new-args)))
                                      (t (push a new-args)))))
                                (let ((inner (copy-list n)))
                                  (setf (getf inner :id) inner-id
                                        (getf inner :args) (nreverse new-args))
                                  (push inner rebuilt)
                                  (push (list :id id
                                              :op :perm
                                              :args (list inner-id)
                                              :perm hoist-p
                                              :vec-bits (lperm-vec-bits hoist-p))
                                        rebuilt)
                                  (setq changed t)))
                              (push n rebuilt))))))))
            (when changed
              (setq nodes (lperm-dce-nodes (nreverse rebuilt))))))

        ;; Pass C: backward-sink a sole-use :perm into a commuting op when all non-const inputs are :perm
        (unless changed
          (let ((uses (lperm-use-counts nodes))
                (rebuilt nil))
            (dolist (n nodes)
              (if (or changed
                      (not (eq (getf n :op) :perm))
                      (/= (length (getf n :args)) 1))
                  (push n rebuilt)
                  (let* ((zid (getf n :id))
                         (qp (getf n :perm))
                         (yid (first (getf n :args)))
                         (yn (lperm-node-by-id nodes yid)))
                    (if (and yn
                             (= (gethash yid uses 0) 1)
                             (not (member (getf yn :op) '(:input :const :perm :output)))
                             (lperm-commutes-with-op-p qp (getf yn :op)
                                                       :lane-bits (getf yn :lane-bits)
                                                       :commutes (getf yn :commutes))
                             (every (lambda (a)
                                      (let ((an (lperm-node-by-id nodes a)))
                                        (and an (or (eq (getf an :op) :const)
                                                    (and (eq (getf an :op) :perm)
                                                         (= (length (getf an :args)) 1))))))
                                    (getf yn :args)))
                        (let ((new-args nil))
                          (dolist (a (getf yn :args))
                            (let ((an (lperm-node-by-id nodes a)))
                              (if (eq (getf an :op) :const)
                                  (let* ((cid (lperm-fresh-id "LPERM-SK" (incf gen-seq)))
                                         (base-p (or (getf an :perm)
                                                     (lperm-identity (lp-lane-bits qp)
                                                                     (lperm-count qp) 0)))
                                         (cperm (lperm-compose qp base-p)))
                                    (incf const-folded)
                                    (push (list :id cid
                                                :op :const
                                                :vec-bits (lperm-vec-bits qp)
                                                :orig-const (or (getf an :orig-const) (getf an :id))
                                                :tag (getf an :tag)
                                                :perm cperm)
                                          rebuilt)
                                    (push cid new-args))
                                  (let* ((pid (lperm-fresh-id "LPERM-SP" (incf gen-seq)))
                                         (fused (lperm-compose qp (getf an :perm)))
                                         (u (first (getf an :args))))
                                    (if (lperm-identity-p fused :src 0 :allow-undef nil)
                                        (push u new-args)
                                        (progn
                                          (push (list :id pid
                                                      :op :perm
                                                      :args (list u)
                                                      :perm fused
                                                      :vec-bits (lperm-vec-bits fused))
                                                rebuilt)
                                          (push pid new-args)))))))
                          (let ((new-op (copy-list yn)))
                            (setf (getf new-op :id) zid
                                  (getf new-op :args) (nreverse new-args))
                            (push new-op rebuilt)
                            (setq changed t)))
                        (push n rebuilt)))))
            (when changed
              (setq nodes (lperm-dce-nodes (nreverse rebuilt))))))
        (let ((cur-perms (lperm-count-perms nodes)))
          (when (<= cur-perms best-perms)
            (setq best-perms cur-perms
                  best-nodes nodes
                  best-cf const-folded))))

      (let* ((after best-perms)
             (verified (lperm-pipeline-verify orig best-nodes)))
        (list :nodes best-nodes
              :before-perms before
              :after-perms after
              :eliminated (- before after)
              :const-folded best-cf
              :verified verified))))

  ;; ---- Symbolic pipeline equivalence verifier ----

  (defun lperm-sym-apply-perm (perm arg-vecs)
    (let* ((rp (lperm-refine perm 8))
           (v (lp-lanes rp))
           (n (length v))
           (out (make-array n)))
      (dotimes (i n out)
        (let ((e (svref v i)))
          (setf (svref out i)
                (case e
                  ((:zero :undef) e)
                  (t (svref (nth (car e) arg-vecs) (cdr e)))))))))

  (defun lperm-sym-intern (interner key)
    "Hash-cons KEY into a unique canonical integer ID in INTERNER = (ht . next-id)."
    (let* ((ht (car interner))
           (hit (gethash key ht)))
      (or hit
          (let ((id (incf (cdr interner))))
            (setf (gethash key ht) id)
            id))))

  (defun lperm-sym-eval-pipeline (raw-nodes &optional interner)
    "Symbolically evaluate RAW-NODES at 8-bit byte granularity using hash-consed DAG IDs
     -> alist ((output-id . byte-id-vec) ...). O(nodes * bytes) regardless of pipeline depth."
    (let ((nodes (mapcar #'lperm-normalize-node raw-nodes))
          (env (make-hash-table :test 'eq))
          (tab (or interner (cons (make-hash-table :test 'equal) 0)))
          (outs nil))
      (dolist (n nodes (nreverse outs))
        (let* ((id (getf n :id))
               (op (getf n :op))
               (vbits (lperm-node-vec-bits nodes n))
               (nbytes (floor vbits 8)))
          (case op
            (:input
              (let ((vec (make-array nbytes)))
                (dotimes (i nbytes)
                  (setf (svref vec i) (lperm-sym-intern tab (list :in id i))))
                (setf (gethash id env) vec)))
            (:const
              (let* ((orig-id (or (getf n :orig-const) id))
                     (base (make-array nbytes)))
                (dotimes (i nbytes)
                  (setf (svref base i) (lperm-sym-intern tab (list :const orig-id i))))
                (setf (gethash id env)
                      (if (getf n :perm)
                          (lperm-sym-apply-perm (getf n :perm) (list base))
                          base))))
            (:perm
              (let ((arg-vecs (mapcar (lambda (a) (gethash a env)) (getf n :args))))
                (setf (gethash id env) (lperm-sym-apply-perm (getf n :perm) arg-vecs))))
            (:output
              (let ((vec (gethash (first (getf n :args)) env)))
                (setf (gethash id env) vec)
                (push (cons id vec) outs)))
            (t
              (let ((arg-vecs (mapcar (lambda (a) (gethash a env)) (getf n :args))))
                (multiple-value-bind (mode min-w zero-ok)
                    (lperm-op-commutation-info op (getf n :lane-bits) (getf n :commutes))
                  (let ((out (make-array nbytes)))
                    (cond
                      ((eq mode :none)
                       (let* ((whole (mapcar (lambda (av) (coerce av 'list)) arg-vecs))
                              (op-id (lperm-sym-intern tab (list :op op whole))))
                         (dotimes (i nbytes)
                           (setf (svref out i) (lperm-sym-intern tab (list :byte op-id i))))))
                      ((= min-w 8)
                       (dotimes (i nbytes)
                         (let ((elems (mapcar (lambda (av) (svref av i)) arg-vecs)))
                           (setf (svref out i)
                                 (if (and zero-ok (every (lambda (x) (eq x :zero)) elems))
                                     :zero
                                     (lperm-sym-intern tab (cons op elems)))))))
                      (t
                       (let* ((chunk-bytes (floor min-w 8))
                              (nchunks (floor nbytes chunk-bytes)))
                         (dotimes (c nchunks)
                           (let* ((base (* c chunk-bytes))
                                  (chunks (mapcar (lambda (av)
                                                    (loop for k below chunk-bytes
                                                          collect (svref av (+ base k))))
                                                  arg-vecs))
                                  (all-z (and zero-ok
                                              (every (lambda (ch)
                                                       (every (lambda (x) (eq x :zero)) ch))
                                                     chunks)))
                                  (cid (unless all-z
                                         (lperm-sym-intern tab (list :chunk op min-w chunks)))))
                             (dotimes (k chunk-bytes)
                               (setf (svref out (+ base k))
                                     (if all-z
                                         :zero
                                         (lperm-sym-intern tab (list :cbyte cid k))))))))))
                    (setf (gethash id env) out))))))))))

  (defun lperm-pipeline-verify (orig-nodes opt-nodes)
    "Verify that OPT-NODES computes the exact same symbolic byte expressions at every :output as ORIG-NODES."
    (let* ((tab (cons (make-hash-table :test 'equal) 0))
           (e1 (lperm-sym-eval-pipeline orig-nodes tab))
           (e2 (lperm-sym-eval-pipeline opt-nodes tab)))
      (and (= (length e1) (length e2))
           (every (lambda (p1 p2)
                    (and (eq (car p1) (car p2))
                         (equalp (cdr p1) (cdr p2))))
                  e1 e2))))

  ;; ---- 4. Cost-guided minimal-depth lane-permutation synthesizer ----

  (defun lperm-prim-cost (prim model)
    "Resolve (values cost lat uops port-class) for primitive descriptor PRIM on optional MODEL."
    (let* ((pcls (getf prim :port-class :vec-shuffle))
           (mop (and model (find-model model nil) (model-port-op model pcls)))
           (base-lat (or (getf prim :lat) (and mop (getf mop :lat)) 1.0d0))
           (base-rtp (or (getf prim :rtp) (and mop (getf mop :rtp)) 1.0d0))
           (base-uops (or (getf prim :uops) (and mop (getf mop :uops)) 1))
           (explicit-cost (getf prim :cost))
           (cost (if explicit-cost
                     (float explicit-cost 1.0d0)
                     (+ (* 0.5d0 (float base-lat 1.0d0)) (float base-rtp 1.0d0)))))
      (values cost (float base-lat 1.0d0) base-uops pcls)))

  (defun lperm-make-profile (vec-bits primitives &key model name)
    "Construct an arch-neutral capability profile for VEC-BITS vectors."
    (list :name (or name :custom)
          :vec-bits vec-bits
          :model model
          :primitives primitives))

  (defun lperm-profile-narrow-128 (&key model)
    "128-bit single-lane vector capability profile (all permutations are in-lane)."
    (lperm-make-profile
     128
     (list (list :name :zero-mask :kind :zero-mask :min-lane-bits 8 :cost 0.8d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :blend :kind :blend :min-lane-bits 8 :cost 1.0d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :bitwise-or :kind :bitwise-or :cost 0.5d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :broadcast :kind :broadcast :min-lane-bits 8 :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :rotate :kind :rotate :lane-bits '(8 16 32 64) :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :unpack :kind :unpack :lane-bits '(8 16 32 64) :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :zip :kind :zip :lane-bits '(8 16 32 64) :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :unzip :kind :unzip :lane-bits '(8 16 32 64) :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :in-lane-byte-perm :kind :in-lane-perm :block-bits 128 :min-lane-bits 8
                 :zero-capable t :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle))
     :model model :name :narrow-128))

  (defun lperm-profile-split-256 (&key model)
    "256-bit split-128b capability profile: cheap in-128b byte shuffles/blends/unpacks,
     expensive 128b/64b cross-lane permutes, NO single-step cross-lane byte permute."
    (lperm-make-profile
     256
     (list (list :name :zero-mask :kind :zero-mask :min-lane-bits 8 :cost 0.8d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :blend-32 :kind :blend :min-lane-bits 32 :cost 0.8d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :blend-8 :kind :blend :min-lane-bits 8 :cost 1.2d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :bitwise-or :kind :bitwise-or :cost 0.5d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :broadcast-in128 :kind :broadcast :min-lane-bits 8 :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :broadcast-full :kind :broadcast :min-lane-bits 32 :block-bits 256 :cost 2.8d0 :lat 3.0d0 :port-class :vec-shuffle)
           (list :name :rotate-in128 :kind :rotate :lane-bits '(8 16 32 64) :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :unpack-in128 :kind :unpack :lane-bits '(8 16 32 64) :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :in-lane-byte-perm :kind :in-lane-perm :block-bits 128 :min-lane-bits 8
                 :zero-capable t :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :block-perm-128 :kind :block-perm :block-bits 128 :two-src t
                 :zero-capable t :cost 3.0d0 :lat 3.0d0 :port-class :vec-shuffle)
           (list :name :cross-lane-32-perm :kind :cross-lane-perm :min-lane-bits 32
                 :zero-capable nil :cost 3.2d0 :lat 3.0d0 :port-class :vec-shuffle))
     :model model :name :split-256))

  (defun lperm-profile-wide-512 (&key model)
    "512-bit full cross-lane capability profile: cheap in-128b byte shuffle, native cross-lane
     32b/64b/128b permutes, native cross-lane byte permute, and 2-source cross-lane permute."
    (lperm-make-profile
     512
     (list (list :name :zero-mask :kind :zero-mask :min-lane-bits 8 :cost 0.8d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :blend-32 :kind :blend :min-lane-bits 32 :cost 0.8d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :blend-8 :kind :blend :min-lane-bits 8 :cost 1.0d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :bitwise-or :kind :bitwise-or :cost 0.5d0 :lat 1.0d0 :port-class :vec-alu)
           (list :name :broadcast-full :kind :broadcast :min-lane-bits 8 :block-bits 512 :cost 2.0d0 :lat 3.0d0 :port-class :vec-shuffle)
           (list :name :rotate-in128 :kind :rotate :lane-bits '(8 16 32 64) :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :unpack-in128 :kind :unpack :lane-bits '(8 16 32 64) :block-bits 128 :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :in-lane-byte-perm :kind :in-lane-perm :block-bits 128 :min-lane-bits 8
                 :zero-capable t :cost 1.0d0 :lat 1.0d0 :port-class :vec-shuffle)
           (list :name :block-perm-128 :kind :block-perm :block-bits 128 :two-src t
                 :zero-capable t :cost 2.5d0 :lat 3.0d0 :port-class :vec-shuffle)
           (list :name :cross-lane-32-perm :kind :cross-lane-perm :min-lane-bits 32
                 :zero-capable t :cost 2.8d0 :lat 3.0d0 :port-class :vec-shuffle)
           (list :name :cross-lane-byte-perm :kind :cross-lane-perm :min-lane-bits 8
                 :zero-capable t :cost 3.5d0 :lat 3.0d0 :port-class :vec-shuffle)
           (list :name :two-src-byte-perm :kind :two-src-perm :min-lane-bits 8
                 :zero-capable t :cost 4.5d0 :lat 4.0d0 :port-class :vec-shuffle))
     :model model :name :wide-512))

  (defun lperm-sequence-cost (steps profile &optional model)
    "Compute (values total-cost total-lat port-cycles total-uops) for synthesized STEPS."
    (let* ((eff-model (or model (getf profile :model)))
           (cost 0.0d0)
           (lat 0.0d0)
           (uops 0)
           (port-counts nil))
      (dolist (st steps)
        (let ((c (float (getf st :cost 1.0d0) 1.0d0))
              (l (float (getf st :lat 1.0d0) 1.0d0))
              (u (or (getf st :uops) 1))
              (cls (getf st :port-class :vec-shuffle)))
          (incf cost c)
          (incf lat l)
          (incf uops u)
          (let ((hit (assoc cls port-counts)))
            (if hit (incf (cdr hit)) (push (cons cls 1) port-counts)))))
      (let* ((pcyc (if (and eff-model port-counts (find-model eff-model nil)
                            (model-prop eff-model :ports))
                       (let ((reqs (mapcar (lambda (p) (list (car p) (cdr p))) port-counts)))
                         (or (port-bottleneck-cycles eff-model reqs) 0.0d0))
                       0.0d0))
             ;; Small step-count tie-breaker + port pressure contribution when a CPU model is active
             (total (+ cost (* 0.01d0 (length steps)) (* 0.25d0 pcyc))))
        (values total lat pcyc uops))))

  (defun lperm-eval-plan (steps vec-bits &key (lane-bits 8))
    "Symbolically execute synthesized STEPS from (:src0, :src1) -> resulting LPERM."
    (let* ((cnt (floor vec-bits lane-bits))
           (env (list (cons :src0 (lperm-identity lane-bits cnt 0))
                      (cons :src1 (lperm-identity lane-bits cnt 1))))
           (last-val (cdr (assoc :src0 env))))
      (dolist (st steps last-val)
        (let* ((in-keys (getf st :inputs))
               (in-perms (mapcar (lambda (k)
                                   (let ((hit (assoc k env)))
                                     (unless hit
                                       (error "lperm-eval-plan: unknown input ~S" k))
                                     (cdr hit)))
                                 in-keys))
               (sp (getf st :perm))
               (val (cond
                      ((eq (getf st :kind) :bitwise-or)
                       ;; Combine two disjointly-zeroed vectors: non-:zero wins over :zero
                       (multiple-value-bind (ra rb) (lperm-align-pair (first in-perms) (second in-perms))
                         (let* ((va (lp-lanes ra))
                                (vb (lp-lanes rb))
                                (n (length va))
                                (out (make-array n)))
                           (dotimes (i n (make-lperm :lane-bits (lp-lane-bits ra) :lanes out))
                             (let ((ea (svref va i))
                                   (eb (svref vb i)))
                               (setf (svref out i)
                                     (cond
                                       ((eq ea :zero) eb)
                                       ((eq eb :zero) ea)
                                       ((lperm-entry-equal-p ea eb) ea)
                                       (t :undef))))))))
                      (t (apply #'lperm-compose sp in-perms)))))
          (push (cons (getf st :out) val) env)
          (setq last-val val)))))

  ;; ---- Single-primitive matching ----

  (defun lperm-prim-lane-widths (prim vec-bits)
    (let ((ws (getf prim :lane-bits))
          (min-w (getf prim :min-lane-bits 8)))
      (cond
        ((consp ws) (remove-if (lambda (w) (> w vec-bits)) ws))
        (t (loop for w in '(8 16 32 64 128)
                 when (and (>= w min-w) (<= w vec-bits)) collect w)))))

  (defun lperm-make-step (prim inputs perm out-key model &optional detail)
    (multiple-value-bind (cost lat uops pcls) (lperm-prim-cost prim model)
      (list :op (getf prim :name)
            :kind (getf prim :kind)
            :inputs inputs
            :out out-key
            :perm perm
            :detail detail
            :cost cost
            :lat lat
            :uops uops
            :port-class pcls)))

  (defun lperm-match-zero-mask (target prim src0-key src1-key out-key model)
    (let ((srcs (lperm-sources target))
          (min-w (getf prim :min-lane-bits 8)))
      (when (and (<= (length srcs) 1)
                 (lperm-aligned-to-p target min-w))
        (let* ((s (or (first srcs) 0))
               (v (lp-lanes target))
               (n (length v))
               (mask 0))
          (dotimes (i n
                      (lperm-make-step prim
                                       (list (if (= s 0) src0-key src1-key))
                                       (lperm-zero-mask (lp-lane-bits target) n mask 0)
                                       out-key model (list :mask mask)))
            (let ((e (svref v i)))
              (cond
                ((or (eq e :zero) (eq e :undef)) nil)
                ((and (consp e) (= (car e) s) (= (cdr e) i))
                 (setq mask (logior mask (ash 1 i))))
                (t (return nil)))))))))

  (defun lperm-match-blend (target prim src0-key src1-key out-key model)
    (let ((srcs (lperm-sources target))
          (min-w (getf prim :min-lane-bits 8)))
      (when (and (not (lperm-uses-zero-p target))
                 (every (lambda (s) (or (= s 0) (= s 1))) srcs)
                 (lperm-aligned-to-p target min-w))
        (let* ((v (lp-lanes target))
               (n (length v))
               (mask 0))
          (dotimes (i n
                      (lperm-make-step prim
                                       (list src0-key src1-key)
                                       (lperm-blend (lp-lane-bits target) n mask 0 1)
                                       out-key model (list :mask mask)))
            (let ((e (svref v i)))
              (cond
                ((eq e :undef) nil)
                ((and (consp e) (= (cdr e) i))
                 (when (= (car e) 1)
                   (setq mask (logior mask (ash 1 i)))))
                (t (return nil)))))))))

  (defun lperm-match-broadcast (target prim src0-key src1-key out-key model)
    (let* ((vbits (lperm-vec-bits target))
           (blk (or (getf prim :block-bits) vbits))
           (min-w (getf prim :min-lane-bits 8))
           (srcs (lperm-sources target)))
      (when (and (= (length srcs) 1)
                 (not (lperm-uses-zero-p target))
                 (zerop (mod vbits blk)))
        (let ((s (first srcs)))
          (dolist (w (lperm-prim-lane-widths prim (min blk vbits)))
            (when (and (>= w min-w) (lperm-aligned-to-p target w))
              (let* ((rt (if (< (lp-lane-bits target) w)
                             (lperm-coarsen target w)
                             (lperm-refine target w)))
                     (v (lp-lanes rt))
                     (n (length v))
                     (b-lanes (floor blk w))
                     (nblocks (floor n b-lanes))
                     (ok t)
                     (built (make-array n)))
                (when (= (lp-lane-bits rt) w)
                  (dotimes (b nblocks)
                    (let ((base (* b b-lanes))
                          (chosen nil))
                      (dotimes (k b-lanes)
                        (let ((e (svref v (+ base k))))
                          (unless (eq e :undef)
                            (let ((idx (cdr e)))
                              (when (and (< blk vbits)
                                         (/= (floor idx b-lanes) b))
                                (setq ok nil))
                              (if (null chosen)
                                  (setq chosen idx)
                                  (unless (= chosen idx) (setq ok nil)))))))
                      (let ((fill (or chosen base)))
                        (dotimes (k b-lanes)
                          (setf (svref built (+ base k)) (cons 0 fill))))))
                  (when ok
                    (return-from lperm-match-broadcast
                      (lperm-make-step prim
                                       (list (if (= s 0) src0-key src1-key))
                                       (lperm-make w built)
                                       out-key model (list :lane-bits w))))))))))))

  (defun lperm-match-rotate (target prim src0-key src1-key out-key model)
    (let* ((vbits (lperm-vec-bits target))
           (blk (or (getf prim :block-bits) vbits))
           (srcs (lperm-sources target)))
      (when (and (= (length srcs) 1)
                 (not (lperm-uses-zero-p target))
                 (zerop (mod vbits blk)))
        (let ((s (first srcs)))
          (dolist (w (lperm-prim-lane-widths prim (min blk vbits)))
            (when (and (zerop (mod blk w)) (lperm-aligned-to-p target w))
              (let* ((rt (if (< (lp-lane-bits target) w)
                             (lperm-coarsen target w)
                             (lperm-refine target w)))
                     (v (lp-lanes rt))
                     (n (length v))
                     (b-lanes (floor blk w))
                     (nblocks (floor n b-lanes))
                     (shift nil)
                     (ok t))
                (when (= (lp-lane-bits rt) w)
                  (dotimes (b nblocks)
                    (let ((base (* b b-lanes)))
                      (dotimes (k b-lanes)
                        (let ((e (svref v (+ base k))))
                          (unless (eq e :undef)
                            (if (/= (floor (cdr e) b-lanes) b)
                                (setq ok nil)
                                (let ((d (mod (- (mod (cdr e) b-lanes) k) b-lanes)))
                                  (if (null shift)
                                      (setq shift d)
                                      (unless (= shift d) (setq ok nil))))))))))
                  (when (and ok shift)
                    (let ((built (make-array n)))
                      (dotimes (b nblocks)
                        (let ((base (* b b-lanes)))
                          (dotimes (k b-lanes)
                            (setf (svref built (+ base k))
                                  (cons 0 (+ base (mod (+ k shift) b-lanes)))))))
                      (return-from lperm-match-rotate
                        (lperm-make-step prim
                                         (list (if (= s 0) src0-key src1-key))
                                         (lperm-make w built)
                                         out-key model (list :lane-bits w :shift shift)))))))))))))

  (defun lperm-match-structured-2src (target prim src0-key src1-key out-key model)
    "Match :unpack, :zip, or :unzip across all supported lane widths and input pairings."
    (let* ((kind (getf prim :kind))
           (vbits (lperm-vec-bits target))
           (blk (or (getf prim :block-bits) vbits))
           (srcs (lperm-sources target)))
      (when (and (not (lperm-uses-zero-p target))
                 (every (lambda (s) (or (= s 0) (= s 1))) srcs))
        (let ((pairings (cond
                          ((equal srcs '(0)) (list (list 0 0 src0-key src0-key)))
                          ((equal srcs '(1)) (list (list 1 1 src1-key src1-key)))
                          (t (list (list 0 1 src0-key src1-key)
                                   (list 1 0 src1-key src0-key))))))
          (dolist (w (lperm-prim-lane-widths prim (floor blk 2)))
            (let ((cnt (floor vbits w)))
              (when (and (>= cnt 2) (evenp cnt) (zerop (mod blk (* 2 w))))
                (dolist (pair pairings)
                  (let ((s0 (first pair)) (s1 (second pair))
                        (k0 (third pair)) (k1 (fourth pair)))
                    (dolist (variant (ecase kind
                                       (:unpack '(:lo :hi))
                                       (:zip '(:lo :hi))
                                       (:unzip '(:even :odd))))
                      (let* ((cand-for-check
                              (ecase kind
                                (:unpack (if (eq variant :lo)
                                             (lperm-unpack-lo w cnt :block-bits blk :src0 s0 :src1 s1)
                                             (lperm-unpack-hi w cnt :block-bits blk :src0 s0 :src1 s1)))
                                (:zip (lperm-zip w cnt :part variant :src0 s0 :src1 s1))
                                (:unzip (lperm-unzip w cnt :part variant :src0 s0 :src1 s1)))))
                        (when (lperm-satisfies-p cand-for-check target)
                          (let ((step-perm
                                 (ecase kind
                                   (:unpack (if (eq variant :lo)
                                                (lperm-unpack-lo w cnt :block-bits blk :src0 0 :src1 1)
                                                (lperm-unpack-hi w cnt :block-bits blk :src0 0 :src1 1)))
                                   (:zip (lperm-zip w cnt :part variant :src0 0 :src1 1))
                                   (:unzip (lperm-unzip w cnt :part variant :src0 0 :src1 1)))))
                            (return-from lperm-match-structured-2src
                              (lperm-make-step prim (list k0 k1) step-perm out-key model
                                               (list :lane-bits w :variant variant))))))))))))))))

  (defun lperm-concrete-step-perm (target)
    "Replace :undef lanes in TARGET with :zero (or (0 . i) if no zeros) for concrete execution."
    (let* ((v (lp-lanes target))
           (n (length v))
           (out (make-array n)))
      (dotimes (i n (make-lperm :lane-bits (lp-lane-bits target) :lanes out))
        (let ((e (svref v i)))
          (setf (svref out i) (if (eq e :undef) (cons 0 i) e))))))

  (defun lperm-concrete-block-perm (target block-bits)
    "Extract the exact block-level LPERM for a block-aligned TARGET."
    (let* ((rp (if (> (lp-lane-bits target) block-bits)
                   (lperm-refine target block-bits)
                   target))
           (b-lanes (floor block-bits (lp-lane-bits rp)))
           (nblocks (floor (length (lp-lanes rp)) b-lanes))
           (v (lp-lanes rp))
           (order (make-array nblocks :initial-element (cons 0 0))))
      (dotimes (b nblocks (lperm-block-perm (lp-lane-bits rp) (length v) block-bits order 0))
        (let ((base (* b b-lanes))
              (spec (cons 0 b)))
          (dotimes (k b-lanes)
            (let ((e (svref v (+ base k))))
              (cond
                ((eq e :zero) (setq spec :zero) (return))
                ((consp e)
                 (setq spec (cons (car e) (floor (cdr e) b-lanes)))
                 (return)))))
          (setf (svref order b) spec)))))

  (defun lperm-match-1-step (target profile &key (src0-key :src0) (src1-key :src1) (out-key :t0) model)
    "Find the lowest-cost single primitive in PROFILE satisfying TARGET -> step plist or NIL."
    (let ((best nil)
          (best-cost nil)
          (eff-model (or model (getf profile :model)))
          (srcs (lperm-sources target))
          (has-zero (lperm-uses-zero-p target)))
      (dolist (prim (getf profile :primitives))
        (let* ((kind (getf prim :kind))
               (step
                (case kind
                  (:zero-mask
                   (lperm-match-zero-mask target prim src0-key src1-key out-key eff-model))
                  (:blend
                   (lperm-match-blend target prim src0-key src1-key out-key eff-model))
                  (:broadcast
                   (lperm-match-broadcast target prim src0-key src1-key out-key eff-model))
                  (:rotate
                   (lperm-match-rotate target prim src0-key src1-key out-key eff-model))
                  ((:unpack :zip :unzip)
                   (lperm-match-structured-2src target prim src0-key src1-key out-key eff-model))
                  (:block-perm
                   (let ((blk (getf prim :block-bits 128))
                         (two (getf prim :two-src))
                         (zc (getf prim :zero-capable)))
                     (when (and (lperm-block-aligned-p target blk)
                                (or (not has-zero) zc)
                                (<= (length srcs) (if two 2 1))
                                (every (lambda (s) (or (= s 0) (= s 1))) srcs))
                       (let ((bp (lperm-concrete-block-perm target blk)))
                         (if (and (<= (length srcs) 1) (not (and (= (length srcs) 1) (= (first srcs) 1) two)))
                             (let ((s (or (first srcs) 0)))
                               (lperm-make-step prim
                                                (list (if (= s 0) src0-key src1-key))
                                                (lperm-remap-sources bp (list (cons s 0)))
                                                out-key eff-model (list :block-bits blk)))
                             (lperm-make-step prim (list src0-key src1-key) bp out-key eff-model
                                              (list :block-bits blk)))))))
                  (:in-lane-perm
                   (let ((blk (getf prim :block-bits 128))
                         (min-w (getf prim :min-lane-bits 8))
                         (zc (getf prim :zero-capable)))
                     (when (and (<= (length srcs) 1)
                                (or (not has-zero) zc)
                                (lperm-in-block-p target blk)
                                (lperm-aligned-to-p target min-w))
                       (let* ((s (or (first srcs) 0))
                              (cp (lperm-remap-sources (lperm-concrete-step-perm target)
                                                       (list (cons s 0)))))
                         (lperm-make-step prim
                                          (list (if (= s 0) src0-key src1-key))
                                          cp out-key eff-model (list :block-bits blk))))))
                  (:in-lane-two-src-perm
                   (let ((blk (getf prim :block-bits 128))
                         (min-w (getf prim :min-lane-bits 8))
                         (zc (getf prim :zero-capable)))
                     (when (and (<= (length srcs) 2)
                                (every (lambda (s) (or (= s 0) (= s 1))) srcs)
                                (or (not has-zero) zc)
                                (lperm-in-block-p target blk)
                                (lperm-aligned-to-p target min-w))
                       (lperm-make-step prim (list src0-key src1-key)
                                        (lperm-concrete-step-perm target)
                                        out-key eff-model (list :block-bits blk)))))
                  (:cross-lane-perm
                   (let ((min-w (getf prim :min-lane-bits 8))
                         (zc (getf prim :zero-capable)))
                     (when (and (<= (length srcs) 1)
                                (or (not has-zero) zc)
                                (lperm-aligned-to-p target min-w))
                       (let* ((s (or (first srcs) 0))
                              (cp (lperm-remap-sources (lperm-concrete-step-perm target)
                                                       (list (cons s 0)))))
                         (lperm-make-step prim
                                          (list (if (= s 0) src0-key src1-key))
                                          cp out-key eff-model (list :min-lane-bits min-w))))))
                  (:two-src-perm
                   (let ((min-w (getf prim :min-lane-bits 8))
                         (zc (getf prim :zero-capable)))
                     (when (and (<= (length srcs) 2)
                                (every (lambda (s) (or (= s 0) (= s 1))) srcs)
                                (or (not has-zero) zc)
                                (lperm-aligned-to-p target min-w))
                       (lperm-make-step prim (list src0-key src1-key)
                                        (lperm-concrete-step-perm target)
                                        out-key eff-model (list :min-lane-bits min-w)))))
                  (otherwise nil))))
          (when step
            (let ((c (lperm-sequence-cost (list step) profile eff-model)))
              (when (or (null best) (< c (- best-cost +lperm-eps+)))
                (setq best step best-cost c))))))
      best))

  ;; ---- Multi-step factorized & meet-in-the-middle synthesis ----

  (defun lperm-split-by-predicate (target pred fill-mode)
    "Partition TARGET into (values part-a part-b). Lanes where (funcall PRED i entry) is true go to
     PART-A (with FILL-MODE :undef or :zero in PART-B), else to PART-B."
    (let* ((v (lp-lanes target))
           (n (length v))
           (w (lp-lane-bits target))
           (va (make-array n :initial-element fill-mode))
           (vb (make-array n :initial-element fill-mode))
           (mask 0))
      (dotimes (i n (values (make-lperm :lane-bits w :lanes va)
                            (make-lperm :lane-bits w :lanes vb)
                            mask))
        (let ((e (svref v i)))
          (cond
            ((eq e :undef)
             (setf (svref va i) :undef (svref vb i) :undef))
            ((eq e :zero)
             (setf (svref va i) :zero (svref vb i) :zero))
            ((funcall pred i e)
             (setf (svref va i) e))
            (t
             (setf (svref vb i) e)
             (setq mask (logior mask (ash 1 i)))))))))

  (defun lperm-synth-block-then-inlane (target profile model &key (src0-key :src0) (src1-key :src1) (t-prefix "T"))
    "Try 2-step decomposition: BlockPerm followed by InLanePerm (when each output block reads <= 1 source block)."
    (let ((candidates nil)
          (vbits (lperm-vec-bits target))
          (w (lp-lane-bits target)))
      (dolist (prim (getf profile :primitives))
        (when (eq (getf prim :kind) :block-perm)
          (let ((blk (getf prim :block-bits 128)))
            (when (and (< blk vbits) (zerop (mod vbits blk)) (zerop (mod blk w)))
              (let* ((bsrcs (lperm-block-sources target blk))
                     (nblocks (length bsrcs))
                     (b-lanes (floor blk w)))
                (when (every (lambda (bs) (<= (length bs) 1)) (coerce bsrcs 'list))
                  (let* ((order (make-array nblocks))
                         (il-vec (make-array (lperm-count target)))
                         (tv (lp-lanes target)))
                    (dotimes (b nblocks)
                      (let ((bs (svref bsrcs b))
                            (base (* b b-lanes)))
                        (setf (svref order b) (if bs (first bs) (cons 0 b)))
                        (dotimes (k b-lanes)
                          (let ((e (svref tv (+ base k))))
                            (setf (svref il-vec (+ base k))
                                  (if (consp e)
                                      (cons 0 (+ base (mod (cdr e) b-lanes)))
                                      e))))))
                    (let* ((bp-target (lperm-block-perm w (lperm-count target) blk order 0))
                           (il-target (make-lperm :lane-bits w :lanes il-vec))
                           (k0 (intern (format nil "~A0" t-prefix) :keyword))
                           (k1 (intern (format nil "~A1" t-prefix) :keyword))
                           (s1 (lperm-match-1-step bp-target profile
                                                   :src0-key src0-key :src1-key src1-key
                                                   :out-key k0 :model model))
                           (s2 (and s1 (lperm-match-1-step il-target profile
                                                           :src0-key k0 :src1-key k0
                                                           :out-key k1 :model model))))
                      (when (and s1 s2)
                        (push (list s1 s2) candidates))))))))))
      candidates))

  (defun lperm-bijective-seeds (target profile model)
    "Compact set of relevant bijective 1-step permutations for meet-in-the-middle synthesis."
    (let ((seeds nil)
          (vbits (lperm-vec-bits target))
          (w (lp-lane-bits target))
          (cnt (lperm-count target)))
      ;; 1. Block-perm swaps and rotations for block sizes present in profile
      (dolist (prim (getf profile :primitives))
        (when (eq (getf prim :kind) :block-perm)
          (let* ((blk (getf prim :block-bits 128))
                 (nblocks (floor vbits blk)))
            (when (and (< blk vbits) (zerop (mod vbits blk)) (zerop (mod blk w)))
              ;; Cyclic block rotations & adjacent swaps & full reverse
              (let ((orders nil))
                (loop for sh from 1 below nblocks do
                  (push (loop for b below nblocks collect (mod (+ b sh) nblocks)) orders))
                (push (loop for b below nblocks collect (- nblocks 1 b)) orders)
                (when (= nblocks 4)
                  (push '(0 2 1 3) orders)
                  (push '(1 0 3 2) orders)
                  (push '(2 3 0 1) orders))
                (dolist (ord (remove-duplicates orders :test #'equal))
                  (let* ((bp (lperm-block-perm w cnt blk ord 0))
                         (st (lperm-match-1-step bp profile :out-key :t0 :model model)))
                    (when st (push st seeds)))))))))
      ;; 2. Full-vector rotations (up to 4 most-frequent displacement shifts from target)
      (let ((has-full-rot (find-if (lambda (p)
                                     (and (eq (getf p :kind) :rotate)
                                          (= (or (getf p :block-bits) vbits) vbits)))
                                   (getf profile :primitives))))
        (when has-full-rot
          (let ((shifts nil)
                (tv (lp-lanes target)))
            (dotimes (i cnt)
              (let ((e (svref tv i)))
                (when (and (consp e) (= (car e) 0))
                  (let ((d (mod (- (cdr e) i) cnt)))
                    (when (> d 0)
                      (let ((hit (assoc d shifts)))
                        (if hit (incf (cdr hit)) (push (cons d 1) shifts))))))))
            (setq shifts (sort shifts #'> :key #'cdr))
            (dolist (pair (subseq shifts 0 (min 4 (length shifts))))
              (let* ((rp (lperm-rotate w cnt (car pair) 0))
                     (st (lperm-match-1-step rp profile :out-key :t0 :model model)))
                (when st (push st seeds)))))))
      seeds))

  (defun lperm-synth-combine-parts (part-a part-b blend-mask profile model max-sub-steps)
    "Synthesize PART-A and PART-B (with <= MAX-SUB-STEPS each, total <= 3 or 4) and combine via
     :blend or :bitwise-or."
    (let ((candidates nil)
          (w (lp-lane-bits part-a))
          (cnt (lperm-count part-a)))
      (dolist (comb-kind '(:blend :bitwise-or))
        (let ((cprims (remove-if-not (lambda (p) (eq (getf p :kind) comb-kind))
                                     (getf profile :primitives))))
          (when cprims
            (dolist (cprim cprims)
              (let ((ok-comb (or (eq comb-kind :bitwise-or)
                                 (lperm-aligned-to-p (lperm-blend w cnt blend-mask 0 1)
                                                     (getf cprim :min-lane-bits 8)))))
                (when ok-comb
                  ;; For :bitwise-or, convert :undef in part-a / part-b to :zero so OR is exact
                  (let* ((pa (if (eq comb-kind :bitwise-or)
                                 (let ((va (lp-lanes part-a)) (o (make-array cnt)))
                                   (dotimes (i cnt (make-lperm :lane-bits w :lanes o))
                                     (setf (svref o i) (if (eq (svref va i) :undef) :zero (svref va i)))))
                                 part-a))
                         (pb (if (eq comb-kind :bitwise-or)
                                 (let ((vb (lp-lanes part-b)) (o (make-array cnt)))
                                   (dotimes (i cnt (make-lperm :lane-bits w :lanes o))
                                     (setf (svref o i) (if (eq (svref vb i) :undef) :zero (svref vb i)))))
                                 part-b))
                         ;; Solve PA (0, 1, or 2 steps)
                         (pa-plans
                          (cond
                            ((and (eq comb-kind :blend) (lperm-identity-p pa :src 0 :allow-undef t))
                             (list (cons :src0 nil)))
                            ((and (eq comb-kind :blend) (lperm-identity-p pa :src 1 :allow-undef t))
                             (list (cons :src1 nil)))
                            (t
                             (let ((res nil)
                                   (s1 (lperm-match-1-step pa profile :out-key :ta0 :model model)))
                               (when s1 (push (cons :ta0 (list s1)) res))
                               (when (>= max-sub-steps 2)
                                 (dolist (p2 (lperm-synth-block-then-inlane pa profile model :t-prefix "TA"))
                                   (push (cons (getf (car (last p2)) :out) p2) res)))
                               res))))
                         ;; Solve PB (0, 1, or 2 steps)
                         (pb-plans
                          (cond
                            ((and (eq comb-kind :blend) (lperm-identity-p pb :src 0 :allow-undef t))
                             (list (cons :src0 nil)))
                            ((and (eq comb-kind :blend) (lperm-identity-p pb :src 1 :allow-undef t))
                             (list (cons :src1 nil)))
                            (t
                             (let ((res nil)
                                   (s1 (lperm-match-1-step pb profile :out-key :tb0 :model model)))
                               (when s1 (push (cons :tb0 (list s1)) res))
                               (when (>= max-sub-steps 2)
                                 (dolist (p2 (lperm-synth-block-then-inlane pb profile model :t-prefix "TB"))
                                   (push (cons (getf (car (last p2)) :out) p2) res)))
                               res)))))
                    (dolist (a-plan pa-plans)
                      (dolist (b-plan pb-plans)
                        (let* ((ka (car a-plan)) (sa (cdr a-plan))
                               (kb (car b-plan)) (sb (cdr b-plan))
                               (comb-step
                                (if (eq comb-kind :blend)
                                    (lperm-make-step cprim (list ka kb)
                                                     (lperm-blend w cnt blend-mask 0 1)
                                                     :tout model (list :mask blend-mask))
                                    (lperm-make-step cprim (list ka kb)
                                                     (lperm-identity w cnt 0)
                                                     :tout model :disjoint-or)))
                               (full (append sa sb (list comb-step))))
                          (when (<= (length full) (+ 1 (* 2 max-sub-steps)))
                            (push full candidates))))))))))))
      candidates))

  (defun lperm-synthesize (target profile &key (max-steps 3) model)
    "Synthesize a minimum-cost verified sequence of <= MAX-STEPS primitives from PROFILE
     implementing TARGET.
     Returns a plist (:found t/nil :steps list :cost double :latency double
                      :port-cycles double :uops int :verified t/nil)."
    (let* ((vbits (lperm-vec-bits target))
           (pbits (getf profile :vec-bits))
           (eff-model (or model (getf profile :model))))
      (unless (= vbits pbits)
        (error "lperm-synthesize: target width ~Db /= profile width ~Db" vbits pbits))
      ;; 0-step identity check
      (when (lperm-identity-p target :src 0 :allow-undef t)
        (return-from lperm-synthesize
          (list :found t :steps nil :cost 0.0d0 :latency 0.0d0
                :port-cycles 0.0d0 :uops 0 :verified t)))
      (let ((all-cands nil))
        ;; 1-step direct match
        (let ((s1 (lperm-match-1-step target profile :out-key :t0 :model eff-model)))
          (when s1 (push (list s1) all-cands)))

        ;; 2-step decompositions
        (when (>= max-steps 2)
          ;; 2A: BlockPerm + InLanePerm
          (dolist (p2 (lperm-synth-block-then-inlane target profile eff-model :t-prefix "T"))
            (push p2 all-cands))
          ;; 2B: Meet-in-the-middle with bijective 1-step seeds (S2 o S1 = target => S2 = target o S1^-1)
          (when (lperm-unary-p target)
            (dolist (seed (lperm-bijective-seeds target profile eff-model))
              (let ((inv (lperm-inverse (getf seed :perm))))
                (when inv
                  (let* ((rem (lperm-compose target inv))
                         (s2 (lperm-match-1-step rem profile :src0-key :t0 :src1-key :t0
                                                 :out-key :t1 :model eff-model)))
                    (when s2
                      (push (list seed s2) all-cands)))))))
          ;; 2C: 2-source split (when one side is identity -> 2 steps; both 1-step -> 3 steps)
          (when (lperm-binary-p target)
            (multiple-value-bind (pa pb mask)
                (lperm-split-by-predicate target (lambda (i e) (declare (ignore i)) (= (car e) 0)) :undef)
              (dolist (pc (lperm-synth-combine-parts pa pb mask profile eff-model
                                                     (if (>= max-steps 4) 2 1)))
                (when (<= (length pc) max-steps)
                  (push pc all-cands))))))

        ;; 3-step & 4-step cross-lane partition decompositions (split-block gather + blend/OR)
        (when (>= max-steps 3)
          ;; Single-source split across 2 source blocks per output block (e.g. arbitrary 256b cross-lane!)
          (when (lperm-unary-p target)
            (dolist (prim (getf profile :primitives))
              (when (eq (getf prim :kind) :block-perm)
                (let ((blk (getf prim :block-bits 128)))
                  (when (and (< blk vbits) (zerop (mod vbits blk)) (zerop (mod blk (lp-lane-bits target))))
                    (let* ((bsrcs (lperm-block-sources target blk))
                           (b-lanes (floor blk (lp-lane-bits target)))
                           (first-blk (make-array (length bsrcs) :initial-element nil)))
                      (when (every (lambda (bs) (<= (length bs) 2)) (coerce bsrcs 'list))
                        ;; Prefer same-block as group A so group A stays strictly in-lane!
                        (dotimes (b (length bsrcs))
                          (let ((bs (svref bsrcs b)))
                            (setf (svref first-blk b)
                                  (or (find b bs :key #'cdr) (first bs)))))
                        (multiple-value-bind (pa pb mask)
                            (lperm-split-by-predicate
                             target
                             (lambda (i e)
                               (let* ((b (floor i b-lanes))
                                      (want (svref first-blk b)))
                                 (and want (= (car e) (car want))
                                      (= (floor (cdr e) b-lanes) (cdr want)))))
                             :undef)
                          (dolist (pc (lperm-synth-combine-parts pa pb mask profile eff-model
                                                                 (if (>= max-steps 4) 2 1)))
                            (when (<= (length pc) max-steps)
                              (push pc all-cands)))))))))))
          ;; 3-step meet-in-the-middle: bijective seed S1 + 2-step (BlockPerm + InLanePerm)
          (when (lperm-unary-p target)
            (dolist (seed (lperm-bijective-seeds target profile eff-model))
              (let ((inv (lperm-inverse (getf seed :perm))))
                (when inv
                  (let ((rem (lperm-compose target inv)))
                    (dolist (p2 (lperm-synth-block-then-inlane rem profile eff-model
                                                               :src0-key :t0 :src1-key :t0
                                                               :t-prefix "M"))
                      (let ((full (cons seed p2)))
                        (when (<= (length full) max-steps)
                          (push full all-cands))))))))))

        ;; Verify EVERY candidate by exact symbolic composition and pick minimum cost!
        (let ((best nil)
              (best-cost nil)
              (best-lat 0.0d0)
              (best-pcyc 0.0d0)
              (best-uops 0))
          (dolist (steps all-cands)
            (when (<= (length steps) max-steps)
              (let ((actual (lperm-eval-plan steps vbits :lane-bits (lp-lane-bits target))))
                (when (lperm-satisfies-p actual target)
                  (multiple-value-bind (c l pc u) (lperm-sequence-cost steps profile eff-model)
                    (when (or (null best) (< c (- best-cost +lperm-eps+)))
                      (setq best steps best-cost c best-lat l best-pcyc pc best-uops u)))))))
          (if best
              (list :found t
                    :steps best
                    :cost best-cost
                    :latency best-lat
                    :port-cycles best-pcyc
                    :uops best-uops
                    :verified t)
              (list :found nil
                    :steps nil
                    :cost nil
                    :latency nil
                    :port-cycles nil
                    :uops 0
                    :verified nil))))))

  ;; ---- 6. Vector-shuffle IR canonicalization, chain fusion & core:rules wiring ----

  (defparameter *lperm-shuffle-ir-heads*
    '(bswap vperm vrev vrot vbroadcast vbswap vtranspose
      vunpack-lo vunpack-hi vzip vunzip vblend vzero-mask vblock-perm)
    "IR head symbols recognized by LPERM-FROM-IR-NODE and LPERM-TRY-FUSE")

  (defun lperm-unquote-spec (spec)
    (if (and (consp spec) (eq (car spec) 'quote) (= (length spec) 2))
        (second spec)
        spec))

  (defun lperm-from-ir-node (expr)
    "parse a single arch-neutral vector shuffle IR node EXPR into (values perm inputs).
     Returns NIL when EXPR is not a recognized shuffle IR node.
     Supported forms:
       (bswap w x)                             ; byte-swap of width w (multiple of 8)
       (vbswap vec-bits group-bits x)          ; in-vector byte-swap per group-bits chunk
       (vrev lane-bits count x)                ; lane reverse
       (vrot lane-bits count k x)              ; lane rotate by k
       (vbroadcast lane-bits count lane x)     ; broadcast single lane
       (vtranspose rows cols lane-bits x)      ; rows x cols transpose
       (vunpack-lo lane-bits count x y)        ; interleave low half
       (vunpack-hi lane-bits count x y)        ; interleave high half
       (vzip lane-bits count part x y)         ; zip :lo or :hi
       (vunzip lane-bits count part x y)       ; unzip :even or :odd
       (vblend lane-bits count mask x y)       ; lane blend
       (vzero-mask lane-bits count keep x)     ; zero-mask lanes
       (vblock-perm lane-bits count blk ord x) ; block permutation
       (vperm lane-bits entries x [y])         ; general 1- or 2-source lane permutation"
    (when (not (consp expr)) (return-from lperm-from-ir-node nil))
    (let ((op (car expr)) (len (length expr)))
      (case op
        (bswap
         (when (and (= len 3) (integerp (second expr))
                    (>= (second expr) 16) (zerop (mod (second expr) 8)))
           (values (lperm-bswap (second expr)) (list (third expr)))))
        (vbswap
         (when (and (= len 4) (integerp (second expr)) (integerp (third expr))
                    (>= (third expr) 8) (zerop (mod (third expr) 8))
                    (zerop (mod (second expr) (third expr))))
           (values (lperm-bswap (second expr) :group-bits (third expr)) (list (fourth expr)))))
        (vrev
         (when (and (= len 4) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (> (third expr) 0))
           (values (lperm-reverse (second expr) (third expr)) (list (fourth expr)))))
        (vrot
         (when (and (= len 5) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (> (third expr) 0) (integerp (fourth expr)))
           (values (lperm-rotate (second expr) (third expr) (fourth expr)) (list (fifth expr)))))
        (vbroadcast
         (when (and (= len 5) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (> (third expr) 0)
                    (integerp (fourth expr)) (<= 0 (fourth expr)) (< (fourth expr) (third expr)))
           (values (lperm-broadcast (second expr) (third expr) (fourth expr)) (list (fifth expr)))))
        (vtranspose
         (when (and (= len 5) (integerp (second expr)) (integerp (third expr))
                    (> (second expr) 0) (> (third expr) 0)
                    (lperm-valid-lane-bits-p (fourth expr)))
           (values (lperm-transpose (second expr) (third expr) (fourth expr)) (list (fifth expr)))))
        (vunpack-lo
         (when (and (= len 5) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (evenp (third expr)) (> (third expr) 0))
           (values (lperm-unpack-lo (second expr) (third expr)) (list (fourth expr) (fifth expr)))))
        (vunpack-hi
         (when (and (= len 5) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (evenp (third expr)) (> (third expr) 0))
           (values (lperm-unpack-hi (second expr) (third expr)) (list (fourth expr) (fifth expr)))))
        (vzip
         (when (and (= len 6) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (evenp (third expr)) (> (third expr) 0)
                    (member (fourth expr) '(:lo :hi)))
           (values (lperm-zip (second expr) (third expr) :part (fourth expr))
                   (list (fifth expr) (sixth expr)))))
        (vunzip
         (when (and (= len 6) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (evenp (third expr)) (> (third expr) 0)
                    (member (fourth expr) '(:even :odd)))
           (values (lperm-unzip (second expr) (third expr) :part (fourth expr))
                   (list (fifth expr) (sixth expr)))))
        (vblend
         (when (and (= len 6) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (> (third expr) 0) (integerp (fourth expr)))
           (values (lperm-blend (second expr) (third expr) (fourth expr))
                   (list (fifth expr) (sixth expr)))))
        (vzero-mask
         (when (and (= len 5) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (> (third expr) 0) (integerp (fourth expr)))
           (values (lperm-zero-mask (second expr) (third expr) (fourth expr)) (list (fifth expr)))))
        (vblock-perm
         (when (and (= len 6) (lperm-valid-lane-bits-p (second expr))
                    (integerp (third expr)) (> (third expr) 0) (integerp (fourth expr)))
           (let ((ord (lperm-unquote-spec (fifth expr))))
             (when (or (listp ord) (vectorp ord))
               (values (lperm-block-perm (second expr) (third expr) (fourth expr) ord)
                       (list (sixth expr)))))))
        (vperm
         (when (and (or (= len 4) (= len 5)) (lperm-valid-lane-bits-p (second expr)))
           (let ((entries (lperm-unquote-spec (third expr))))
             (when (and (or (listp entries) (vectorp entries)) (> (length entries) 0))
               (values (lperm-make (second expr) entries)
                       (if (= len 4) (list (fourth expr)) (list (fourth expr) (fifth expr)))))))))))

  (defun lperm-to-ir (perm inputs)
    "emit a single canonical shuffle IR form for PERM over leaf INPUTS, verified by LPERM-EQUAL-P.
     Returns leaf expression directly on identity, 0 on all-zero, else a single canonical shuffle."
    (let* ((srcs (lperm-sources perm))
           (remap (loop for s in srcs for i from 0 collect (cons s i)))
           (norm (if (equal remap (loop for i below (length srcs) collect (cons i i)))
                     perm
                     (lperm-remap-sources perm remap)))
           (live-inputs (loop for s in srcs collect (nth s inputs)))
           (coarsed (lperm-coarsen norm)))
      ;; 0-step reductions: all-zero or identity on single source
      (when (lperm-zero-p coarsed)
        (return-from lperm-to-ir 0))
      (when (and (= (length live-inputs) 1) (lperm-identity-p coarsed :src 0))
        (return-from lperm-to-ir (first live-inputs)))
      (let* ((w (lperm-lane-bits coarsed))
             (n (lperm-count coarsed))
             (vbits (lperm-vec-bits coarsed))
             (nsrc (length live-inputs))
             (emitted nil))
        ;; Recognize standard canonical 1-source constructors
        (when (= nsrc 1)
          (let ((src0 (first live-inputs)))
            (cond
              ((lperm-equal-p coarsed (lperm-reverse w n))
               (setq emitted `(vrev ,w ,n ,src0)))
              ;; Broadcast of a single lane
              ((let ((e0 (lperm-ref coarsed 0)))
                 (and (consp e0)
                      (loop for i from 1 below n
                            always (lperm-entry-equal-p (lperm-ref coarsed i) e0))))
               (setq emitted `(vbroadcast ,w ,n ,(cdr (lperm-ref coarsed 0)) ,src0)))
              ;; Rotation by constant k in [1, n-1]
              ((let ((e0 (lperm-ref coarsed 0)))
                 (and (consp e0) (> (cdr e0) 0)
                      (lperm-equal-p coarsed (lperm-rotate w n (cdr e0)))))
               (setq emitted `(vrot ,w ,n ,(cdr (lperm-ref coarsed 0)) ,src0)))
              ;; Byte-swap within group-bits chunk
              ((and (= w 8)
                    (loop for g in '(16 32 64 128 256 512)
                          when (and (<= g vbits) (zerop (mod vbits g))
                                    (lperm-equal-p coarsed (lperm-bswap vbits :group-bits g)))
                            do (setq emitted `(vbswap ,vbits ,g ,src0)) (return t))))
              ;; Square matrix transpose (2x2 or 4x4)
              ((and (or (= n 4) (= n 16))
                    (let ((dim (if (= n 4) 2 4)))
                      (when (lperm-equal-p coarsed (lperm-transpose dim dim w))
                        (setq emitted `(vtranspose ,dim ,dim ,w ,src0))
                        t))))
              ;; Zero-mask on identity lanes
              ((and (lperm-uses-zero-p coarsed) (not (lperm-uses-undef-p coarsed))
                    (loop for i below n
                          for e = (lperm-ref coarsed i)
                          always (or (eq e :zero) (and (consp e) (= (cdr e) i)))))
               (let ((km 0))
                 (dotimes (i n)
                   (when (consp (lperm-ref coarsed i)) (setq km (logior km (ash 1 i)))))
                 (setq emitted `(vzero-mask ,w ,n ,km ,src0)))))))
        ;; Recognize standard canonical 2-source blend
        (when (and (null emitted) (= nsrc 2)
                   (not (lperm-uses-zero-p coarsed)) (not (lperm-uses-undef-p coarsed))
                   (loop for i below n
                         for e = (lperm-ref coarsed i)
                         always (and (consp e) (= (cdr e) i))))
          (let ((mask 0))
            (dotimes (i n)
              (when (= (car (lperm-ref coarsed i)) 1) (setq mask (logior mask (ash 1 i)))))
            (setq emitted `(vblend ,w ,n ,mask ,(first live-inputs) ,(second live-inputs)))))
        ;; Fallback: canonical single (vperm w '(...) src0 [src1])
        (when (null emitted)
          (let ((entries (loop for i below n
                               for e = (lperm-ref coarsed i)
                               collect (if (and (consp e) (= nsrc 1)) (cdr e) e))))
            (setq emitted (if (= nsrc 1)
                              `(vperm ,w ',entries ,(first live-inputs))
                              `(vperm ,w ',entries ,(first live-inputs) ,(second live-inputs))))))
        ;; Formal self-verification: re-extract and verify exact equivalence via LPERM-EQUAL-P
        (multiple-value-bind (check-p check-in) (lperm-from-ir-node emitted)
          (declare (ignore check-in))
          (unless (and check-p (lperm-equal-p check-p norm))
            (error "lperm-to-ir: internal verification mismatch on ~S" emitted)))
        emitted)))

  (defun lperm-collect-ir-chain (expr expected-vbits &key (max-depth 8))
    "compose nested shuffle IR nodes up to MAX-DEPTH into (values fused-perm leaves node-count).
     Deduplicates identical leaf expressions so (vblend ... (vrev x) (vrot x)) fuses to 1 source."
    (let ((leaves nil)
          (node-count 0))
      (labels
        ((leaf-id (e)
           (let ((pos (position e leaves :test #'equal)))
             (if pos
                 pos
                 (let ((id (length leaves)))
                   (setq leaves (append leaves (list e)))
                   id))))
         (walk (e depth exp-vbits)
           (if (>= depth max-depth)
               nil
               (multiple-value-bind (p ins) (lperm-from-ir-node e)
                 (when (and p (or (null exp-vbits) (= (lperm-vec-bits p) exp-vbits)))
                   (let ((vbits (lperm-vec-bits p)))
                     (incf node-count)
                     (let ((child-alist nil))
                       (loop for child in ins for idx from 0 do
                         (let ((sub (walk child (1+ depth) vbits)))
                           (if sub
                               (push (cons idx sub) child-alist)
                               (let ((lid (leaf-id child)))
                                 (push (cons idx (lperm-identity (lperm-lane-bits p) (lperm-count p) lid))
                                       child-alist)))))
                       (lperm-compose p (nreverse child-alist)))))))))
        (let ((fused (walk expr 0 expected-vbits)))
          (when fused
            (values fused leaves node-count))))))

  (defun lperm-try-fuse-impl (expr)
    "O(1)/bounded-cost vector shuffle-chain cancellation and fusion backing CORE:LPERM-TRY-FUSE.
     Fuses 2..8 consecutive shuffles into one canonical permutation verified via LPERM-EQUAL-P,
     cancels identities (bswap o bswap, vrev o vrev, vtranspose o vtranspose, vrot k o -k),
     and eliminates trivial single-node identity/all-zero shuffles."
    (when (and (consp expr) (member (car expr) *lperm-shuffle-ir-heads*))
      ;; Scalar/integer (bswap w (bswap w x)) preserves width-w truncation as (wrap w x)
      (when (and (eq (car expr) 'bswap) (= (length expr) 3) (integerp (second expr))
                 (consp (third expr)) (eq (car (third expr)) 'bswap)
                 (= (length (third expr)) 3) (eql (second (third expr)) (second expr)))
        (return-from lperm-try-fuse-impl `(wrap ,(second expr) ,(third (third expr)))))
      ;; Do not turn a single scalar (bswap w x) into vbswap
      (when (eq (car expr) 'bswap)
        (return-from lperm-try-fuse-impl nil))
      (multiple-value-bind (fused leaves count) (lperm-collect-ir-chain expr nil :max-depth 8)
        (when (and fused (<= (length (lperm-sources fused)) 2))
          (cond
            ;; Any chain of >= 2 shuffle nodes fuses into 0 or 1 canonical node
            ((>= count 2)
             (let ((out (lperm-to-ir fused leaves)))
               (unless (equal out expr) out)))
            ;; Single shuffle node: only rewrite on trivial identity, all-zero, or same-src blend
            ((lperm-zero-p fused) 0)
            ((and (= (length (lperm-sources fused)) 1)
                  (lperm-identity-p fused :src (first (lperm-sources fused))))
             (nth (first (lperm-sources fused)) leaves))
            (t nil))))))

  (defun simplify-shuffle-ir (expr)
    "bottom-up vector-shuffle canonicalization and chain-fusion pass over arbitrary IR tree EXPR"
    (if (not (consp expr))
        expr
        (let* ((args (if (eq (car expr) 'quote)
                         (cdr expr)
                         (mapcar #'simplify-shuffle-ir (cdr expr))))
               (cur (cons (car expr) args))
               (fused (lperm-try-fuse-impl cur)))
          (if (and fused (not (equal fused cur)))
              (simplify-shuffle-ir fused)
              cur))))

  ;; Wire live into src/core/rules.lisp
  (setq *lperm-fuse-fn* #'lperm-try-fuse-impl)
  (register-identity-rewrite-hook :lperm *lperm-shuffle-ir-heads* #'lperm-try-fuse-impl)
)

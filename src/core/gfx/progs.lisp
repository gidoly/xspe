;;;; progs.lisp - the program cache: translated modules by their guest program, made invalid by the writes over it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One cache for every GPU whose programs are translated at run time (the
;;;; Switch's SM53 code, src/sys/nx/gpudraw.lisp): it names no GPU and no
;;;; ISA; the machine translates and gives the host's module handle.
;;;;
;;;;   key       the program's guest address (the abstract state's PROGRAM
;;;;             IDENTITY), its prefix's (PROGRAM PREFIX, 0 for none), the
;;;;             shade-stage, and the hash of what else the translation
;;;;             reads (the machine's key: the vertex formats, the targets'
;;;;             formats)
;;;;   content   the hash of the guest bytes the translation read (the
;;;;             header and the code to its end), and their range
;;;;   valid     an entry takes a generation-gated fast-hit (PROGS-FAST-HIT-P)
;;;;             without re-hashing guest shader bytes while its entry-gen
;;;;             matches CODE-GEN (no shader instruction cache invalidation or
;;;;             GMMU remap since last verification) AND no write over its
;;;;             range came after it (the texture cache's page buckets,
;;;;             TEXCACHE-RANGE-VALID: the step 9 answer Q7 (a)).
;;;;             PROGS-INVALIDATE-CODE advances CODE-GEN on shader instruction
;;;;             cache invalidations and GMMU remaps so entries re-verify their
;;;;             bytes on next use. When PROGS-FAST-HIT-P misses (because
;;;;             CODE-GEN advanced or a page bucket was bumped), the caller
;;;;             re-hashes and calls PROGS-CHECK: on a matching hash,
;;;;             PROGS-CHECK updates entry-gen to CODE-GEN and (when a bucket
;;;;             was bumped, e.g. a 16 MiB alias in the 4096-bucket table, and
;;;;             the hash covers the entry's entire stored span) refreshes the
;;;;             entry's serial via TEXCACHE-RANGE-NOW and returns 1 instead of
;;;;             forcing a retranslation or leaving the bucket permanently
;;;;             stale; truncated hashes still invalidate on range-invalid
;;;;             buckets.
;;;;   bound     +PROGS-ENTRIES+ entries; when all are used the next in turn
;;;;             is taken (round robin), its handle given back to free
;;;;             (*PROGS-EVICTED*)
;;;;
;;;;   (progs-find address prefix stage key) -> the entry's index, or
;;;;             +PROGS-ENTRIES+ for none
;;;;   (progs-fast-hit-p i) -> 1 when entry I's code-gen matches and its range
;;;;             buckets are still valid (no re-hash needed)
;;;;   (progs-invalidate-code) -> advance code-gen on shader-cache invalidation
;;;;             or GMMU remap
;;;;   (progs-check i hash) -> 1 when entry I is good for bytes of HASH now
;;;;   (progs-store address prefix stage key hash start bytes handle mask extra)
;;;;             -> its index (a failed translation is stored too, handle
;;;;             0: its draws are skipped with no new translation)
;;;;   (progs-handle i), (progs-mask i), (progs-extra i), (progs-bytes i),
;;;;   (progs-start i)
;;;;   (progs-reset), (progs-say)

(in-package :present)

(defmacro +progs-entries+ () 512)
(defmacro +progs-units+ () 20)
(defmacro +progs-ht-cap+ () 1024)
(defmacro +progs-ht-mask+ () 1023)

(defstruct (progs (:conc-name pgc-))
  (address (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (prefix (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (key (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))   ; key | stage
  (hash (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (start (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (bytes (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (serial (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (handle (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (mask (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))
  (extra (make-array 512 :element-type 'u64 :initial-element 0) :type (simple-array u64 (512)))  ; the machine's
  (corner (make-array 512 :element-type 'u32 :initial-element 0) :type (simple-array u32 (512))) ; FS tex_corner_mask
  (in-mask (make-array 512 :element-type 'u32 :initial-element #xFFFF) :type (simple-array u32 (512))) ; VS read attr mask
  ;; 20 words an entry: its texture units (the machine's words, and optional bindless descriptor tags)
  (units (make-array 10240 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (10240)))
  (unit-bindless (make-array 10240 :element-type 'u64 :initial-element 0) :type (simple-array u64 (10240)))
  (count 0 :type u32) (next 0 :type u32)
  (hits 0 :type u32) (made 0 :type u32) (failed 0 :type u32) (written 0 :type u32) (evicted 0 :type u32)
  (hash-hits 0 :type u32) (prestored 0 :type u32)
  (last (make-array 6 :element-type 'u32 :initial-element 512) :type (simple-array u32 (6)))
  (ht (make-array 1024 :element-type 'u32 :initial-element 512) :type (simple-array u32 (1024)))
  (hash-ht (make-array 1024 :element-type 'u32 :initial-element 512) :type (simple-array u32 (1024)))
  (why-counts (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (gen 1 :type u64)
  (submit-gen 1 :type u64)
  (reset-gen 1 :type u32)
  (code-gen 1 :type u32)
  (entry-gen (make-array 512 :element-type 'u32 :initial-element 0) :type (simple-array u32 (512))))

(declaim (type progs *progs*) (type u64 *progs-evicted*) (type u32 *progs-verbose*))
(defparameter *progs* (make-progs))
(defparameter *progs-evicted* 0)        ; the handle of the entry PROGS-STORE took over, 0 for none
(defparameter *progs-verbose* 0)        ; non-zero: log shader translation refusals in PROGS-NOTE-REFUSAL

(defun progs-hash-bucket (address prefix k)
  "0..1023 open-addressed hash bucket for (ADDRESS, PREFIX, KEY^STAGE)"
  (declare (type u64 address prefix k))
  (let ((h (logxor (ash address -4) (logxor (ash prefix -4) k))))
    (declare (type u64 h))
    (setq h (logxor h (ash h -33)))
    (setq h (wrap 64 (* h #xFF51AFD7ED558CCD)))
    (logand (ash h -32) (+progs-ht-mask+))))

(defun progs-ht-insert (c idx address prefix k)
  (declare (type progs c) (type u32 idx) (type u64 address prefix k))
  (let ((ht (pgc-ht c))
        (b (progs-hash-bucket address prefix k)))
    (declare (type u32 b))
    (dotimes (step (+progs-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (or (= cur (+progs-entries+)) (= cur idx))
          (setf (aref ht b) idx)
          (return-from progs-ht-insert nil)))
      (setq b (logand (+ b 1) (+progs-ht-mask+)))))
  nil)

(defun progs-ht-remove (c idx address prefix k)
  "Remove IDX from pgc-ht using backward-shift deletion so no tombstones accumulate."
  (declare (type progs c) (type u32 idx) (type u64 address prefix k))
  (let ((ht (pgc-ht c))
        (b (progs-hash-bucket address prefix k))
        (hole (+progs-ht-cap+)))
    (declare (type u32 b hole))
    (dotimes (step (+progs-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (= cur (+progs-entries+)) (return-from progs-ht-remove nil))
        (when (= cur idx) (setq hole b) (return)))
      (setq b (logand (+ b 1) (+progs-ht-mask+))))
    (when (< hole (+progs-ht-cap+))
      (setf (aref ht hole) (+progs-entries+))
      (let ((cur-b (logand (+ hole 1) (+progs-ht-mask+))))
        (declare (type u32 cur-b))
        (dotimes (step (+progs-ht-cap+))
          (declare (ignore step))
          (let ((e (aref ht cur-b)))
            (declare (type u32 e))
            (when (= e (+progs-entries+)) (return))
            (let* ((home (progs-hash-bucket (aref (pgc-address c) e) (aref (pgc-prefix c) e) (aref (pgc-key c) e)))
                   (dist-cur (logand (- cur-b home) (+progs-ht-mask+)))
                   (dist-hole (logand (- hole home) (+progs-ht-mask+))))
              (declare (type u32 home dist-cur dist-hole))
              (when (< dist-hole dist-cur)
                (setf (aref ht hole) e
                      (aref ht cur-b) (+progs-entries+)
                      hole cur-b))))
          (setq cur-b (logand (+ cur-b 1) (+progs-ht-mask+)))))))
  nil)

(defun progs-content-bucket (hash k)
  "0..1023 open-addressed hash bucket for content (HASH, KEY^STAGE)."
  (declare (type u64 hash k))
  (let ((h (logxor hash (wrap 64 (* k #x9E3779B97F4A7C15)))))
    (declare (type u64 h))
    (setq h (logxor h (ash h -33)))
    (setq h (wrap 64 (* h #xFF51AFD7ED558CCD)))
    (logand (ash h -32) (+progs-ht-mask+))))

(defun progs-hash-ht-insert (c idx hash k)
  (declare (type progs c) (type u32 idx) (type u64 hash k))
  (let ((ht (pgc-hash-ht c))
        (b (progs-content-bucket hash k)))
    (declare (type u32 b))
    (dotimes (step (+progs-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (or (= cur (+progs-entries+)) (= cur idx))
          (setf (aref ht b) idx)
          (return-from progs-hash-ht-insert nil)))
      (setq b (logand (+ b 1) (+progs-ht-mask+)))))
  nil)

(defun progs-hash-ht-remove (c idx hash k)
  "Remove IDX from pgc-hash-ht using backward-shift deletion so no tombstones accumulate."
  (declare (type progs c) (type u32 idx) (type u64 hash k))
  (let ((ht (pgc-hash-ht c))
        (b (progs-content-bucket hash k))
        (hole (+progs-ht-cap+)))
    (declare (type u32 b hole))
    (dotimes (step (+progs-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (= cur (+progs-entries+)) (return-from progs-hash-ht-remove nil))
        (when (= cur idx) (setq hole b) (return)))
      (setq b (logand (+ b 1) (+progs-ht-mask+))))
    (when (< hole (+progs-ht-cap+))
      (setf (aref ht hole) (+progs-entries+))
      (let ((cur-b (logand (+ hole 1) (+progs-ht-mask+))))
        (declare (type u32 cur-b))
        (dotimes (step (+progs-ht-cap+))
          (declare (ignore step))
          (let ((e (aref ht cur-b)))
            (declare (type u32 e))
            (when (= e (+progs-entries+)) (return))
            (let* ((home (progs-content-bucket (aref (pgc-hash c) e) (aref (pgc-key c) e)))
                   (dist-cur (logand (- cur-b home) (+progs-ht-mask+)))
                   (dist-hole (logand (- hole home) (+progs-ht-mask+))))
              (declare (type u32 home dist-cur dist-hole))
              (when (< dist-hole dist-cur)
                (setf (aref ht hole) e
                      (aref ht cur-b) (+progs-entries+)
                      hole cur-b))))
          (setq cur-b (logand (+ cur-b 1) (+progs-ht-mask+)))))))
  nil)

(defun progs-handle-shared-p (c skip-idx handle)
  "1 when any live slot other than SKIP-IDX also holds host shader HANDLE, else 0."
  (declare (type progs c) (type u32 skip-idx) (type u64 handle))
  (when (= handle 0) (return-from progs-handle-shared-p 0))
  (let ((n (pgc-count c))
        (handles (pgc-handle c)))
    (declare (type u32 n))
    (dotimes (j n 0)
      (when (and (/= j skip-idx) (= (aref handles j) handle))
        (return-from progs-handle-shared-p 1)))))

(defun progs-handle-first-p (idx)
  "1 when slot IDX holds a non-zero host shader handle not already present in an earlier slot J < IDX, else 0."
  (declare (type u32 idx))
  (when (>= idx (+progs-entries+)) (return-from progs-handle-first-p 0))
  (let* ((c *progs*)
         (handles (pgc-handle c))
         (h (aref handles idx)))
    (declare (type u64 h))
    (when (= h 0) (return-from progs-handle-first-p 0))
    (dotimes (j idx 1)
      (when (= (aref handles j) h)
        (return-from progs-handle-first-p 0)))))

(defun progs-reset ()
  (let ((c *progs*))
    (dotimes (i (+progs-entries+))
      (setf (aref (pgc-handle c) i) 0
            (aref (pgc-in-mask c) i) #xFFFF
            (aref (pgc-entry-gen c) i) 0))
    (dotimes (b (+progs-ht-cap+))
      (setf (aref (pgc-ht c) b) (+progs-entries+)
            (aref (pgc-hash-ht c) b) (+progs-entries+)))
    (dotimes (s 6) (setf (aref (pgc-last c) s) (+progs-entries+)))
    (dotimes (w 256) (setf (aref (pgc-why-counts c) w) 0))
    (setf (pgc-count c) 0 (pgc-next c) 0 (pgc-hits c) 0 (pgc-made c) 0 (pgc-failed c) 0 (pgc-written c) 0
          (pgc-evicted c) 0 (pgc-hash-hits c) 0 (pgc-prestored c) 0
          (pgc-gen c) (+ (pgc-gen c) 1) (pgc-submit-gen c) 1
          (pgc-reset-gen c) (wrap 32 (+ (pgc-reset-gen c) 1)) (pgc-code-gen c) 1))
  nil)

(defun progs-submit-gen ()
  "Current monotonic presenter submit generation (advanced on every frame-end / flush)."
  (pgc-submit-gen *progs*))

(defun progs-advance-submit ()
  "Advance the presenter submit generation for constant-bank fold stability tracking."
  (let ((c *progs*))
    (setf (pgc-submit-gen c) (wrap 64 (+ (pgc-submit-gen c) 1))))
  (pgc-submit-gen *progs*))

(defun progs-invalidate-code ()
  "Advance code generation so cached shader entries re-verify their bytes on next lookup."
  (let* ((c *progs*)
         (g (wrap 32 (+ (pgc-code-gen c) 1))))
    (declare (type u32 g))
    (if (= g 0)
        (progn
          (setf (pgc-code-gen c) 1)
          (dotimes (i (+progs-entries+)) (setf (aref (pgc-entry-gen c) i) 0)))
        (setf (pgc-code-gen c) g)))
  nil)

(defun progs-fast-hit-p (i)
  "1 when cached entry I's shader bytes cannot have changed since last verification:
   same code-gen (no shader-cache invalidation or GMMU remap) AND texcache-range-valid == 1."
  (declare (type u32 i))
  (let ((c *progs*))
    (if (and (= (aref (pgc-entry-gen c) i) (pgc-code-gen c))
             (= (texcache-range-valid (aref (pgc-start c) i) (aref (pgc-bytes c) i)
                                      (aref (pgc-serial c) i))
                1))
        (progn (setf (pgc-hits c) (+ (pgc-hits c) 1)) 1)
        0)))

(defun progs-find (address prefix stage key)
  "the entry of this key -> its index, or +PROGS-ENTRIES+ when there is none"
  (declare (type u64 address prefix key) (type u8 stage))
  (let* ((c *progs*) (k (logxor key stage)) (s (if (< stage 6) stage 0))
         (hint (aref (pgc-last c) s)))
    (declare (type u64 k) (type u32 s hint))
    (when (and (< hint (pgc-count c)) (= (aref (pgc-address c) hint) address)
               (= (aref (pgc-prefix c) hint) prefix) (= (aref (pgc-key c) hint) k))
      (return-from progs-find hint))
    (let ((ht (pgc-ht c))
          (b (progs-hash-bucket address prefix k)))
      (declare (type u32 b))
      (dotimes (step (+progs-ht-cap+) (+progs-entries+))
        (declare (ignore step))
        (let ((i (aref ht b)))
          (declare (type u32 i))
          (when (= i (+progs-entries+)) (return-from progs-find (+progs-entries+)))
          (when (and (= (aref (pgc-address c) i) address) (= (aref (pgc-prefix c) i) prefix)
                     (= (aref (pgc-key c) i) k))
            (setf (aref (pgc-last c) s) i)
            (return-from progs-find i)))
        (setq b (logand (+ b 1) (+progs-ht-mask+)))))))

(defun progs-check (i hash &optional (hashed-bytes #xFFFFFFFFFFFFFFFF))
  "1 when entry I is good now for bytes hashing to HASH.
   When a bucket in entry I's range was bumped (e.g. a 4096-bucket page alias) and HASH covers
   entry I's full stored span ((<= (pgc-bytes) HASHED-BYTES)) and still matches, refresh entry I's
   serial via TEXCACHE-RANGE-NOW and return 1 instead of retranslating or leaving the bucket stale.
   Truncated hashes ((> (pgc-bytes) HASHED-BYTES)) conservatively invalidate on range-invalid buckets."
  (declare (type u32 i) (type u64 hash hashed-bytes))
  (let* ((c *progs*)
         (start (aref (pgc-start c) i))
         (bytes (aref (pgc-bytes c) i))
         (valid (texcache-range-valid start bytes (aref (pgc-serial c) i))))
    (declare (type u64 start bytes) (type u32 valid))
    (cond
      ((/= (aref (pgc-hash c) i) hash)
       (setf (pgc-written c) (+ (pgc-written c) 1))
       0)
      ((= valid 1)
       (setf (aref (pgc-entry-gen c) i) (pgc-code-gen c)
             (pgc-hits c) (+ (pgc-hits c) 1))
       1)
      ((<= bytes hashed-bytes)
       (setf (aref (pgc-serial c) i) (texcache-range-now start bytes)
             (aref (pgc-entry-gen c) i) (pgc-code-gen c)
             (pgc-hits c) (+ (pgc-hits c) 1))
       1)
      (t
       (setf (pgc-written c) (+ (pgc-written c) 1))
       0))))

(defun progs-note-refusal (address prefix stage why mask)
  "Record shader translation refusal WHY in *PROGS* and, when *PROGS-VERBOSE* /= 0, log the refusal."
  (declare (type u64 address prefix mask) (type u8 stage) (type u32 why))
  (let* ((c *progs*)
         (w (logand why #xFF))
         (n (+ (aref (pgc-why-counts c) w) 1)))
    (declare (type u32 w n))
    (setf (aref (pgc-why-counts c) w) n)
    (when (and (/= *progs-verbose* 0) (or (<= n 8) (= (logand n (- n 1)) 0)))
      (host-write-string "progs: refused stage=") (host-write-udec stage)
      (host-write-string " addr=#x") (host-write-hex address 16)
      (when (/= prefix 0)
        (host-write-string " prefix=#x") (host-write-hex prefix 16))
      (host-write-string " why=") (host-write-udec why)
      (host-write-string " mask=#x") (host-write-hex mask 8)
      (host-write-string " count=") (host-write-udec n)
      (host-newline)))
  nil)

(defmacro progs-resolve (b a stage key hash-fn translate-expr mask-arr entry-arr why-expr unshaded-fn &optional (surf-shift 0))
  "Look up or translate program B (prefix A) of STAGE with KEY in *PROGS*, updating MASK-ARR/ENTRY-ARR and UNSHADED-FN."
  (let ((slot (gensym "SLOT")) (i (gensym "I")) (hit (gensym "HIT")) (j (gensym "J")) (h (gensym "H")) (w (gensym "W")) (ss (gensym "SS")))
    `(if (= ,b 0)
         (progn (,unshaded-fn 0) 0)
         (let* ((,slot (if (= ,stage (gfx-code shade-stage vertex)) 0 1))
                (,i (progs-find ,b ,a ,stage ,key))
                (,hit (and (/= ,i (+progs-entries+))
                           (or (= (progs-fast-hit-p ,i) 1)
                               (/= (progs-check ,i (,hash-fn ,b (ldb (byte 32 0) (progs-extra ,i))
                                                             ,a (ldb (byte 32 32) (progs-extra ,i))))
                                   0))))
                (,j (if ,hit ,i ,translate-expr))
                (,h (progs-handle ,j))
                (,ss ,surf-shift))
           (declare (type u32 ,slot ,i ,j ,ss) (type u64 ,h))
           (setf (aref ,mask-arr ,slot) (progs-mask ,j)
                 (aref ,entry-arr ,slot) ,j)
           (when (and (= ,h 0) (or (= ,ss 0) (= (logand (ash (progs-mask ,j) (- ,ss)) #xFF) 0)))
             (if ,hit
                 (,unshaded-fn 2)
                 (let ((,w ,why-expr))
                   (declare (type u32 ,w))
                   (progs-note-refusal ,b ,a ,stage ,w (progs-mask ,j))
                   (,unshaded-fn (case ,w (255 1) (254 3) (otherwise 2))))))
           ,h))))

(defun progs-store (address prefix stage key hash start bytes handle mask extra)
  "a translation of this key: its bytes' HASH over BYTES from START, its module HANDLE (0: it failed), the banks it
   reads (MASK), a word of the machine's (EXTRA: what it hashed) -> its index; *PROGS-EVICTED* the handle of the
   entry it took over (0 when still referenced by another slot)"
  (declare (type u64 address prefix key hash start bytes handle mask extra) (type u8 stage))
  (let* ((c *progs*) (found (progs-find address prefix stage key))
         (evicting (and (= found (+progs-entries+)) (>= (pgc-count c) (+progs-entries+))))
         (i (cond ((< found (+progs-entries+)) found)
                  ((< (pgc-count c) (+progs-entries+)) (prog1 (pgc-count c) (setf (pgc-count c) (+ (pgc-count c) 1))))
                  (t (prog1 (pgc-next c)
                       (setf (pgc-next c) (mod (+ (pgc-next c) 1) (+progs-entries+)) (pgc-evicted c) (+ (pgc-evicted c) 1))))))
         (k (logxor key stage))
         (old-h (aref (pgc-handle c) i)))
    (declare (type u32 found i) (type u64 k old-h))
    (when (or (< found (+progs-entries+)) evicting)
      (when (and evicting (/= (aref (pgc-address c) i) 0))
        (progs-ht-remove c i (aref (pgc-address c) i) (aref (pgc-prefix c) i) (aref (pgc-key c) i)))
      (when (/= old-h 0)
        (progs-hash-ht-remove c i (aref (pgc-hash c) i) (aref (pgc-key c) i))))
    (setf *progs-evicted* (if (and (/= old-h 0) (/= old-h handle) (= (progs-handle-shared-p c i old-h) 0)) old-h 0)
          (aref (pgc-address c) i) address (aref (pgc-prefix c) i) prefix (aref (pgc-key c) i) k
          (aref (pgc-hash c) i) hash (aref (pgc-start c) i) start (aref (pgc-bytes c) i) bytes
          (aref (pgc-serial c) i) (texcache-range-now start bytes) (aref (pgc-entry-gen c) i) (pgc-code-gen c)
          (aref (pgc-handle c) i) handle (aref (pgc-mask c) i) mask
          (aref (pgc-extra c) i) extra (aref (pgc-corner c) i) 0 (aref (pgc-in-mask c) i) #xFFFF)
    (when (and (= found (+progs-entries+)) (/= address 0))
      (progs-ht-insert c i address prefix k))
    (when (/= handle 0)
      (progs-hash-ht-insert c i hash k))
    (dotimes (u 20)
      (setf (aref (pgc-units c) (+ (* 20 i) u)) #xFFFFFFFF
            (aref (pgc-unit-bindless c) (+ (* 20 i) u)) 0))
    (dotimes (s 6)
      (when (= (aref (pgc-last c) s) i) (setf (aref (pgc-last c) s) (+progs-entries+))))
    (when (and (< stage 6) (/= address 0)) (setf (aref (pgc-last c) stage) i))
    (setf (pgc-gen c) (+ (pgc-gen c) 1))
    (if (= handle 0)
        (setf (pgc-failed c) (+ (pgc-failed c) 1))
        (setf (pgc-made c) (+ (pgc-made c) 1)))
    i))

(defun progs-find-by-hash (hash stage key)
  "O(1) lookup of an existing valid (non-zero handle) program entry by content (HASH, STAGE, KEY) -> index or +PROGS-ENTRIES+."
  (declare (type u64 hash key) (type u8 stage))
  (let* ((c *progs*)
         (k (logxor key stage))
         (ht (pgc-hash-ht c))
         (b (progs-content-bucket hash k)))
    (declare (type u64 k) (type u32 b))
    (dotimes (step (+progs-ht-cap+) (+progs-entries+))
      (declare (ignore step))
      (let ((i (aref ht b)))
        (declare (type u32 i))
        (when (= i (+progs-entries+))
          (return-from progs-find-by-hash (+progs-entries+)))
        (when (and (= (aref (pgc-hash c) i) hash)
                   (= (aref (pgc-key c) i) k)
                   (/= (aref (pgc-handle c) i) 0))
          (return-from progs-find-by-hash i)))
      (setq b (logand (+ b 1) (+progs-ht-mask+))))))

(defun progs-prestore (stage key hash bytes handle mask extra)
  "Store a pre-translated shader (guest address 0) in *PROGS* indexed by content (HASH, STAGE, KEY) -> slot index or +PROGS-ENTRIES+."
  (declare (type u8 stage) (type u64 key hash bytes handle mask extra))
  (when (= handle 0)
    (setf *progs-evicted* 0)
    (return-from progs-prestore (+progs-entries+)))
  (let ((existing (progs-find-by-hash hash stage key)))
    (declare (type u32 existing))
    (when (< existing (+progs-entries+))
      (setf *progs-evicted* 0)
      (return-from progs-prestore existing)))
  (let* ((c *progs*)
         (evicting (>= (pgc-count c) (+progs-entries+)))
         (i (if (not evicting)
                (prog1 (pgc-count c) (setf (pgc-count c) (+ (pgc-count c) 1)))
                (prog1 (pgc-next c)
                  (setf (pgc-next c) (mod (+ (pgc-next c) 1) (+progs-entries+))
                        (pgc-evicted c) (+ (pgc-evicted c) 1)))))
         (k (logxor key stage))
         (old-h (aref (pgc-handle c) i)))
    (declare (type u32 i) (type u64 k old-h))
    (when evicting
      (when (/= (aref (pgc-address c) i) 0)
        (progs-ht-remove c i (aref (pgc-address c) i) (aref (pgc-prefix c) i) (aref (pgc-key c) i)))
      (when (/= old-h 0)
        (progs-hash-ht-remove c i (aref (pgc-hash c) i) (aref (pgc-key c) i))))
    (setf *progs-evicted* (if (and evicting (/= old-h 0) (/= old-h handle) (= (progs-handle-shared-p c i old-h) 0)) old-h 0)
          (aref (pgc-address c) i) 0 (aref (pgc-prefix c) i) 0 (aref (pgc-key c) i) k
          (aref (pgc-hash c) i) hash (aref (pgc-start c) i) 0 (aref (pgc-bytes c) i) bytes
          (aref (pgc-serial c) i) 0 (aref (pgc-entry-gen c) i) 0
          (aref (pgc-handle c) i) handle (aref (pgc-mask c) i) mask
          (aref (pgc-extra c) i) extra (aref (pgc-corner c) i) 0 (aref (pgc-in-mask c) i) #xFFFF)
    (progs-hash-ht-insert c i hash k)
    (dotimes (u 20)
      (setf (aref (pgc-units c) (+ (* 20 i) u)) #xFFFFFFFF
            (aref (pgc-unit-bindless c) (+ (* 20 i) u)) 0))
    (dotimes (s 6)
      (when (= (aref (pgc-last c) s) i) (setf (aref (pgc-last c) s) (+progs-entries+))))
    (setf (pgc-prestored c) (+ (pgc-prestored c) 1)
          (pgc-made c) (+ (pgc-made c) 1)
          (pgc-gen c) (+ (pgc-gen c) 1))
    i))

(defun progs-adopt-hash (src-idx address prefix stage key start bytes)
  "Bind live guest VA (ADDRESS, PREFIX, STAGE, KEY) over [START, START+BYTES) to existing content-hash slot SRC-IDX.
   Promotes pre-translated (address=0) slots in-place with zero extra slot usage; aliases live slots at another VA
   without re-translating or duplicating the host shader handle -> bound slot index, or +PROGS-ENTRIES+ on invalid SRC-IDX."
  (declare (type u32 src-idx) (type u64 address prefix key start bytes) (type u8 stage))
  (let ((c *progs*)
        (k (logxor key stage)))
    (declare (type u64 k))
    (when (or (>= src-idx (pgc-count c))
              (= (aref (pgc-handle c) src-idx) 0)
              (= address 0)
              (/= (aref (pgc-key c) src-idx) k))
      (setf *progs-evicted* 0)
      (return-from progs-adopt-hash (+progs-entries+)))
    (let ((found (progs-find address prefix stage key)))
      (declare (type u32 found))
      (when (and (= (aref (pgc-address c) src-idx) 0)
                 (= found (+progs-entries+)))
        (setf (aref (pgc-address c) src-idx) address
              (aref (pgc-prefix c) src-idx) prefix
              (aref (pgc-start c) src-idx) start
              (aref (pgc-bytes c) src-idx) bytes
              (aref (pgc-serial c) src-idx) (texcache-range-now start bytes)
              (aref (pgc-entry-gen c) src-idx) (pgc-code-gen c)
              *progs-evicted* 0
              (pgc-hash-hits c) (+ (pgc-hash-hits c) 1)
              (pgc-gen c) (+ (pgc-gen c) 1))
        (progs-ht-insert c src-idx address prefix k)
        (when (< stage 6) (setf (aref (pgc-last c) stage) src-idx))
        (return-from progs-adopt-hash src-idx))
      (when (= found src-idx)
        (setf (aref (pgc-start c) src-idx) start
              (aref (pgc-bytes c) src-idx) bytes
              (aref (pgc-serial c) src-idx) (texcache-range-now start bytes)
              (aref (pgc-entry-gen c) src-idx) (pgc-code-gen c)
              *progs-evicted* 0
              (pgc-hash-hits c) (+ (pgc-hash-hits c) 1)
              (pgc-gen c) (+ (pgc-gen c) 1))
        (when (< stage 6) (setf (aref (pgc-last c) stage) src-idx))
        (return-from progs-adopt-hash src-idx))
      ;; Cross-VA alias (or updating an existing VA entry): avoid evicting src-idx itself.
      (when (and (= found (+progs-entries+))
                 (>= (pgc-count c) (+progs-entries+))
                 (= (pgc-next c) src-idx))
        (setf (pgc-next c) (mod (+ (pgc-next c) 1) (+progs-entries+))))
      (let* ((h (aref (pgc-handle c) src-idx))
             (hash (aref (pgc-hash c) src-idx))
             (mask (aref (pgc-mask c) src-idx))
             (extra (aref (pgc-extra c) src-idx))
             (corner (aref (pgc-corner c) src-idx))
             (in-mask (aref (pgc-in-mask c) src-idx))
             (dst (progs-store address prefix stage key hash start bytes h mask extra)))
        (declare (type u64 h hash mask extra) (type u32 corner in-mask dst))
        (when (/= dst src-idx)
          (setf (aref (pgc-corner c) dst) corner
                (aref (pgc-in-mask c) dst) in-mask)
          (dotimes (u 20)
            (setf (aref (pgc-units c) (+ (* 20 dst) u)) (aref (pgc-units c) (+ (* 20 src-idx) u))
                  (aref (pgc-unit-bindless c) (+ (* 20 dst) u)) (aref (pgc-unit-bindless c) (+ (* 20 src-idx) u)))))
        ;; progs-store incremented pgc-made; aliasing reused an existing translation.
        (when (> (pgc-made c) 0)
          (setf (pgc-made c) (- (pgc-made c) 1)))
        (setf (pgc-hash-hits c) (+ (pgc-hash-hits c) 1))
        dst))))

(defun progs-gen () (pgc-gen *progs*))
(defun progs-handle (i) (declare (type u32 i)) (aref (pgc-handle *progs*) i))
(defun progs-mask (i) (declare (type u32 i)) (aref (pgc-mask *progs*) i))
(defun progs-extra (i) (declare (type u32 i)) (aref (pgc-extra *progs*) i))
(defun progs-corner (i) (declare (type u32 i)) (aref (pgc-corner *progs*) i))
(defun progs-set-corner (i mask)
  (declare (type u32 i mask))
  (setf (aref (pgc-corner *progs*) i) mask)
  nil)
(defun progs-in-mask (i) (declare (type u32 i)) (aref (pgc-in-mask *progs*) i))
(defun progs-set-in-mask (i mask)
  (declare (type u32 i mask))
  (setf (aref (pgc-in-mask *progs*) i) mask)
  nil)
(defun progs-iface-attr-mask (f)
  "16-bit bitmask of vertex attribute locations (0..15) read by stage interface F"
  (declare (type shade-iface f))
  (let ((used (sif-in-used f)) (mask 0))
    (declare (type u32 used mask))
    (dotimes (s (shade-slots) mask)
      (when (and (logbitp s used)
                 (= (aref (sif-in-kind f) s) (gfx-code shade-slot attribute)))
        (let ((loc (aref (sif-in-index f) s)))
          (declare (type u8 loc))
          (when (< loc 16)
            (setq mask (logior mask (ash 1 loc)))))))))
(defun progs-prune-attrs (g attr-mask)
  "Disable enabled vertex attributes of G whose location (0..15) is absent from 16-bit ATTR-MASK."
  (declare (type gfx g) (type u32 attr-mask))
  (dotimes (i 16)
    (when (and (/= (gfx-ref g vertex-attribute i enable) 0)
               (not (logbitp i attr-mask)))
      (setf (gfx-ref g vertex-attribute i enable) 0)))
  nil)
(defun progs-start (i) (declare (type u32 i)) (aref (pgc-start *progs*) i))
(defun progs-bytes (i) (declare (type u32 i)) (aref (pgc-bytes *progs*) i))
(defun progs-unit (i u) (declare (type u32 i u)) (aref (pgc-units *progs*) (+ (* (+progs-units+) i) u)))
(defun progs-set-unit (i u word)
  (declare (type u32 i u word))
  (setf (aref (pgc-units *progs*) (+ (* (+progs-units+) i) u)) word)
  nil)
(defun progs-unit-bindless (i u) (declare (type u32 i u)) (aref (pgc-unit-bindless *progs*) (+ (* (+progs-units+) i) u)))
(defun progs-set-unit-bindless (i u tag)
  (declare (type u32 i u) (type u64 tag))
  (setf (aref (pgc-unit-bindless *progs*) (+ (* (+progs-units+) i) u)) tag)
  nil)

(defun progs-say ()
  (let ((c *progs*))
    (host-write-string "present: programs ") (host-write-udec (pgc-count c))
    (host-write-string " of ") (host-write-udec (+progs-entries+))
    (host-write-string ", made ") (host-write-udec (pgc-made c))
    (host-write-string ", failed ") (host-write-udec (pgc-failed c))
    (host-write-string ", hits ") (host-write-udec (pgc-hits c))
    (host-write-string ", written over ") (host-write-udec (pgc-written c))
    (host-write-string ", taken over ") (host-write-udec (pgc-evicted c))
    (host-newline))
  nil)

;;;; Persistent on-disk program cache helpers (host-API-agnostic & guest-address-independent).
;;;;
;;;; Packed blob format (little-endian, +PROGS-DISK-HDR-BYTES+ = 664 bytes + payload):
;;;;   [0..7]     mask           (u64)
;;;;   [8..15]    extra          (u64)
;;;;   [16..19]   corner         (u32)
;;;;   [20..23]   nunits         (u32, 0..20)
;;;;   [24..27]   blob-len       (u32, payload byte length > 0)
;;;;   [28..31]   hdr-version    (u32, = 2)
;;;;   [32..111]  units[0..19]   (20 x u32)
;;;;   [112..271] unit-bindless[0..19] (20 x u64)
;;;;   [272..275] cbfold-n       (u32, 0..64 static cbank loads)
;;;;   [276..279] reserved       (u32, 0)
;;;;   [280..407] cbfold-bank[0..63] (64 x u16)
;;;;   [408..663] cbfold-word[0..63] (64 x u32)
;;;;   [664..664+blob-len-1] raw host shader payload bytes

(defmacro +progs-disk-cap+ () 1052672)
(defmacro +progs-disk-payload-cap+ () 1048576)
(defmacro +progs-disk-hdr-bytes+ () 664)
(defmacro +progs-disk-hdr-version+ () 2)

(define-host-setting "SHADER_CACHE" "DIR"
  "persistent on-disk shader cache directory, or 0/off/false/none to disable (default <fs-root>/shader-cache)"
  :when (:os :unix :win32))

(defhost host-blobcache-kit-get ((kit u64) (key-lo u64) (key-hi u64)
                                 (dst (simple-array (unsigned-byte 8) (1052672)))
                                 (cap u32)) s32
  (declare (ignore kit key-lo key-hi dst cap))
  0)

(defhost host-blobcache-kit-put ((kit u64) (key-lo u64) (key-hi u64)
                                 (src (simple-array (unsigned-byte 8) (1052672)))
                                 (len u32)) s32
  (declare (ignore kit key-lo key-hi src len))
  0)

(defstruct (progs-disk-meta (:conc-name pdk-))
  (mask 0 :type u64)
  (extra 0 :type u64)
  (corner 0 :type u32)
  (nunits 0 :type u32)
  (blob-len 0 :type u32)
  (units (make-array 20 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (20)))
  (unit-bindless (make-array 20 :element-type 'u64 :initial-element 0) :type (simple-array u64 (20)))
  (cbfold-n 0 :type u32)
  (cbfold-bank (make-array 64 :element-type 'u16 :initial-element 0) :type (simple-array u16 (64)))
  (cbfold-word (make-array 64 :element-type 'u32 :initial-element 0) :type (simple-array u32 (64)))
  (hits 0 :type u32)
  (misses 0 :type u32)
  (saves 0 :type u32))

(declaim (type (simple-array (unsigned-byte 8) (1052672)) *progs-disk-buf*)
         (type (simple-array (unsigned-byte 8) (1048576)) *progs-disk-payload*)
         (type progs-disk-meta *progs-disk-meta*))
(defparameter *progs-disk-buf* (make-array 1052672 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *progs-disk-payload* (make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *progs-disk-meta* (make-progs-disk-meta))

(defun progs-disk-reset ()
  "Reset unpacked metadata and persistent disk cache statistics."
  (let ((m *progs-disk-meta*))
    (setf (pdk-mask m) 0 (pdk-extra m) 0 (pdk-corner m) 0 (pdk-nunits m) 0 (pdk-blob-len m) 0
          (pdk-cbfold-n m) 0
          (pdk-hits m) 0 (pdk-misses m) 0 (pdk-saves m) 0)
    (dotimes (u 20)
      (setf (aref (pdk-units m) u) #xFFFFFFFF
            (aref (pdk-unit-bindless m) u) 0))
    (dotimes (i 64)
      (setf (aref (pdk-cbfold-bank m) i) 0
            (aref (pdk-cbfold-word m) i) 0)))
  nil)

(defun progs-disk-mix64 (h v)
  "Fold 64-bit word V into hash state H using SplitMix64 avalanche and FNV-1a prime."
  (declare (type u64 h v))
  (let ((x (wrap 64 (+ v #x9E3779B97F4A7C15))))
    (declare (type u64 x))
    (setq x (wrap 64 (* (logxor x (ash x -30)) #xBF58476D1CE4E5B9)))
    (setq x (wrap 64 (* (logxor x (ash x -27)) #x94D049BB133111EB)))
    (setq x (logxor x (ash x -31)))
    (wrap 64 (* (logxor h x) #x100000001B3))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *progs-disk-kit* nil "PROGS-DISK-KIT's id, once it was asked for")
  (defun progs-disk-kit-id ()
    "at build time, the first 64 bits of the digest of ctil and of every file it read (%INPUT-DIGEST). The lowerings, the
     plans and the tables that make a host shader are among them, so a kit never finds a shader that another translator
     kept. ctil expands what asks for it after the kit's last file is read; one id serves the run, for its loads and its
     saves are to agree"
    (or *progs-disk-kit* (setq *progs-disk-kit* (parse-integer (subseq (%input-digest "shader-cache") 0 16) :radix 16))))
  (defun progs-disk-backend-id (tag)
    "at build time, TAG (a back end's name and its blobs' format) folded with the machine's name"
    (let ((h tag) (name (symbol-name (or (getf (core:find-model 'core::build nil) :machine) :generic))))
      (dotimes (i (length name) h)
        (setq h (logand (* (logxor h (char-code (char name i))) #x100000001B3) #xFFFFFFFFFFFFFFFF))))))

(defmacro progs-disk-kit () "the folder of this kit's shaders in the cache: what it was made of" (progs-disk-kit-id))

(defun progs-disk-key-lo (backend-id limits-hash stage state-key guest-hash guest-bytes)
  "Low 64 bits of the guest-address-independent 128-bit persistent program cache key."
  (declare (type u64 backend-id limits-hash state-key guest-hash guest-bytes) (type u8 stage))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (setq h (progs-disk-mix64 h backend-id))
    (setq h (progs-disk-mix64 h limits-hash))
    (setq h (progs-disk-mix64 h stage))
    (setq h (progs-disk-mix64 h state-key))
    (setq h (progs-disk-mix64 h guest-hash))
    (setq h (progs-disk-mix64 h guest-bytes))
    (progs-disk-mix64 h #x0123456789ABCDEF)))

(defun progs-disk-key-hi (backend-id limits-hash stage state-key guest-hash guest-bytes)
  "High 64 bits of the guest-address-independent 128-bit persistent program cache key."
  (declare (type u64 backend-id limits-hash state-key guest-hash guest-bytes) (type u8 stage))
  (let ((h #x84222325CBF29CE4))
    (declare (type u64 h))
    (setq h (progs-disk-mix64 h guest-bytes))
    (setq h (progs-disk-mix64 h guest-hash))
    (setq h (progs-disk-mix64 h state-key))
    (setq h (progs-disk-mix64 h stage))
    (setq h (progs-disk-mix64 h limits-hash))
    (setq h (progs-disk-mix64 h backend-id))
    (progs-disk-mix64 h #xFEDCBA9876543210)))

(defun progs-disk-put-u16 (buf off v)
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf) (type u32 off v))
  (setf (aref buf off) (logand v #xFF)
        (aref buf (+ off 1)) (logand (ash v -8) #xFF))
  nil)

(defun progs-disk-get-u16 (buf off)
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf) (type u32 off))
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)))

(defun progs-disk-put-u32 (buf off v)
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf) (type u32 off v))
  (setf (aref buf off) (logand v #xFF)
        (aref buf (+ off 1)) (logand (ash v -8) #xFF)
        (aref buf (+ off 2)) (logand (ash v -16) #xFF)
        (aref buf (+ off 3)) (logand (ash v -24) #xFF))
  nil)

(defun progs-disk-get-u32 (buf off)
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf) (type u32 off))
  (logior (aref buf off)
          (ash (aref buf (+ off 1)) 8)
          (ash (aref buf (+ off 2)) 16)
          (ash (aref buf (+ off 3)) 24)))

(defun progs-disk-put-u64 (buf off v)
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf) (type u32 off) (type u64 v))
  (progs-disk-put-u32 buf off (logand v #xFFFFFFFF))
  (progs-disk-put-u32 buf (+ off 4) (logand (ash v -32) #xFFFFFFFF))
  nil)

(defun progs-disk-get-u64 (buf off)
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf) (type u32 off))
  (logior (progs-disk-get-u32 buf off)
          (ash (progs-disk-get-u32 buf (+ off 4)) 32)))

(defun progs-disk-pack (buf cap mask extra corner nunits units unit-bindless payload payload-len)
  "Pack shader metadata and PAYLOAD[0..PAYLOAD-LEN-1] into BUF -> total packed bytes, or 0 on error."
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf)
           (type (simple-array u32 (20)) units)
           (type (simple-array u64 (20)) unit-bindless)
           (type (simple-array (unsigned-byte 8) (1048576)) payload)
           (type u64 mask extra)
           (type u32 cap corner nunits payload-len))
  (let* ((m *progs-disk-meta*)
         (ncb (pdk-cbfold-n m))
         (cbb (pdk-cbfold-bank m))
         (cbw (pdk-cbfold-word m)))
    (declare (type u32 ncb))
    (when (or (> nunits 20)
              (> ncb 64)
              (= payload-len 0)
              (> payload-len (+progs-disk-payload-cap+))
              (> (+ (+progs-disk-hdr-bytes+) payload-len) cap)
              (> (+ (+progs-disk-hdr-bytes+) payload-len) (+progs-disk-cap+)))
      (return-from progs-disk-pack 0))
    (progs-disk-put-u64 buf 0 mask)
    (progs-disk-put-u64 buf 8 extra)
    (progs-disk-put-u32 buf 16 corner)
    (progs-disk-put-u32 buf 20 nunits)
    (progs-disk-put-u32 buf 24 payload-len)
    (progs-disk-put-u32 buf 28 (+progs-disk-hdr-version+))
    (dotimes (u 20)
      (progs-disk-put-u32 buf (+ 32 (* u 4)) (if (< u nunits) (aref units u) #xFFFFFFFF))
      (progs-disk-put-u64 buf (+ 112 (* u 8)) (if (< u nunits) (aref unit-bindless u) 0)))
    (progs-disk-put-u32 buf 272 ncb)
    (progs-disk-put-u32 buf 276 0)
    (dotimes (i 64)
      (progs-disk-put-u16 buf (+ 280 (* i 2)) (if (< i ncb) (aref cbb i) 0))
      (progs-disk-put-u32 buf (+ 408 (* i 4)) (if (< i ncb) (aref cbw i) 0)))
    (dotimes (i payload-len)
      (setf (aref buf (+ (+progs-disk-hdr-bytes+) i)) (aref payload i)))
    (+ (+progs-disk-hdr-bytes+) payload-len)))

(defun progs-disk-unpack (buf total-len dst-payload dst-cap)
  "Unpack BUF[0..TOTAL-LEN-1] into *PROGS-DISK-META* and DST-PAYLOAD -> payload byte length, or 0 if invalid."
  (declare (type (simple-array (unsigned-byte 8) (1052672)) buf)
           (type (simple-array (unsigned-byte 8) (1048576)) dst-payload)
           (type u32 total-len dst-cap))
  (when (or (< total-len (+progs-disk-hdr-bytes+))
            (> total-len (+progs-disk-cap+)))
    (return-from progs-disk-unpack 0))
  (let* ((mask (progs-disk-get-u64 buf 0))
         (extra (progs-disk-get-u64 buf 8))
         (corner (progs-disk-get-u32 buf 16))
         (nunits (progs-disk-get-u32 buf 20))
         (blob-len (progs-disk-get-u32 buf 24))
         (ver (progs-disk-get-u32 buf 28))
         (ncb (progs-disk-get-u32 buf 272)))
    (declare (type u64 mask extra) (type u32 corner nunits blob-len ver ncb))
    (when (or (/= ver (+progs-disk-hdr-version+))
              (> nunits 20)
              (> ncb 64)
              (= blob-len 0)
              (> blob-len dst-cap)
              (> blob-len (+progs-disk-payload-cap+))
              (/= (+ (+progs-disk-hdr-bytes+) blob-len) total-len))
      (return-from progs-disk-unpack 0))
    (let ((m *progs-disk-meta*))
      (setf (pdk-mask m) mask
            (pdk-extra m) extra
            (pdk-corner m) corner
            (pdk-nunits m) nunits
            (pdk-blob-len m) blob-len
            (pdk-cbfold-n m) ncb)
      (dotimes (u 20)
        (setf (aref (pdk-units m) u) (progs-disk-get-u32 buf (+ 32 (* u 4)))
              (aref (pdk-unit-bindless m) u) (progs-disk-get-u64 buf (+ 112 (* u 8)))))
      (dotimes (i 64)
        (setf (aref (pdk-cbfold-bank m) i) (if (< i ncb) (progs-disk-get-u16 buf (+ 280 (* i 2))) 0)
              (aref (pdk-cbfold-word m) i) (if (< i ncb) (progs-disk-get-u32 buf (+ 408 (* i 4))) 0))))
    (dotimes (i blob-len)
      (setf (aref dst-payload i) (aref buf (+ (+progs-disk-hdr-bytes+) i))))
    blob-len))

(defun progs-disk-load (key-lo key-hi dst-payload dst-cap)
  "Load a cached shader blob for (KEY-LO, KEY-HI) into *PROGS-DISK-META* and DST-PAYLOAD -> payload bytes, or 0."
  (declare (type u64 key-lo key-hi)
           (type (simple-array (unsigned-byte 8) (1048576)) dst-payload)
           (type u32 dst-cap))
  (let ((got (host-blobcache-kit-get (progs-disk-kit) key-lo key-hi *progs-disk-buf* (+progs-disk-cap+))))
    (declare (type s32 got))
    (when (<= got 0)
      (setf (pdk-misses *progs-disk-meta*) (+ (pdk-misses *progs-disk-meta*) 1))
      (return-from progs-disk-load 0))
    (let ((plen (progs-disk-unpack *progs-disk-buf* got dst-payload dst-cap)))
      (declare (type u32 plen))
      (if (> plen 0)
          (setf (pdk-hits *progs-disk-meta*) (+ (pdk-hits *progs-disk-meta*) 1))
          (setf (pdk-misses *progs-disk-meta*) (+ (pdk-misses *progs-disk-meta*) 1)))
      plen)))

(defun progs-disk-save (key-lo key-hi mask extra corner nunits units unit-bindless payload payload-len)
  "Pack and persist shader metadata + PAYLOAD[0..PAYLOAD-LEN-1] under (KEY-LO, KEY-HI) -> 1 on success, else 0."
  (declare (type u64 key-lo key-hi mask extra)
           (type (simple-array u32 (20)) units)
           (type (simple-array u64 (20)) unit-bindless)
           (type (simple-array (unsigned-byte 8) (1048576)) payload)
           (type u32 corner nunits payload-len))
  (let ((total (progs-disk-pack *progs-disk-buf* (+progs-disk-cap+)
                                mask extra corner nunits units unit-bindless payload payload-len)))
    (declare (type u32 total))
    (when (= total 0)
      (return-from progs-disk-save 0))
    (let ((ok (host-blobcache-kit-put (progs-disk-kit) key-lo key-hi *progs-disk-buf* total)))
      (declare (type s32 ok))
      (if (> ok 0)
          (progn
            (setf (pdk-saves *progs-disk-meta*) (+ (pdk-saves *progs-disk-meta*) 1))
            1)
          0))))

(defun progs-disk-apply-meta (i)
  "Copy unpacked *PROGS-DISK-META* corner/unit tables into *PROGS* slot I."
  (declare (type u32 i))
  (let* ((m *progs-disk-meta*)
         (n (pdk-nunits m)))
    (declare (type u32 n))
    (progs-set-corner i (pdk-corner m))
    (dotimes (u n)
      (progs-set-unit i u (aref (pdk-units m) u))
      (progs-set-unit-bindless i u (aref (pdk-unit-bindless m) u))))
  nil)

(defun progs-disk-save-entry (key-lo key-hi i nunits payload payload-len)
  "Persist *PROGS* slot I metadata and PAYLOAD[0..PAYLOAD-LEN-1] under (KEY-LO, KEY-HI) -> 1 on success, else 0."
  (declare (type u64 key-lo key-hi)
           (type u32 i nunits payload-len)
           (type (simple-array (unsigned-byte 8) (1048576)) payload))
  (when (> nunits 20)
    (return-from progs-disk-save-entry 0))
  (let ((m *progs-disk-meta*))
    (dotimes (u 20)
      (setf (aref (pdk-units m) u) (if (< u nunits) (progs-unit i u) #xFFFFFFFF)
            (aref (pdk-unit-bindless m) u) (if (< u nunits) (progs-unit-bindless i u) 0)))
    (progs-disk-save key-lo key-hi (progs-mask i) (progs-extra i) (progs-corner i)
                     nunits (pdk-units m) (pdk-unit-bindless m) payload payload-len)))

;;;; Backend-neutral async shader/PSO compile job ring.
;;;;
;;;; Fixed-size, zero-allocation FIFO ring with 128-bit (key-lo, key-hi) + stage
;;;; deduplication so duplicate cold draw requests do not enqueue redundant
;;;; compiles. When *PROGS-ASYNC-ENABLED* is 0 (deterministic mode default),
;;;; PROGS-ASYNC-ENQUEUE records a sync bypass and returns +PROGS-ASYNC-CAP+
;;;; so callers compile synchronously and stay byte-identical.

(defmacro +progs-async-cap+ () 256)
(defmacro +progs-async-mask+ () 255)
(defmacro +progs-async-ht-cap+ () 512)
(defmacro +progs-async-ht-mask+ () 511)

(defmacro +progs-async-state-idle+ () 0)
(defmacro +progs-async-state-queued+ () 1)
(defmacro +progs-async-state-compiling+ () 2)
(defmacro +progs-async-state-ready+ () 3)
(defmacro +progs-async-state-failed+ () 4)

(defstruct (progs-async (:conc-name paq-))
  (key-lo (make-array 256 :element-type 'u64 :initial-element 0) :type (simple-array u64 (256)))
  (key-hi (make-array 256 :element-type 'u64 :initial-element 0) :type (simple-array u64 (256)))
  (stage (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (state (make-array 256 :element-type 'u8 :initial-element 0) :type (simple-array u8 (256)))
  (handle (make-array 256 :element-type 'u64 :initial-element 0) :type (simple-array u64 (256)))
  (error-code (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (ht (make-array 512 :element-type 'u32 :initial-element 256) :type (simple-array u32 (512)))
  (write 0 :type u32)
  (read 0 :type u32)
  (queued-count 0 :type u32)
  (compiling-count 0 :type u32)
  (enqueued 0 :type u32)
  (dedup-hits 0 :type u32)
  (completed 0 :type u32)
  (failed 0 :type u32)
  (evicted 0 :type u32)
  (full 0 :type u32)
  (sync-bypasses 0 :type u32))

(declaim (type progs-async *progs-async*) (type u32 *progs-async-enabled*))
(defparameter *progs-async* (make-progs-async))
(defparameter *progs-async-enabled* 0)    ; 0: deterministic synchronous fallback, non-zero: async enqueue enabled

(defun progs-async-hash-bucket (key-lo key-hi stage)
  "0..511 open-addressed hash bucket for (KEY-LO, KEY-HI, STAGE)."
  (declare (type u64 key-lo key-hi) (type u8 stage))
  (let ((h (progs-disk-mix64 (progs-disk-mix64 key-lo key-hi) stage)))
    (declare (type u64 h))
    (logand (ash h -32) (+progs-async-ht-mask+))))

(defun progs-async-ht-insert (q slot key-lo key-hi stage)
  (declare (type progs-async q) (type u32 slot) (type u64 key-lo key-hi) (type u8 stage))
  (let ((ht (paq-ht q))
        (b (progs-async-hash-bucket key-lo key-hi stage)))
    (declare (type u32 b))
    (dotimes (step (+progs-async-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (or (= cur (+progs-async-cap+)) (= cur slot))
          (setf (aref ht b) slot)
          (return-from progs-async-ht-insert nil)))
      (setq b (logand (+ b 1) (+progs-async-ht-mask+)))))
  nil)

(defun progs-async-ht-remove (q slot key-lo key-hi stage)
  "Remove SLOT from paq-ht using backward-shift deletion so no tombstones accumulate."
  (declare (type progs-async q) (type u32 slot) (type u64 key-lo key-hi) (type u8 stage))
  (let ((ht (paq-ht q))
        (b (progs-async-hash-bucket key-lo key-hi stage))
        (hole (+progs-async-ht-cap+)))
    (declare (type u32 b hole))
    (dotimes (step (+progs-async-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type u32 cur))
        (when (= cur (+progs-async-cap+)) (return-from progs-async-ht-remove nil))
        (when (= cur slot) (setq hole b) (return)))
      (setq b (logand (+ b 1) (+progs-async-ht-mask+))))
    (when (< hole (+progs-async-ht-cap+))
      (setf (aref ht hole) (+progs-async-cap+))
      (let ((cur-b (logand (+ hole 1) (+progs-async-ht-mask+))))
        (declare (type u32 cur-b))
        (dotimes (step (+progs-async-ht-cap+))
          (declare (ignore step))
          (let ((e (aref ht cur-b)))
            (declare (type u32 e))
            (when (= e (+progs-async-cap+)) (return))
            (let* ((home (progs-async-hash-bucket (aref (paq-key-lo q) e)
                                                  (aref (paq-key-hi q) e)
                                                  (aref (paq-stage q) e)))
                   (dist-cur (logand (- cur-b home) (+progs-async-ht-mask+)))
                   (dist-hole (logand (- hole home) (+progs-async-ht-mask+))))
              (declare (type u32 home dist-cur dist-hole))
              (when (< dist-hole dist-cur)
                (setf (aref ht hole) e
                      (aref ht cur-b) (+progs-async-cap+)
                      hole cur-b))))
          (setq cur-b (logand (+ cur-b 1) (+progs-async-ht-mask+)))))))
  nil)

(defun progs-async-reset ()
  "Clear all async shader/PSO compile ring entries, lookup table, cursors, and counters."
  (let ((q *progs-async*))
    (dotimes (i (+progs-async-cap+))
      (setf (aref (paq-key-lo q) i) 0
            (aref (paq-key-hi q) i) 0
            (aref (paq-stage q) i) 0
            (aref (paq-state q) i) (+progs-async-state-idle+)
            (aref (paq-handle q) i) 0
            (aref (paq-error-code q) i) 0))
    (dotimes (b (+progs-async-ht-cap+))
      (setf (aref (paq-ht q) b) (+progs-async-cap+)))
    (setf (paq-write q) 0
          (paq-read q) 0
          (paq-queued-count q) 0
          (paq-compiling-count q) 0
          (paq-enqueued q) 0
          (paq-dedup-hits q) 0
          (paq-completed q) 0
          (paq-failed q) 0
          (paq-evicted q) 0
          (paq-full q) 0
          (paq-sync-bypasses q) 0))
  nil)

(defun progs-async-find (key-lo key-hi stage)
  "Look up (KEY-LO, KEY-HI, STAGE) -> slot index 0..255, or +PROGS-ASYNC-CAP+ if absent."
  (declare (type u64 key-lo key-hi) (type u8 stage))
  (let* ((q *progs-async*)
         (ht (paq-ht q))
         (b (progs-async-hash-bucket key-lo key-hi stage)))
    (declare (type u32 b))
    (dotimes (step (+progs-async-ht-cap+) (+progs-async-cap+))
      (declare (ignore step))
      (let ((slot (aref ht b)))
        (declare (type u32 slot))
        (when (= slot (+progs-async-cap+))
          (return-from progs-async-find (+progs-async-cap+)))
        (when (and (= (aref (paq-key-lo q) slot) key-lo)
                   (= (aref (paq-key-hi q) slot) key-hi)
                   (= (aref (paq-stage q) slot) stage))
          (return-from progs-async-find slot)))
      (setq b (logand (+ b 1) (+progs-async-ht-mask+))))))

(defun progs-async-enqueue (key-lo key-hi stage)
  "Enqueue a cold shader/PSO compile job for (KEY-LO, KEY-HI, STAGE) -> slot index 0..255.
   Returns an existing slot index on duplicate key (dedup), or +PROGS-ASYNC-CAP+ when
   *PROGS-ASYNC-ENABLED* is 0 (deterministic synchronous fallback) or all slots are active."
  (declare (type u64 key-lo key-hi) (type u8 stage))
  (let ((q *progs-async*))
    (when (= *progs-async-enabled* 0)
      (setf (paq-sync-bypasses q) (+ (paq-sync-bypasses q) 1))
      (return-from progs-async-enqueue (+progs-async-cap+)))
    (let ((existing (progs-async-find key-lo key-hi stage)))
      (declare (type u32 existing))
      (when (< existing (+progs-async-cap+))
        (setf (paq-dedup-hits q) (+ (paq-dedup-hits q) 1))
        (return-from progs-async-enqueue existing)))
    (let ((slot (+progs-async-cap+))
          (reclaim (+progs-async-cap+))
          (cur (paq-write q)))
      (declare (type u32 slot reclaim cur))
      (dotimes (step (+progs-async-cap+))
        (declare (ignore step))
        (let ((st (aref (paq-state q) cur)))
          (declare (type u8 st))
          (when (= st (+progs-async-state-idle+))
            (setq slot cur)
            (return))
          (when (and (= reclaim (+progs-async-cap+))
                     (or (= st (+progs-async-state-ready+))
                         (= st (+progs-async-state-failed+))))
            (setq reclaim cur)))
        (setq cur (logand (+ cur 1) (+progs-async-mask+))))
      (when (= slot (+progs-async-cap+))
        (when (= reclaim (+progs-async-cap+))
          (setf (paq-full q) (+ (paq-full q) 1))
          (return-from progs-async-enqueue (+progs-async-cap+)))
        (setq slot reclaim)
        (progs-async-ht-remove q slot
                               (aref (paq-key-lo q) slot)
                               (aref (paq-key-hi q) slot)
                               (aref (paq-stage q) slot))
        (setf (paq-evicted q) (+ (paq-evicted q) 1)))
      (setf (aref (paq-key-lo q) slot) key-lo
            (aref (paq-key-hi q) slot) key-hi
            (aref (paq-stage q) slot) stage
            (aref (paq-state q) slot) (+progs-async-state-queued+)
            (aref (paq-handle q) slot) 0
            (aref (paq-error-code q) slot) 0)
      (progs-async-ht-insert q slot key-lo key-hi stage)
      (setf (paq-write q) (logand (+ slot 1) (+progs-async-mask+))
            (paq-queued-count q) (+ (paq-queued-count q) 1)
            (paq-enqueued q) (+ (paq-enqueued q) 1))
      slot)))

(defun progs-async-poll (key-lo key-hi stage)
  "Return the current state constant (+PROGS-ASYNC-STATE-*+) for (KEY-LO, KEY-HI, STAGE)."
  (declare (type u64 key-lo key-hi) (type u8 stage))
  (let ((slot (progs-async-find key-lo key-hi stage)))
    (declare (type u32 slot))
    (if (< slot (+progs-async-cap+))
        (aref (paq-state *progs-async*) slot)
        (+progs-async-state-idle+))))

(defun progs-async-state (slot)
  (declare (type u32 slot))
  (if (< slot (+progs-async-cap+))
      (aref (paq-state *progs-async*) slot)
      (+progs-async-state-idle+)))

(defun progs-async-handle (slot)
  (declare (type u32 slot))
  (if (< slot (+progs-async-cap+))
      (aref (paq-handle *progs-async*) slot)
      0))

(defun progs-async-error (slot)
  (declare (type u32 slot))
  (if (< slot (+progs-async-cap+))
      (aref (paq-error-code *progs-async*) slot)
      0))

(defun progs-async-take-next ()
  "Claim the oldest queued compile job, transitioning it to compiling -> slot index, or +PROGS-ASYNC-CAP+."
  (let ((q *progs-async*))
    (when (= (paq-queued-count q) 0)
      (return-from progs-async-take-next (+progs-async-cap+)))
    (let ((cur (paq-read q)))
      (declare (type u32 cur))
      (dotimes (step (+progs-async-cap+) (+progs-async-cap+))
        (declare (ignore step))
        (when (= (aref (paq-state q) cur) (+progs-async-state-queued+))
          (setf (aref (paq-state q) cur) (+progs-async-state-compiling+)
                (paq-queued-count q) (- (paq-queued-count q) 1)
                (paq-compiling-count q) (+ (paq-compiling-count q) 1)
                (paq-read q) (logand (+ cur 1) (+progs-async-mask+)))
          (return-from progs-async-take-next cur))
        (setq cur (logand (+ cur 1) (+progs-async-mask+)))))))

(defun progs-async-complete (slot handle)
  "Mark queued/compiling SLOT as ready with compiled HANDLE -> 1 on transition, else 0."
  (declare (type u32 slot) (type u64 handle))
  (when (>= slot (+progs-async-cap+))
    (return-from progs-async-complete 0))
  (let* ((q *progs-async*)
         (st (aref (paq-state q) slot)))
    (declare (type u8 st))
    (cond
      ((= st (+progs-async-state-compiling+))
       (setf (paq-compiling-count q) (- (paq-compiling-count q) 1)))
      ((= st (+progs-async-state-queued+))
       (setf (paq-queued-count q) (- (paq-queued-count q) 1)))
      (t (return-from progs-async-complete 0)))
    (setf (aref (paq-state q) slot) (+progs-async-state-ready+)
          (aref (paq-handle q) slot) handle
          (aref (paq-error-code q) slot) 0
          (paq-completed q) (+ (paq-completed q) 1))
    1))

(defun progs-async-fail (slot error-code)
  "Mark queued/compiling SLOT as failed with ERROR-CODE -> 1 on transition, else 0."
  (declare (type u32 slot error-code))
  (when (>= slot (+progs-async-cap+))
    (return-from progs-async-fail 0))
  (let* ((q *progs-async*)
         (st (aref (paq-state q) slot)))
    (declare (type u8 st))
    (cond
      ((= st (+progs-async-state-compiling+))
       (setf (paq-compiling-count q) (- (paq-compiling-count q) 1)))
      ((= st (+progs-async-state-queued+))
       (setf (paq-queued-count q) (- (paq-queued-count q) 1)))
      (t (return-from progs-async-fail 0)))
    (setf (aref (paq-state q) slot) (+progs-async-state-failed+)
          (aref (paq-handle q) slot) 0
          (aref (paq-error-code q) slot) error-code
          (paq-failed q) (+ (paq-failed q) 1))
    1))

(defun progs-async-pending-count ()
  "Total jobs currently queued or compiling."
  (let ((q *progs-async*))
    (+ (paq-queued-count q) (paq-compiling-count q))))

(defun progs-async-stats ()
  "Log summary counters for the async shader/PSO compile queue."
  (let ((q *progs-async*))
    (host-write-string "present: progs-async enqueued ") (host-write-udec (paq-enqueued q))
    (host-write-string ", dedup ") (host-write-udec (paq-dedup-hits q))
    (host-write-string ", completed ") (host-write-udec (paq-completed q))
    (host-write-string ", failed ") (host-write-udec (paq-failed q))
    (host-write-string ", pending ") (host-write-udec (progs-async-pending-count))
    (host-write-string ", evicted ") (host-write-udec (paq-evicted q))
    (host-write-string ", full ") (host-write-udec (paq-full q))
    (host-write-string ", sync-bypass ") (host-write-udec (paq-sync-bypasses q))
    (host-newline))
  nil)

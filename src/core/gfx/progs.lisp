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
;;;;   bound     grows dynamically up to a host-RAM-derived memory ceiling;
;;;;             when the ceiling is reached, frame-age LRU evicts the oldest
;;;;             entry strictly older than the current frame (never evicting
;;;;             current-frame entries), returning its handle to free
;;;;             (*PROGS-EVICTED*) when unshared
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

;; +PROGS-ENTRIES+ is the not-found / invalid slot sentinel (+GFXC-NONE+ = #xFFFFFFFF),
;; allowing dynamic growth to any capacity bounded by probed host RAM.
(defmacro +progs-entries+ () #.+gfxc-none+)
(defmacro +progs-units+ () 32)
(defmacro +progs-win-cb-cap+ () 16)

;; Unified growable DOA program cache column layout:
;;   u64 columns [0..41]: 10 scalar u64s + 32 unit-bindless tags
;;   u32 columns [0..53]: 4 scalar u32s + 32 texture unit words + win-cb-count + win-cb-dynamic + 16 win-cb-slots
;;   n_ht = 2: HT 0 = primary (address, prefix, key^stage), HT 1 = content (hash, key^stage)
;;   Estimated host shader module footprint = 8 KiB; upper ceiling derived from host RAM / 32.
(defconstant +pgc-col-address+ 0)
(defconstant +pgc-col-prefix+ 1)
(defconstant +pgc-col-key+ 2)
(defconstant +pgc-col-hash+ 3)
(defconstant +pgc-col-start+ 4)
(defconstant +pgc-col-bytes+ 5)
(defconstant +pgc-col-serial+ 6)
(defconstant +pgc-col-handle+ 7)
(defconstant +pgc-col-mask+ 8)
(defconstant +pgc-col-extra+ 9)
(defconstant +pgc-col-unit-bindless-base+ 10)
(defconstant +pgc-u64-stride+ 42)

(defconstant +pgc-col-corner+ 0)
(defconstant +pgc-col-in-mask+ 1)
(defconstant +pgc-col-unit-mask+ 2)
(defconstant +pgc-col-entry-gen+ 3)
(defconstant +pgc-col-units-base+ 4)
(defconstant +pgc-col-win-cb-count+ 36)
(defconstant +pgc-col-win-cb-dynamic+ 37)
(defconstant +pgc-col-win-cb-slots-base+ 38)
(defconstant +pgc-u32-stride+ 54)

(defconstant +pgc-ht-primary+ 0)
(defconstant +pgc-ht-hash+ 1)
(defconstant +pgc-est-obj-bytes+ 8192)
(defconstant +pgc-ram-div+ 32)
(defconstant +pgc-init-cap+ 256)

(defmacro define-progs-soa-struct (name conc &rest specs)
  "Define a PROGS SoA struct: (:arr SLOT N ELEM-TYPE [INIT]) expands to a typed fixed-size array slot."
  `(defstruct (,name (:conc-name ,conc))
     ,@(mapcar (lambda (spec)
                 (if (and (consp spec) (eq (car spec) :arr))
                     (destructuring-bind (slot n ty &optional (init 0)) (cdr spec)
                       `(,slot (make-array ,n :element-type ',ty :initial-element ,init)
                         :type (simple-array ,ty (,n))))
                     spec))
               specs)))

(define-progs-soa-struct progs pgc-
  (tab 0 :type u32)                                                       ; growable DOA table ID (0 = unallocated)
  (count 0 :type u32) (next 0 :type u32)
  (hits 0 :type u32) (made 0 :type u32) (failed 0 :type u32) (written 0 :type u32) (evicted 0 :type u32)
  (hash-hits 0 :type u32) (prestored 0 :type u32)
  ;; cumulative, current-frame, and last-completed-frame u64 counters
  (total-hits 0 :type u64) (total-misses 0 :type u64) (total-created 0 :type u64) (total-evicted 0 :type u64)
  (frame-hits 0 :type u64) (frame-misses 0 :type u64) (frame-created 0 :type u64) (frame-evicted 0 :type u64)
  (last-hits 0 :type u64) (last-misses 0 :type u64) (last-created 0 :type u64) (last-evicted 0 :type u64)
  (:arr last 6 u32 #.+gfxc-none+)
  (:arr why-counts 256 u32)
  (gen 1 :type u64) (submit-gen 1 :type u64) (reset-gen 1 :type u32) (code-gen 1 :type u32))

(declaim (type progs *progs*) (type u64 *progs-evicted*) (type u32 *progs-verbose*))
(defparameter *progs* (make-progs))
(defparameter *progs-evicted* 0)        ; the handle of the entry PROGS-STORE took over, 0 for none
(defparameter *progs-verbose* 0)        ; non-zero: log shader translation refusals in PROGS-NOTE-REFUSAL

(defun progs-ensure ()
  "Lazily open the growable DOA table backing *PROGS* -> table ID."
  (let* ((c *progs*) (tab (pgc-tab c)))
    (declare (type u32 tab))
    (when (= tab 0)
      (setq tab (host-gfxcache-open +pgc-u64-stride+ +pgc-u32-stride+ 2
                                    +pgc-init-cap+ +pgc-est-obj-bytes+ +pgc-ram-div+))
      (setf (pgc-tab c) tab))
    tab))

(defun progs-count ()
  "Current high-water slot count in *PROGS*."
  (pgc-count *progs*))

(defun progs-live ()
  "Current number of live entries in *PROGS*."
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (= tab 0) 0 (host-gfxcache-live tab))))

(defun progs-cap ()
  "Current allocated slot capacity of *PROGS*."
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (= tab 0) 0 (host-gfxcache-cap tab))))

(defun progs-budget ()
  "Active memory ceiling in bytes for *PROGS* (derived from probed host RAM)."
  (host-gfxcache-budget (progs-ensure)))

(defun progs-set-budget (max-bytes)
  "Set memory ceiling MAX-BYTES on *PROGS* (0 restores host-RAM-derived default)."
  (declare (type u64 max-bytes))
  (host-gfxcache-set-budget (progs-ensure) max-bytes)
  nil)

(defun progs-entry-bytes ()
  "Accounted memory bytes per entry in *PROGS*."
  (host-gfxcache-entry-bytes (progs-ensure)))

(defun progs-primary-hash (address prefix k)
  "64-bit hash key for primary lookup (ADDRESS, PREFIX, KEY^STAGE)."
  (declare (type u64 address prefix k))
  (logxor (ash address -4) (logxor (ash prefix -4) k)))

(defun progs-content-hash (hash k)
  "64-bit hash key for content lookup (HASH, KEY^STAGE)."
  (declare (type u64 hash k))
  (logxor hash (wrap 64 (* k #x9E3779B97F4A7C15))))

(defun progs-handle-shared-p (c skip-idx handle)
  "1 when any live slot other than SKIP-IDX also holds host shader HANDLE, else 0."
  (declare (type progs c) (type u32 skip-idx) (type u64 handle))
  (when (= handle 0) (return-from progs-handle-shared-p 0))
  (let ((tab (pgc-tab c)) (n (pgc-count c)))
    (declare (type u32 tab n))
    (when (= tab 0) (return-from progs-handle-shared-p 0))
    (dotimes (j n 0)
      (when (and (/= j skip-idx)
                 (= (host-gfxcache-alive tab j) 1)
                 (= (host-gfxcache-get64 tab j +pgc-col-handle+) handle))
        (return-from progs-handle-shared-p 1)))))

(defun progs-handle-first-p (idx)
  "1 when slot IDX holds a non-zero host shader handle not already present in an earlier slot J < IDX, else 0."
  (declare (type u32 idx))
  (let* ((c *progs*) (tab (pgc-tab c)))
    (declare (type u32 tab))
    (when (or (= tab 0) (>= idx (pgc-count c)) (= (host-gfxcache-alive tab idx) 0))
      (return-from progs-handle-first-p 0))
    (let ((h (host-gfxcache-get64 tab idx +pgc-col-handle+)))
      (declare (type u64 h))
      (when (= h 0) (return-from progs-handle-first-p 0))
      (dotimes (j idx 1)
        (when (and (= (host-gfxcache-alive tab j) 1)
                   (= (host-gfxcache-get64 tab j +pgc-col-handle+) h))
          (return-from progs-handle-first-p 0))))))

(defun progs-note-hit ()
  "Record a program cache hit in cumulative and current-frame u64 counters."
  (let ((c *progs*))
    (setf (pgc-total-hits c) (wrap 64 (+ (pgc-total-hits c) 1))
          (pgc-frame-hits c) (wrap 64 (+ (pgc-frame-hits c) 1))))
  nil)

(defun progs-note-miss ()
  "Record a program cache miss in cumulative and current-frame u64 counters."
  (let ((c *progs*))
    (setf (pgc-total-misses c) (wrap 64 (+ (pgc-total-misses c) 1))
          (pgc-frame-misses c) (wrap 64 (+ (pgc-frame-misses c) 1))))
  nil)

(defun progs-note-created ()
  "Record a newly created program module in cumulative and current-frame u64 counters."
  (let ((c *progs*))
    (setf (pgc-total-created c) (wrap 64 (+ (pgc-total-created c) 1))
          (pgc-frame-created c) (wrap 64 (+ (pgc-frame-created c) 1))))
  nil)

(defun progs-note-evicted ()
  "Record an evicted program slot in cumulative and current-frame u64 counters."
  (let ((c *progs*))
    (setf (pgc-total-evicted c) (wrap 64 (+ (pgc-total-evicted c) 1))
          (pgc-frame-evicted c) (wrap 64 (+ (pgc-frame-evicted c) 1))))
  nil)

(defun progs-note-create-ns (ns)
  "Accumulate NS nanoseconds of backend program/shader module creation time."
  (declare (type u64 ns))
  (present-prog-note-create-ns ns)
  nil)

(defun progs-create-ns ()
  "Cumulative nanoseconds spent creating backend program/shader modules."
  *present-prog-create-ns*)

(defun progs-frame-create-ns ()
  "Current-frame nanoseconds spent creating backend program/shader modules."
  *present-prog-frame-create-ns*)

(defun progs-last-create-ns ()
  "Last completed frame nanoseconds spent creating backend program/shader modules."
  *present-prog-last-create-ns*)

(defun progs-frame-roll ()
  "Snapshot current-frame program counters into last-frame, reset per-frame accumulators, and advance LRU frame clock."
  (let ((c *progs*))
    (setf (pgc-last-hits c) (pgc-frame-hits c)
          (pgc-last-misses c) (pgc-frame-misses c)
          (pgc-last-created c) (pgc-frame-created c)
          (pgc-last-evicted c) (pgc-frame-evicted c)
          (pgc-frame-hits c) 0
          (pgc-frame-misses c) 0
          (pgc-frame-created c) 0
          (pgc-frame-evicted c) 0)
    (unless (= (pgc-tab c) 0)
      (host-gfxcache-advance-frame (pgc-tab c))))
  (present-prog-create-ns-roll)
  nil)

(defun progs-reset ()
  (let ((c *progs*))
    (unless (= (pgc-tab c) 0)
      (host-gfxcache-reset (pgc-tab c)))
    (dotimes (s 6) (setf (aref (pgc-last c) s) (+progs-entries+)))
    (dotimes (w 256) (setf (aref (pgc-why-counts c) w) 0))
    (setf (pgc-count c) 0 (pgc-next c) 0 (pgc-hits c) 0 (pgc-made c) 0 (pgc-failed c) 0 (pgc-written c) 0
          (pgc-evicted c) 0 (pgc-hash-hits c) 0 (pgc-prestored c) 0
          (pgc-total-hits c) 0 (pgc-total-misses c) 0 (pgc-total-created c) 0 (pgc-total-evicted c) 0
          (pgc-frame-hits c) 0 (pgc-frame-misses c) 0 (pgc-frame-created c) 0 (pgc-frame-evicted c) 0
          (pgc-last-hits c) 0 (pgc-last-misses c) 0 (pgc-last-created c) 0 (pgc-last-evicted c) 0
          (pgc-gen c) (+ (pgc-gen c) 1) (pgc-submit-gen c) 1
          (pgc-reset-gen c) (wrap 32 (+ (pgc-reset-gen c) 1)) (pgc-code-gen c) 1))
  (present-prog-create-ns-reset)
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
        (let ((tab (pgc-tab c)))
          (declare (type u32 tab))
          (setf (pgc-code-gen c) 1)
          (unless (= tab 0)
            (dotimes (i (pgc-count c))
              (host-gfxcache-set32 tab i +pgc-col-entry-gen+ 0))))
        (setf (pgc-code-gen c) g)))
  nil)

(defun progs-fast-hit-p (i)
  "1 when cached entry I's shader bytes cannot have changed since last verification:
   same code-gen (no shader-cache invalidation or GMMU remap) AND texcache-range-valid == 1."
  (declare (type u32 i))
  (let* ((c *progs*) (tab (pgc-tab c)))
    (declare (type u32 tab))
    (if (and (/= tab 0)
             (< i (pgc-count c))
             (= (host-gfxcache-alive tab i) 1)
             (= (host-gfxcache-get32 tab i +pgc-col-entry-gen+) (pgc-code-gen c))
             (= (texcache-range-valid (host-gfxcache-get64 tab i +pgc-col-start+)
                                      (host-gfxcache-get64 tab i +pgc-col-bytes+)
                                      (host-gfxcache-get64 tab i +pgc-col-serial+))
                1))
        (progn
          (host-gfxcache-touch tab i)
          (setf (pgc-hits c) (+ (pgc-hits c) 1))
          (progs-note-hit)
          1)
        0)))

(defun progs-find-raw (address prefix stage key)
  "Lookup entry of (ADDRESS, PREFIX, STAGE, KEY) without updating hit/miss counters -> index or +PROGS-ENTRIES+."
  (declare (type u64 address prefix key) (type u8 stage))
  (let* ((c *progs*) (tab (pgc-tab c)))
    (declare (type u32 tab))
    (when (= tab 0)
      (return-from progs-find-raw (+progs-entries+)))
    (let* ((k (logxor key stage)) (s (if (< stage 6) stage 0))
           (hint (aref (pgc-last c) s)))
      (declare (type u64 k) (type u32 s hint))
      (when (and (< hint (pgc-count c))
                 (= (host-gfxcache-alive tab hint) 1)
                 (= (host-gfxcache-get64 tab hint +pgc-col-address+) address)
                 (= (host-gfxcache-get64 tab hint +pgc-col-prefix+) prefix)
                 (= (host-gfxcache-get64 tab hint +pgc-col-key+) k))
        (host-gfxcache-touch tab hint)
        (return-from progs-find-raw hint))
      (let ((i (host-gfxcache-find3 tab +pgc-ht-primary+ (progs-primary-hash address prefix k)
                                    +pgc-col-address+ address +pgc-col-prefix+ prefix +pgc-col-key+ k)))
        (declare (type u32 i))
        (unless (= i (+progs-entries+))
          (setf (aref (pgc-last c) s) i))
        i))))

(defun progs-find (address prefix stage key)
  "the entry of this key -> its index, or +PROGS-ENTRIES+ when there is none"
  (declare (type u64 address prefix key) (type u8 stage))
  (let ((i (progs-find-raw address prefix stage key)))
    (declare (type u32 i))
    (when (= i (+progs-entries+))
      (progs-note-miss))
    i))

(defun progs-check (i hash &optional (hashed-bytes #xFFFFFFFFFFFFFFFF))
  "1 when entry I is good now for bytes hashing to HASH.
   When a bucket in entry I's range was bumped (e.g. a 4096-bucket page alias) and HASH covers
   entry I's full stored span ((<= (pgc-bytes) HASHED-BYTES)) and still matches, refresh entry I's
   serial via TEXCACHE-RANGE-NOW and return 1 instead of retranslating or leaving the bucket stale.
   Truncated hashes ((> (pgc-bytes) HASHED-BYTES)) conservatively invalidate on range-invalid buckets."
  (declare (type u32 i) (type u64 hash hashed-bytes))
  (let* ((c *progs*)
         (tab (pgc-tab c)))
    (declare (type u32 tab))
    (when (or (= tab 0) (>= i (pgc-count c)) (= (host-gfxcache-alive tab i) 0))
      (progs-note-miss)
      (return-from progs-check 0))
    (let* ((start (host-gfxcache-get64 tab i +pgc-col-start+))
           (bytes (host-gfxcache-get64 tab i +pgc-col-bytes+))
           (valid (texcache-range-valid start bytes (host-gfxcache-get64 tab i +pgc-col-serial+))))
      (declare (type u64 start bytes) (type u32 valid))
      (cond
        ((/= (host-gfxcache-get64 tab i +pgc-col-hash+) hash)
         (setf (pgc-written c) (+ (pgc-written c) 1))
         (progs-note-miss)
         0)
        ((= valid 1)
         (host-gfxcache-set32 tab i +pgc-col-entry-gen+ (pgc-code-gen c))
         (host-gfxcache-touch tab i)
         (setf (pgc-hits c) (+ (pgc-hits c) 1))
         (progs-note-hit)
         1)
        ((<= bytes hashed-bytes)
         (host-gfxcache-set64 tab i +pgc-col-serial+ (texcache-range-now start bytes))
         (host-gfxcache-set32 tab i +pgc-col-entry-gen+ (pgc-code-gen c))
         (host-gfxcache-touch tab i)
         (setf (pgc-hits c) (+ (pgc-hits c) 1))
         (progs-note-hit)
         1)
        (t
         (setf (pgc-written c) (+ (pgc-written c) 1))
         (progs-note-miss)
         0)))))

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
         (let* ((,i (progs-find ,b ,a ,stage ,key))
                (,hit (and (/= ,i (+progs-entries+))
                           (or (= (progs-fast-hit-p ,i) 1)
                               (/= (progs-check ,i (,hash-fn ,b (ldb (byte 32 0) (progs-extra ,i))
                                                             ,a (ldb (byte 32 32) (progs-extra ,i))))
                                   0))))
                (,j (if ,hit ,i ,translate-expr))
                (,h (progs-handle ,j))
                (,ss ,surf-shift))
           (declare (type u32 ,i ,j ,ss) (type u64 ,h))
           (when (< ,stage 5)
             (setf (aref ,mask-arr ,stage) (progs-mask ,j)
                   (aref ,entry-arr ,stage) ,j))
           (when (and (= ,h 0) (or (= ,ss 0) (= (logand (ash (progs-mask ,j) (- ,ss)) #xFF) 0)))
             (if ,hit
                 (,unshaded-fn 2)
                 (let ((,w ,why-expr))
                   (declare (type u32 ,w))
                   (progs-note-refusal ,b ,a ,stage ,w (progs-mask ,j))
                   (,unshaded-fn (case ,w (255 1) (254 3) (otherwise 2))))))
           ,h))))

(defun progs-store-inner (address prefix stage key hash start bytes handle mask extra skip-slot)
  "Store program translation in *PROGS*'s growable DOA table (never evicting SKIP-SLOT or current-frame entries)."
  (declare (type u64 address prefix key hash start bytes handle mask extra) (type u8 stage) (type u32 skip-slot))
  (let* ((c *progs*)
         (tab (progs-ensure))
         (found (progs-find-raw address prefix stage key))
         (k (logxor key stage))
         (i 0)
         (evicting 0)
         (old-h 0))
    (declare (type u32 tab found i evicting) (type u64 k old-h))
    (if (< found (+progs-entries+))
        (progn
          (setq i found
                old-h (host-gfxcache-get64 tab i +pgc-col-handle+))
          (host-gfxcache-touch tab i)
          (when (/= old-h 0)
            (host-gfxcache-ht-remove tab +pgc-ht-hash+ i)))
        (let ((alloc (host-gfxcache-alloc tab skip-slot)))
          (declare (type u64 alloc))
          (setq i (ldb (byte 32 0) alloc)
                evicting (ldb (byte 1 32) alloc))
          (when (= i (+progs-entries+))
            (setf *progs-evicted* 0)
            (return-from progs-store-inner (+progs-entries+)))
          (when (= evicting 1)
            (setq old-h (host-gfxcache-get64 tab i +pgc-col-handle+))
            (setf (pgc-evicted c) (+ (pgc-evicted c) 1))
            (progs-note-evicted))
          (setf (pgc-count c) (host-gfxcache-count tab))))
    (setf *progs-evicted* (if (and (/= old-h 0) (/= old-h handle) (= (progs-handle-shared-p c i old-h) 0)) old-h 0))
    (host-gfxcache-set64 tab i +pgc-col-address+ address)
    (host-gfxcache-set64 tab i +pgc-col-prefix+ prefix)
    (host-gfxcache-set64 tab i +pgc-col-key+ k)
    (host-gfxcache-set64 tab i +pgc-col-hash+ hash)
    (host-gfxcache-set64 tab i +pgc-col-start+ start)
    (host-gfxcache-set64 tab i +pgc-col-bytes+ bytes)
    (host-gfxcache-set64 tab i +pgc-col-serial+ (texcache-range-now start bytes))
    (host-gfxcache-set64 tab i +pgc-col-handle+ handle)
    (host-gfxcache-set64 tab i +pgc-col-mask+ mask)
    (host-gfxcache-set64 tab i +pgc-col-extra+ extra)
    (host-gfxcache-set32 tab i +pgc-col-corner+ 0)
    (host-gfxcache-set32 tab i +pgc-col-in-mask+ #xFFFF)
    (host-gfxcache-set32 tab i +pgc-col-unit-mask+ 0)
    (host-gfxcache-set32 tab i +pgc-col-entry-gen+ (pgc-code-gen c))
    (host-gfxcache-set32 tab i +pgc-col-win-cb-count+ 0)
    (host-gfxcache-set32 tab i +pgc-col-win-cb-dynamic+ 0)
    (when (and (= found (+progs-entries+)) (/= address 0))
      (host-gfxcache-ht-insert tab +pgc-ht-primary+ i (progs-primary-hash address prefix k)))
    (when (/= handle 0)
      (host-gfxcache-ht-insert tab +pgc-ht-hash+ i (progs-content-hash hash k)))
    (dotimes (u 32)
      (host-gfxcache-set32 tab i (+ +pgc-col-units-base+ u) #xFFFFFFFF)
      (host-gfxcache-set64 tab i (+ +pgc-col-unit-bindless-base+ u) 0))
    (dotimes (s 6)
      (when (= (aref (pgc-last c) s) i) (setf (aref (pgc-last c) s) (+progs-entries+))))
    (when (and (< stage 6) (/= address 0)) (setf (aref (pgc-last c) stage) i))
    (setf (pgc-gen c) (+ (pgc-gen c) 1))
    (if (= handle 0)
        (setf (pgc-failed c) (+ (pgc-failed c) 1))
        (progn
          (setf (pgc-made c) (+ (pgc-made c) 1))
          (progs-note-created)))
    i))

(defun progs-store (address prefix stage key hash start bytes handle mask extra)
  "a translation of this key: its bytes' HASH over BYTES from START, its module HANDLE (0: it failed), the banks it
   reads (MASK), a word of the machine's (EXTRA: what it hashed) -> its index; *PROGS-EVICTED* the handle of the
   entry it took over (0 when still referenced by another slot)"
  (declare (type u64 address prefix key hash start bytes handle mask extra) (type u8 stage))
  (progs-store-inner address prefix stage key hash start bytes handle mask extra +gfxc-none+))

(defun progs-find-by-hash (hash stage key)
  "O(1) lookup of an existing valid (non-zero handle) program entry by content (HASH, STAGE, KEY) -> index or +PROGS-ENTRIES+."
  (declare (type u64 hash key) (type u8 stage))
  (let* ((c *progs*) (tab (pgc-tab c)) (k (logxor key stage)))
    (declare (type u32 tab) (type u64 k))
    (when (= tab 0)
      (return-from progs-find-by-hash (+progs-entries+)))
    (let ((i (host-gfxcache-find2 tab +pgc-ht-hash+ (progs-content-hash hash k)
                                  +pgc-col-hash+ hash +pgc-col-key+ k)))
      (declare (type u32 i))
      (if (and (/= i (+progs-entries+)) (/= (host-gfxcache-get64 tab i +pgc-col-handle+) 0))
          i
          (+progs-entries+)))))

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
         (tab (progs-ensure))
         (alloc (host-gfxcache-alloc tab +gfxc-none+))
         (i (ldb (byte 32 0) alloc))
         (evicting (ldb (byte 1 32) alloc))
         (k (logxor key stage))
         (old-h 0))
    (declare (type u32 tab i evicting) (type u64 alloc k old-h))
    (when (= i (+progs-entries+))
      (setf *progs-evicted* 0)
      (return-from progs-prestore (+progs-entries+)))
    (when (= evicting 1)
      (setq old-h (host-gfxcache-get64 tab i +pgc-col-handle+))
      (setf (pgc-evicted c) (+ (pgc-evicted c) 1))
      (progs-note-evicted))
    (setf (pgc-count c) (host-gfxcache-count tab)
          *progs-evicted* (if (and (= evicting 1) (/= old-h 0) (/= old-h handle) (= (progs-handle-shared-p c i old-h) 0)) old-h 0))
    (host-gfxcache-set64 tab i +pgc-col-address+ 0)
    (host-gfxcache-set64 tab i +pgc-col-prefix+ 0)
    (host-gfxcache-set64 tab i +pgc-col-key+ k)
    (host-gfxcache-set64 tab i +pgc-col-hash+ hash)
    (host-gfxcache-set64 tab i +pgc-col-start+ 0)
    (host-gfxcache-set64 tab i +pgc-col-bytes+ bytes)
    (host-gfxcache-set64 tab i +pgc-col-serial+ 0)
    (host-gfxcache-set64 tab i +pgc-col-handle+ handle)
    (host-gfxcache-set64 tab i +pgc-col-mask+ mask)
    (host-gfxcache-set64 tab i +pgc-col-extra+ extra)
    (host-gfxcache-set32 tab i +pgc-col-corner+ 0)
    (host-gfxcache-set32 tab i +pgc-col-in-mask+ #xFFFF)
    (host-gfxcache-set32 tab i +pgc-col-unit-mask+ 0)
    (host-gfxcache-set32 tab i +pgc-col-entry-gen+ 0)
    (host-gfxcache-set32 tab i +pgc-col-win-cb-count+ 0)
    (host-gfxcache-set32 tab i +pgc-col-win-cb-dynamic+ 1)
    (host-gfxcache-ht-insert tab +pgc-ht-hash+ i (progs-content-hash hash k))
    (dotimes (u 32)
      (host-gfxcache-set32 tab i (+ +pgc-col-units-base+ u) #xFFFFFFFF)
      (host-gfxcache-set64 tab i (+ +pgc-col-unit-bindless-base+ u) 0))
    (dotimes (s 6)
      (when (= (aref (pgc-last c) s) i) (setf (aref (pgc-last c) s) (+progs-entries+))))
    (setf (pgc-prestored c) (+ (pgc-prestored c) 1)
          (pgc-made c) (+ (pgc-made c) 1)
          (pgc-gen c) (+ (pgc-gen c) 1))
    (progs-note-created)
    i))

(defun progs-adopt-hash (src-idx address prefix stage key start bytes)
  "Bind live guest VA (ADDRESS, PREFIX, STAGE, KEY) over [START, START+BYTES) to existing content-hash slot SRC-IDX.
   Promotes pre-translated (address=0) slots in-place with zero extra slot usage; aliases live slots at another VA
   without re-translating or duplicating the host shader handle -> bound slot index, or +PROGS-ENTRIES+ on invalid SRC-IDX."
  (declare (type u32 src-idx) (type u64 address prefix key start bytes) (type u8 stage))
  (let* ((c *progs*)
         (tab (pgc-tab c))
         (k (logxor key stage)))
    (declare (type u32 tab) (type u64 k))
    (when (or (= tab 0)
              (>= src-idx (pgc-count c))
              (= (host-gfxcache-alive tab src-idx) 0)
              (= (host-gfxcache-get64 tab src-idx +pgc-col-handle+) 0)
              (= address 0)
              (/= (host-gfxcache-get64 tab src-idx +pgc-col-key+) k))
      (setf *progs-evicted* 0)
      (return-from progs-adopt-hash (+progs-entries+)))
    (let ((found (progs-find-raw address prefix stage key)))
      (declare (type u32 found))
      (when (and (= (host-gfxcache-get64 tab src-idx +pgc-col-address+) 0)
                 (= found (+progs-entries+)))
        (host-gfxcache-set64 tab src-idx +pgc-col-address+ address)
        (host-gfxcache-set64 tab src-idx +pgc-col-prefix+ prefix)
        (host-gfxcache-set64 tab src-idx +pgc-col-start+ start)
        (host-gfxcache-set64 tab src-idx +pgc-col-bytes+ bytes)
        (host-gfxcache-set64 tab src-idx +pgc-col-serial+ (texcache-range-now start bytes))
        (host-gfxcache-set32 tab src-idx +pgc-col-entry-gen+ (pgc-code-gen c))
        (host-gfxcache-touch tab src-idx)
        (setf *progs-evicted* 0
              (pgc-hash-hits c) (+ (pgc-hash-hits c) 1)
              (pgc-gen c) (+ (pgc-gen c) 1))
        (progs-note-hit)
        (host-gfxcache-ht-insert tab +pgc-ht-primary+ src-idx (progs-primary-hash address prefix k))
        (when (< stage 6) (setf (aref (pgc-last c) stage) src-idx))
        (return-from progs-adopt-hash src-idx))
      (when (= found src-idx)
        (host-gfxcache-set64 tab src-idx +pgc-col-start+ start)
        (host-gfxcache-set64 tab src-idx +pgc-col-bytes+ bytes)
        (host-gfxcache-set64 tab src-idx +pgc-col-serial+ (texcache-range-now start bytes))
        (host-gfxcache-set32 tab src-idx +pgc-col-entry-gen+ (pgc-code-gen c))
        (host-gfxcache-touch tab src-idx)
        (setf *progs-evicted* 0
              (pgc-hash-hits c) (+ (pgc-hash-hits c) 1)
              (pgc-gen c) (+ (pgc-gen c) 1))
        (progs-note-hit)
        (when (< stage 6) (setf (aref (pgc-last c) stage) src-idx))
        (return-from progs-adopt-hash src-idx))
      ;; Cross-VA alias (or updating an existing VA entry): pass src-idx as skip-slot so it is never evicted.
      (let* ((h (host-gfxcache-get64 tab src-idx +pgc-col-handle+))
             (hash (host-gfxcache-get64 tab src-idx +pgc-col-hash+))
             (mask (host-gfxcache-get64 tab src-idx +pgc-col-mask+))
             (extra (host-gfxcache-get64 tab src-idx +pgc-col-extra+))
             (corner (host-gfxcache-get32 tab src-idx +pgc-col-corner+))
             (in-mask (host-gfxcache-get32 tab src-idx +pgc-col-in-mask+))
             (umask (host-gfxcache-get32 tab src-idx +pgc-col-unit-mask+))
             (dst (progs-store-inner address prefix stage key hash start bytes h mask extra src-idx)))
        (declare (type u64 h hash mask extra) (type u32 corner in-mask umask dst))
        (when (= dst (+progs-entries+))
          (return-from progs-adopt-hash (+progs-entries+)))
        (when (/= dst src-idx)
          (let ((wcn (host-gfxcache-get32 tab src-idx +pgc-col-win-cb-count+))
                (wcd (host-gfxcache-get32 tab src-idx +pgc-col-win-cb-dynamic+)))
            (declare (type u32 wcn wcd))
            (host-gfxcache-set32 tab dst +pgc-col-corner+ corner)
            (host-gfxcache-set32 tab dst +pgc-col-in-mask+ in-mask)
            (host-gfxcache-set32 tab dst +pgc-col-unit-mask+ umask)
            (host-gfxcache-set32 tab dst +pgc-col-win-cb-count+ wcn)
            (host-gfxcache-set32 tab dst +pgc-col-win-cb-dynamic+ wcd)
            (dotimes (cb wcn)
              (host-gfxcache-set32 tab dst (+ +pgc-col-win-cb-slots-base+ cb)
                                   (host-gfxcache-get32 tab src-idx (+ +pgc-col-win-cb-slots-base+ cb)))))
          (dotimes (u 32)
            (host-gfxcache-set32 tab dst (+ +pgc-col-units-base+ u)
                                 (host-gfxcache-get32 tab src-idx (+ +pgc-col-units-base+ u)))
            (host-gfxcache-set64 tab dst (+ +pgc-col-unit-bindless-base+ u)
                                 (host-gfxcache-get64 tab src-idx (+ +pgc-col-unit-bindless-base+ u)))))
        ;; progs-store-inner incremented pgc-made/created; aliasing reused an existing translation.
        (when (> (pgc-made c) 0)
          (setf (pgc-made c) (- (pgc-made c) 1)))
        (when (> (pgc-total-created c) 0)
          (setf (pgc-total-created c) (wrap 64 (- (pgc-total-created c) 1))))
        (when (> (pgc-frame-created c) 0)
          (setf (pgc-frame-created c) (wrap 64 (- (pgc-frame-created c) 1))))
        (setf (pgc-hash-hits c) (+ (pgc-hash-hits c) 1))
        (progs-note-hit)
        dst))))

(defun progs-gen () (pgc-gen *progs*))
(defun progs-address (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-address+))))
(defun progs-prefix (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-prefix+))))
(defun progs-key (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-key+))))
(defun progs-hash (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-hash+))))
(defun progs-serial (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-serial+))))
(defun progs-handle (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-handle+))))
(defun progs-mask (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-mask+))))
(defun progs-set-mask (i val)
  (declare (type u32 i) (type u64 val))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (unless (= tab 0) (host-gfxcache-set64 tab i +pgc-col-mask+ val)))
  nil)
(defun progs-extra (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-extra+))))
(defun progs-start (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-start+))))
(defun progs-bytes (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get64 tab i +pgc-col-bytes+))))
(defun progs-corner (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get32 tab i +pgc-col-corner+))))
(defun progs-set-corner (i val)
  (declare (type u32 i val))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (unless (= tab 0) (host-gfxcache-set32 tab i +pgc-col-corner+ val)))
  nil)
(defun progs-in-mask (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) #xFFFF (host-gfxcache-get32 tab i +pgc-col-in-mask+))))
(defun progs-set-in-mask (i val)
  (declare (type u32 i val))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (unless (= tab 0) (host-gfxcache-set32 tab i +pgc-col-in-mask+ val)))
  nil)
(defun progs-entry-gen (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-get32 tab i +pgc-col-entry-gen+))))
(defun progs-last-frame (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*))) (declare (type u32 tab)) (if (= tab 0) 0 (host-gfxcache-last-frame tab i))))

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
(defun progs-unit (i u)
  (declare (type u32 i u))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (= tab 0) #xFFFFFFFF (host-gfxcache-get32 tab i (+ +pgc-col-units-base+ u)))))
(defun progs-unit-mask (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (= tab 0) 0 (host-gfxcache-get32 tab i +pgc-col-unit-mask+))))
(defun progs-set-unit (i u word)
  (declare (type u32 i u word))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (unless (= tab 0)
      (host-gfxcache-set32 tab i (+ +pgc-col-units-base+ u) word)
      (when (< u 32)
        (let ((um (host-gfxcache-get32 tab i +pgc-col-unit-mask+)))
          (declare (type u32 um))
          (host-gfxcache-set32 tab i +pgc-col-unit-mask+
                               (if (= word #xFFFFFFFF)
                                   (logand um (lognot (ash 1 u)))
                                   (logior um (ash 1 u))))))))
  nil)
(defun progs-unit-bindless (i u)
  (declare (type u32 i u))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (= tab 0) 0 (host-gfxcache-get64 tab i (+ +pgc-col-unit-bindless-base+ u)))))
(defun progs-set-unit-bindless (i u tag)
  (declare (type u32 i u) (type u64 tag))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (unless (= tab 0)
      (host-gfxcache-set64 tab i (+ +pgc-col-unit-bindless-base+ u) tag)))
  nil)
(defun progs-win-cb-count (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (= tab 0) 0 (host-gfxcache-get32 tab i +pgc-col-win-cb-count+))))
(defun progs-win-cb-dynamic (i)
  (declare (type u32 i))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (= tab 0) 1 (host-gfxcache-get32 tab i +pgc-col-win-cb-dynamic+))))
(defun progs-win-cb-slot (i k)
  (declare (type u32 i k))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (if (or (= tab 0) (>= k (+progs-win-cb-cap+)))
        0
        (host-gfxcache-get32 tab i (+ +pgc-col-win-cb-slots-base+ k)))))
(defun progs-set-win-cb (i count dyn)
  "Set tracked global-pointer CB slot metadata (COUNT, DYN) for *PROGS* slot I."
  (declare (type u32 i count dyn))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (unless (= tab 0)
      (host-gfxcache-set32 tab i +pgc-col-win-cb-count+ (min count (+progs-win-cb-cap+)))
      (host-gfxcache-set32 tab i +pgc-col-win-cb-dynamic+ (if (/= dyn 0) 1 0))))
  nil)
(defun progs-set-win-cb-slot (i k slot)
  "Set tracked global-pointer CB slot K (packed (bank<<16)|word) for *PROGS* slot I."
  (declare (type u32 i k slot))
  (let ((tab (pgc-tab *progs*)))
    (declare (type u32 tab))
    (when (and (/= tab 0) (< k (+progs-win-cb-cap+)))
      (host-gfxcache-set32 tab i (+ +pgc-col-win-cb-slots-base+ k) slot)))
  nil)

(defun progs-say ()
  (let ((c *progs*))
    (host-write-string "present: programs ") (host-write-udec (progs-live))
    (host-write-string " of ") (host-write-udec (progs-cap))
    (host-write-string ", made ") (host-write-udec (pgc-made c))
    (host-write-string ", failed ") (host-write-udec (pgc-failed c))
    (host-write-string ", hits ") (host-write-udec (pgc-total-hits c))
    (host-write-string ", written over ") (host-write-udec (pgc-written c))
    (host-write-string ", taken over ") (host-write-udec (pgc-total-evicted c))
    (host-newline))
  nil)

(defun progs-say-prof ()
  "Write cumulative and last-frame program cache counters including create_ns (only under --stats)."
  (let ((c *progs*))
    (host-write-string "present: programs ") (host-write-udec (progs-live))
    (host-write-string " of ") (host-write-udec (progs-cap))
    (host-write-string ", made ") (host-write-udec (pgc-made c))
    (host-write-string ", failed ") (host-write-udec (pgc-failed c))
    (host-write-string ", hits ") (host-write-udec (pgc-total-hits c))
    (host-write-string ", misses ") (host-write-udec (pgc-total-misses c))
    (host-write-string ", written over ") (host-write-udec (pgc-written c))
    (host-write-string ", taken over ") (host-write-udec (pgc-total-evicted c))
    (host-write-string ", create_ns ") (host-write-udec (progs-create-ns))
    (host-write-string " (frame: hits ") (host-write-udec (pgc-last-hits c))
    (host-write-string ", misses ") (host-write-udec (pgc-last-misses c))
    (host-write-string ", created ") (host-write-udec (pgc-last-created c))
    (host-write-string ", evicted ") (host-write-udec (pgc-last-evicted c))
    (host-write-string ", create_ns ") (host-write-udec (progs-last-create-ns))
    (host-write-string ")") (host-newline))
  nil)

;;;; Persistent on-disk program cache helpers (host-API-agnostic & guest-address-independent).
;;;;
;;;; Packed blob format (little-endian, +PROGS-DISK-HDR-BYTES+ = 808 bytes + payload):
;;;;   [0..7]     mask           (u64)
;;;;   [8..15]    extra          (u64)
;;;;   [16..19]   corner         (u32)
;;;;   [20..23]   nunits         (u32, 0..32)
;;;;   [24..27]   blob-len       (u32, payload byte length > 0)
;;;;   [28..31]   hdr-version    (u32, = 3)
;;;;   [32..159]  units[0..31]   (32 x u32)
;;;;   [160..415] unit-bindless[0..31] (32 x u64)
;;;;   [416..419] cbfold-n       (u32, 0..64 static cbank loads)
;;;;   [420..423] reserved       (u32, 0)
;;;;   [424..551] cbfold-bank[0..63] (64 x u16)
;;;;   [552..807] cbfold-word[0..63] (64 x u32)
;;;;   [808..808+blob-len-1] raw host shader payload bytes

(defmacro +progs-disk-cap+ () 1052672)
(defmacro +progs-disk-payload-cap+ () 1048576)
(defmacro +progs-disk-hdr-bytes+ () 808)
(defmacro +progs-disk-hdr-version+ () 3)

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
(host-does :blobcache host-blobcache-kit-get host-blobcache-kit-put)

(define-progs-soa-struct progs-disk-meta pdk-
  (mask 0 :type u64) (extra 0 :type u64) (corner 0 :type u32) (nunits 0 :type u32) (blob-len 0 :type u32)
  (:arr units 32 u32 #xFFFFFFFF) (:arr unit-bindless 32 u64)
  (cbfold-n 0 :type u32) (:arr cbfold-bank 64 u16) (:arr cbfold-word 64 u32)
  (hits 0 :type u32) (misses 0 :type u32) (saves 0 :type u32))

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
    (dotimes (u 32)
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
           (type (simple-array u32 (32)) units)
           (type (simple-array u64 (32)) unit-bindless)
           (type (simple-array (unsigned-byte 8) (1048576)) payload)
           (type u64 mask extra)
           (type u32 cap corner nunits payload-len))
  (let* ((m *progs-disk-meta*)
         (ncb (pdk-cbfold-n m))
         (cbb (pdk-cbfold-bank m))
         (cbw (pdk-cbfold-word m)))
    (declare (type u32 ncb))
    (when (or (> nunits 32)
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
    (dotimes (u 32)
      (progs-disk-put-u32 buf (+ 32 (* u 4)) (if (< u nunits) (aref units u) #xFFFFFFFF))
      (progs-disk-put-u64 buf (+ 160 (* u 8)) (if (< u nunits) (aref unit-bindless u) 0)))
    (progs-disk-put-u32 buf 416 ncb)
    (progs-disk-put-u32 buf 420 0)
    (dotimes (i 64)
      (progs-disk-put-u16 buf (+ 424 (* i 2)) (if (< i ncb) (aref cbb i) 0))
      (progs-disk-put-u32 buf (+ 552 (* i 4)) (if (< i ncb) (aref cbw i) 0)))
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
         (ncb (progs-disk-get-u32 buf 416)))
    (declare (type u64 mask extra) (type u32 corner nunits blob-len ver ncb))
    (when (or (/= ver (+progs-disk-hdr-version+))
              (> nunits 32)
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
      (dotimes (u 32)
        (setf (aref (pdk-units m) u) (progs-disk-get-u32 buf (+ 32 (* u 4)))
              (aref (pdk-unit-bindless m) u) (progs-disk-get-u64 buf (+ 160 (* u 8)))))
      (dotimes (i 64)
        (setf (aref (pdk-cbfold-bank m) i) (if (< i ncb) (progs-disk-get-u16 buf (+ 424 (* i 2))) 0)
              (aref (pdk-cbfold-word m) i) (if (< i ncb) (progs-disk-get-u32 buf (+ 552 (* i 4))) 0))))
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
           (type (simple-array u32 (32)) units)
           (type (simple-array u64 (32)) unit-bindless)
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
  (when (> nunits 32)
    (return-from progs-disk-save-entry 0))
  (let ((m *progs-disk-meta*))
    (dotimes (u 32)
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

(define-progs-soa-struct progs-async paq-
  (:arr key-lo 256 u64) (:arr key-hi 256 u64) (:arr stage 256 u8)
  (:arr state 256 u8) (:arr handle 256 u64) (:arr error-code 256 u32)
  (:arr ht 512 u32 256)
  (write 0 :type u32) (read 0 :type u32) (queued-count 0 :type u32) (compiling-count 0 :type u32)
  (enqueued 0 :type u32) (dedup-hits 0 :type u32) (completed 0 :type u32) (failed 0 :type u32)
  (evicted 0 :type u32) (full 0 :type u32) (sync-bypasses 0 :type u32))

(declaim (type progs-async *progs-async*) (type u32 *progs-async-enabled*))
(defparameter *progs-async* (make-progs-async))
(defparameter *progs-async-enabled* 0)    ; 0: deterministic synchronous fallback, non-zero: async enqueue enabled

(defun progs-async-hash-bucket (key-lo key-hi stage)
  "0..511 open-addressed hash bucket for (KEY-LO, KEY-HI, STAGE)."
  (declare (type u64 key-lo key-hi) (type u8 stage))
  (let ((h (progs-disk-mix64 (progs-disk-mix64 key-lo key-hi) stage)))
    (declare (type u64 h))
    (logand (ash h -32) (+progs-async-ht-mask+))))

(defmacro define-progs-ht-ops (insert-name remove-name (table-var table-type slot-var) key-specs
                               &key ht-acc bucket-fn cap mask empty home-args)
  "Define open-addressed linear-probe INSERT-NAME and backward-shift REMOVE-NAME over HT-ACC."
  (let ((key-vars (mapcar #'car key-specs))
        (key-decls (mapcar (lambda (ks) `(type ,(second ks) ,(first ks))) key-specs))
        (ht (gensym "HT")) (b (gensym "B")) (hole (gensym "HOLE")) (step (gensym "STEP"))
        (cur (gensym "CUR")) (cur-b (gensym "CURB")) (e (gensym "E"))
        (home (gensym "HOME")) (dcur (gensym "DCUR")) (dhole (gensym "DHOLE")))
    `(progn
       (defun ,insert-name (,table-var ,slot-var ,@key-vars)
         (declare (type ,table-type ,table-var) (type u32 ,slot-var) ,@key-decls)
         (let ((,ht (,ht-acc ,table-var))
               (,b (,bucket-fn ,@key-vars)))
           (declare (type u32 ,b))
           (dotimes (,step ,cap)
             (declare (ignore ,step))
             (let ((,cur (aref ,ht ,b)))
               (declare (type u32 ,cur))
               (when (or (= ,cur ,empty) (= ,cur ,slot-var))
                 (setf (aref ,ht ,b) ,slot-var)
                 (return-from ,insert-name nil)))
             (setq ,b (logand (+ ,b 1) ,mask))))
         nil)
       (defun ,remove-name (,table-var ,slot-var ,@key-vars)
         ,(format nil "Remove ~A from ~A using backward-shift deletion so no tombstones accumulate." slot-var ht-acc)
         (declare (type ,table-type ,table-var) (type u32 ,slot-var) ,@key-decls)
         (let ((,ht (,ht-acc ,table-var))
               (,b (,bucket-fn ,@key-vars))
               (,hole ,cap))
           (declare (type u32 ,b ,hole))
           (dotimes (,step ,cap)
             (declare (ignore ,step))
             (let ((,cur (aref ,ht ,b)))
               (declare (type u32 ,cur))
               (when (= ,cur ,empty) (return-from ,remove-name nil))
               (when (= ,cur ,slot-var) (setq ,hole ,b) (return)))
             (setq ,b (logand (+ ,b 1) ,mask)))
           (when (< ,hole ,cap)
             (setf (aref ,ht ,hole) ,empty)
             (let ((,cur-b (logand (+ ,hole 1) ,mask)))
               (declare (type u32 ,cur-b))
               (dotimes (,step ,cap)
                 (declare (ignore ,step))
                 (let ((,e (aref ,ht ,cur-b)))
                   (declare (type u32 ,e))
                   (when (= ,e ,empty) (return))
                   (let* ((,home (,bucket-fn ,@(mapcar (lambda (acc) `(aref (,acc ,table-var) ,e)) home-args)))
                          (,dcur (logand (- ,cur-b ,home) ,mask))
                          (,dhole (logand (- ,hole ,home) ,mask)))
                     (declare (type u32 ,home ,dcur ,dhole))
                     (when (< ,dhole ,dcur)
                       (setf (aref ,ht ,hole) ,e
                             (aref ,ht ,cur-b) ,empty
                             ,hole ,cur-b))))
                 (setq ,cur-b (logand (+ ,cur-b 1) ,mask))))))
         nil))))

(defmacro do-progs-ht-probe ((slot-var ht-expr bucket-expr cap mask empty &optional result) &body body)
  "Linear-probe open-addressed hash table HT-EXPR from BUCKET-EXPR, binding SLOT-VAR until EMPTY."
  (let ((ht (gensym "HT")) (b (gensym "B")) (step (gensym "STEP")))
    `(let ((,ht ,ht-expr)
           (,b ,bucket-expr))
       (declare (type u32 ,b))
       (dotimes (,step ,cap ,result)
         (declare (ignore ,step))
         (let ((,slot-var (aref ,ht ,b)))
           (declare (type u32 ,slot-var))
           (when (= ,slot-var ,empty) (return ,result))
           ,@body)
         (setq ,b (logand (+ ,b 1) ,mask))))))

(define-progs-ht-ops progs-async-ht-insert progs-async-ht-remove (q progs-async slot)
  ((key-lo u64) (key-hi u64) (stage u8))
  :ht-acc paq-ht :bucket-fn progs-async-hash-bucket
  :cap (+progs-async-ht-cap+) :mask (+progs-async-ht-mask+) :empty (+progs-async-cap+)
  :home-args (paq-key-lo paq-key-hi paq-stage))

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
  (let ((q *progs-async*))
    (do-progs-ht-probe (slot (paq-ht q) (progs-async-hash-bucket key-lo key-hi stage)
                        (+progs-async-ht-cap+) (+progs-async-ht-mask+) (+progs-async-cap+) (+progs-async-cap+))
      (when (and (= (aref (paq-key-lo q) slot) key-lo)
                 (= (aref (paq-key-hi q) slot) key-hi)
                 (= (aref (paq-stage q) slot) stage))
        (return-from progs-async-find slot)))))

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

(defmacro define-progs-async-readers (&rest specs)
  "Define bounds-checked *PROGS-ASYNC* slot readers (NAME ACC DEFAULT)."
  `(progn
     ,@(loop for (name acc default) in specs
             collect `(defun ,name (slot)
                        (declare (type u32 slot))
                        (if (< slot (+progs-async-cap+))
                            (aref (,acc *progs-async*) slot)
                            ,default)))))

(define-progs-async-readers
  (progs-async-state paq-state (+progs-async-state-idle+))
  (progs-async-handle paq-handle 0)
  (progs-async-error paq-error-code 0))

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

(defmacro define-progs-async-finish (name val-param val-type doc state-expr handle-expr err-expr count-acc)
  "Define terminal state transition (PROGS-ASYNC-COMPLETE / PROGS-ASYNC-FAIL) over *PROGS-ASYNC*."
  `(defun ,name (slot ,val-param)
     ,doc
     (declare (type u32 slot) (type ,val-type ,val-param))
     (when (>= slot (+progs-async-cap+))
       (return-from ,name 0))
     (let* ((q *progs-async*)
            (st (aref (paq-state q) slot)))
       (declare (type u8 st))
       (cond
         ((= st (+progs-async-state-compiling+))
          (setf (paq-compiling-count q) (- (paq-compiling-count q) 1)))
         ((= st (+progs-async-state-queued+))
          (setf (paq-queued-count q) (- (paq-queued-count q) 1)))
         (t (return-from ,name 0)))
       (setf (aref (paq-state q) slot) ,state-expr
             (aref (paq-handle q) slot) ,handle-expr
             (aref (paq-error-code q) slot) ,err-expr
             (,count-acc q) (+ (,count-acc q) 1))
       1)))

(define-progs-async-finish progs-async-complete handle u64
  "Mark queued/compiling SLOT as ready with compiled HANDLE -> 1 on transition, else 0."
  (+progs-async-state-ready+) handle 0 paq-completed)

(define-progs-async-finish progs-async-fail error-code u32
  "Mark queued/compiling SLOT as failed with ERROR-CODE -> 1 on transition, else 0."
  (+progs-async-state-failed+) 0 error-code paq-failed)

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

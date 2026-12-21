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
;;;;   valid     an entry is good while no write over its range came after
;;;;             it (the texture cache's page buckets, TEXCACHE-RANGE-VALID:
;;;;             the step 9 answer Q7 (a)) AND its bytes hash as they did.
;;;;             The hash is checked at each use because a CPU store is not
;;;;             sent to the buckets yet (as for textures): with it the cache
;;;;             would keep a program the CPU wrote over. When a bucket was
;;;;             bumped (e.g. a 16 MiB alias in the 4096-bucket table) and the
;;;;             hash covers the entry's entire stored span and still matches,
;;;;             PROGS-CHECK refreshes the entry's serial via TEXCACHE-RANGE-NOW
;;;;             and returns 1 instead of forcing a retranslation or leaving the
;;;;             bucket permanently stale; truncated hashes still invalidate on
;;;;             range-invalid buckets.
;;;;   bound     +PROGS-ENTRIES+ entries; when all are used the next in turn
;;;;             is taken (round robin), its handle given back to free
;;;;             (*PROGS-EVICTED*)
;;;;
;;;;   (progs-find address prefix stage key) -> the entry's index, or
;;;;             +PROGS-ENTRIES+ for none
;;;;   (progs-check i hash) -> 1 when entry I is good for bytes of HASH now
;;;;   (progs-store address prefix stage key hash start bytes handle mask extra)
;;;;             -> its index (a failed translation is stored too, handle
;;;;             0: its draws are skipped with no new translation)
;;;;   (progs-handle i), (progs-mask i), (progs-extra i), (progs-bytes i),
;;;;   (progs-start i)
;;;;   (progs-reset), (progs-say)

(in-package :present)

(defmacro +progs-entries+ () 512)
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
  ;; 20 words an entry: its texture units (the machine's words, and optional bindless descriptor tags)
  (units (make-array 10240 :element-type 'u32 :initial-element #xFFFFFFFF) :type (simple-array u32 (10240)))
  (unit-bindless (make-array 10240 :element-type 'u64 :initial-element 0) :type (simple-array u64 (10240)))
  (count 0 :type u32) (next 0 :type u32)
  (hits 0 :type u32) (made 0 :type u32) (failed 0 :type u32) (written 0 :type u32) (evicted 0 :type u32)
  (last (make-array 6 :element-type 'u32 :initial-element 512) :type (simple-array u32 (6)))
  (ht (make-array 1024 :element-type 'u32 :initial-element 512) :type (simple-array u32 (1024)))
  (why-counts (make-array 256 :element-type 'u32 :initial-element 0) :type (simple-array u32 (256)))
  (gen 1 :type u64))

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

(defun progs-reset ()
  (let ((c *progs*))
    (dotimes (i (+progs-entries+)) (setf (aref (pgc-handle c) i) 0))
    (dotimes (b (+progs-ht-cap+)) (setf (aref (pgc-ht c) b) (+progs-entries+)))
    (dotimes (s 6) (setf (aref (pgc-last c) s) (+progs-entries+)))
    (dotimes (w 256) (setf (aref (pgc-why-counts c) w) 0))
    (setf (pgc-count c) 0 (pgc-next c) 0 (pgc-hits c) 0 (pgc-made c) 0 (pgc-failed c) 0 (pgc-written c) 0
          (pgc-evicted c) 0 (pgc-gen c) (+ (pgc-gen c) 1)))
  nil)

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
       (setf (pgc-hits c) (+ (pgc-hits c) 1))
       1)
      ((<= bytes hashed-bytes)
       (setf (aref (pgc-serial c) i) (texcache-range-now start bytes)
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

(defmacro progs-resolve (b a stage key hash-fn translate-expr mask-arr entry-arr why-expr unshaded-fn)
  "Look up or translate program B (prefix A) of STAGE with KEY in *PROGS*, updating MASK-ARR/ENTRY-ARR and UNSHADED-FN."
  (let ((slot (gensym "SLOT")) (i (gensym "I")) (hit (gensym "HIT")) (j (gensym "J")) (h (gensym "H")) (w (gensym "W")))
    `(if (= ,b 0)
         (progn (,unshaded-fn 0) 0)
         (let* ((,slot (if (= ,stage (gfx-code shade-stage vertex)) 0 1))
                (,i (progs-find ,b ,a ,stage ,key))
                (,hit (not (or (= ,i (+progs-entries+))
                               (= (progs-check ,i (,hash-fn ,b (ldb (byte 32 0) (progs-extra ,i))
                                                            ,a (ldb (byte 32 32) (progs-extra ,i))))
                                  0))))
                (,j (if ,hit ,i ,translate-expr))
                (,h (progs-handle ,j)))
           (declare (type u32 ,slot ,i ,j) (type u64 ,h))
           (setf (aref ,mask-arr ,slot) (progs-mask ,j)
                 (aref ,entry-arr ,slot) ,j)
           (when (= ,h 0)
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
   entry it took over"
  (declare (type u64 address prefix key hash start bytes handle mask extra) (type u8 stage))
  (let* ((c *progs*) (found (progs-find address prefix stage key))
         (evicting (and (= found (+progs-entries+)) (>= (pgc-count c) (+progs-entries+))))
         (i (cond ((< found (+progs-entries+)) found)
                  ((< (pgc-count c) (+progs-entries+)) (prog1 (pgc-count c) (setf (pgc-count c) (+ (pgc-count c) 1))))
                  (t (prog1 (pgc-next c)
                       (setf (pgc-next c) (mod (+ (pgc-next c) 1) (+progs-entries+)) (pgc-evicted c) (+ (pgc-evicted c) 1)))))))
    (declare (type u32 found i))
    (when evicting
      (progs-ht-remove c i (aref (pgc-address c) i) (aref (pgc-prefix c) i) (aref (pgc-key c) i)))
    (setf *progs-evicted* (aref (pgc-handle c) i)
          (aref (pgc-address c) i) address (aref (pgc-prefix c) i) prefix (aref (pgc-key c) i) (logxor key stage)
          (aref (pgc-hash c) i) hash (aref (pgc-start c) i) start (aref (pgc-bytes c) i) bytes
          (aref (pgc-serial c) i) (texcache-range-now start bytes) (aref (pgc-handle c) i) handle (aref (pgc-mask c) i) mask
          (aref (pgc-extra c) i) extra (aref (pgc-corner c) i) 0)
    (when (= found (+progs-entries+))
      (progs-ht-insert c i address prefix (logxor key stage)))
    (dotimes (u 20)
      (setf (aref (pgc-units c) (+ (* 20 i) u)) #xFFFFFFFF
            (aref (pgc-unit-bindless c) (+ (* 20 i) u)) 0))
    (dotimes (s 6)
      (when (= (aref (pgc-last c) s) i) (setf (aref (pgc-last c) s) (+progs-entries+))))
    (when (< stage 6) (setf (aref (pgc-last c) stage) i))
    (setf (pgc-gen c) (+ (pgc-gen c) 1))
    (if (= handle 0)
        (setf (pgc-failed c) (+ (pgc-failed c) 1))
        (setf (pgc-made c) (+ (pgc-made c) 1)))
    i))

(defun progs-gen () (pgc-gen *progs*))
(defun progs-handle (i) (declare (type u32 i)) (aref (pgc-handle *progs*) i))
(defun progs-mask (i) (declare (type u32 i)) (aref (pgc-mask *progs*) i))
(defun progs-extra (i) (declare (type u32 i)) (aref (pgc-extra *progs*) i))
(defun progs-corner (i) (declare (type u32 i)) (aref (pgc-corner *progs*) i))
(defun progs-set-corner (i mask)
  (declare (type u32 i mask))
  (setf (aref (pgc-corner *progs*) i) mask)
  nil)
(defun progs-start (i) (declare (type u32 i)) (aref (pgc-start *progs*) i))
(defun progs-bytes (i) (declare (type u32 i)) (aref (pgc-bytes *progs*) i))
(defun progs-unit (i u) (declare (type u32 i u)) (aref (pgc-units *progs*) (+ (* 20 i) u)))
(defun progs-set-unit (i u word)
  (declare (type u32 i u word))
  (setf (aref (pgc-units *progs*) (+ (* 20 i) u)) word)
  nil)
(defun progs-unit-bindless (i u) (declare (type u32 i u)) (aref (pgc-unit-bindless *progs*) (+ (* 20 i) u)))
(defun progs-set-unit-bindless (i u tag)
  (declare (type u32 i u) (type u64 tag))
  (setf (aref (pgc-unit-bindless *progs*) (+ (* 20 i) u)) tag)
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

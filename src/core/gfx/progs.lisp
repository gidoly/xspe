;;;; progs.lisp - the program cache: translated modules by their guest program, made invalid by the writes over it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One cache for every GPU whose programs are translated at run time (the
;;;; Switch's SM53 code, src/sys/nx/gpuvk.lisp): it names no GPU and no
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
;;;;             would keep a program the CPU wrote over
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
  (gen 1 :type u64))

(declaim (type progs *progs*) (type u64 *progs-evicted*))
(defparameter *progs* (make-progs))
(defparameter *progs-evicted* 0)        ; the handle of the entry PROGS-STORE took over, 0 for none

(defun progs-reset ()
  (let ((c *progs*))
    (dotimes (i (+progs-entries+)) (setf (aref (pgc-handle c) i) 0))
    (dotimes (s 6) (setf (aref (pgc-last c) s) (+progs-entries+)))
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
    (dotimes (i (pgc-count c) (+progs-entries+))
      (when (and (= (aref (pgc-address c) i) address) (= (aref (pgc-prefix c) i) prefix) (= (aref (pgc-key c) i) k))
        (setf (aref (pgc-last c) s) i)
        (return-from progs-find i)))))

(defun progs-check (i hash)
  "1 when entry I is good now: no write over its range since it was made, and its bytes' hash is HASH"
  (declare (type u32 i) (type u64 hash))
  (let ((c *progs*))
    (if (and (= (texcache-range-valid (aref (pgc-start c) i) (aref (pgc-bytes c) i) (aref (pgc-serial c) i)) 1)
             (= (aref (pgc-hash c) i) hash))
        (progn (setf (pgc-hits c) (+ (pgc-hits c) 1)) 1)
        (progn (setf (pgc-written c) (+ (pgc-written c) 1)) 0))))

(defmacro progs-resolve (b a stage key hash-fn translate-expr mask-arr entry-arr why-expr unshaded-fn)
  "Look up or translate program B (prefix A) of STAGE with KEY in *PROGS*, updating MASK-ARR/ENTRY-ARR and UNSHADED-FN."
  (let ((slot (gensym "SLOT")) (i (gensym "I")) (hit (gensym "HIT")) (j (gensym "J")) (h (gensym "H")))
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
             (,unshaded-fn (if ,hit 2 (case ,why-expr (255 1) (254 3) (otherwise 2)))))
           ,h))))

(defun progs-store (address prefix stage key hash start bytes handle mask extra)
  "a translation of this key: its bytes' HASH over BYTES from START, its module HANDLE (0: it failed), the banks it
   reads (MASK), a word of the machine's (EXTRA: what it hashed) -> its index; *PROGS-EVICTED* the handle of the
   entry it took over"
  (declare (type u64 address prefix key hash start bytes handle mask extra) (type u8 stage))
  (let* ((c *progs*) (found (progs-find address prefix stage key))
         (i (cond ((< found (+progs-entries+)) found)
                  ((< (pgc-count c) (+progs-entries+)) (prog1 (pgc-count c) (setf (pgc-count c) (+ (pgc-count c) 1))))
                  (t (prog1 (pgc-next c)
                       (setf (pgc-next c) (mod (+ (pgc-next c) 1) (+progs-entries+)) (pgc-evicted c) (+ (pgc-evicted c) 1)))))))
    (declare (type u32 found i))
    (setf *progs-evicted* (aref (pgc-handle c) i)
          (aref (pgc-address c) i) address (aref (pgc-prefix c) i) prefix (aref (pgc-key c) i) (logxor key stage)
          (aref (pgc-hash c) i) hash (aref (pgc-start c) i) start (aref (pgc-bytes c) i) bytes
          (aref (pgc-serial c) i) (texcache-range-now start bytes) (aref (pgc-handle c) i) handle (aref (pgc-mask c) i) mask
          (aref (pgc-extra c) i) extra (aref (pgc-corner c) i) 0)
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

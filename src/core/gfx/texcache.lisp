;;;; texcache.lisp - the generic texture cache: guest textures by their key, made invalid by the writes over them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One cache for every GPU and every host: it names no GPU, no format and
;;;; no host API, so the Vulkan presenter and the Voodoo's (vdpkg.lisp) load
;;;; the same file. A machine's own code derives a texture unit of the
;;;; abstract state (src/core/gfx.lisp, TEXTURE) and asks the cache for it;
;;;; the cache says if the host's copy is still good, and the presenter's
;;;; upload (with its layout shader, sx.lisp) makes a copy that is not.
;;;;
;;;;   key       the guest address, the texel format (its texfmt code), the
;;;;             width, height and depth, the levels, the layout, the
;;;;             layout's tile mode, the row pitch: two textures with one key
;;;;             are the same texture
;;;;   bound     +TEXCACHE-ENTRIES+ entries, fixed by the build. When all are
;;;;             used, the next in turn is taken (round robin): its host image
;;;;             is given back to the caller to free (*TEXCACHE-EVICTED*)
;;;;   valid     an entry holds the write serial of its upload. A write over
;;;;             guest memory (TEXCACHE-WROTE address bytes) gives a new write
;;;;             serial to each page bucket it covers that a reader asked for
;;;;             (the asked flag, below): +TEXCACHE-BUCKETS+
;;;;             buckets of 4 KiB pages, hashed by the page's number (pages
;;;;             that share a bucket make each other invalid: never a stale
;;;;             copy, at worst an upload too many). An entry is invalid when
;;;;             a bucket of its bytes is newer than its upload. Each bucket keeps an
;;;;             asked flag ([SCARLETNX] PR #3183, src/nx/gpu/vk/addr_gens.c and
;;;;             addr_gens.h): TEXCACHE-WROTE bumps and increments TEXCACHE-NOW
;;;;             only for buckets marked asked by TEXCACHE-UPLOADED,
;;;;             TEXCACHE-RANGE-VALID or TEXCACHE-RANGE-NOW, skipping unread
;;;;             buckets and counting both in TCX-BUMPED / TCX-SKIPPED
;;;;
;;;; The writes that reach the cache are those that a machine sends: on the
;;;; Switch, the GPU engines' own (src/dev/gpu/nvgpu/puller.lisp MX-WROTE, which
;;;; src/sys/nx/gpuvk.lisp defines again over TEXCACHE-WROTE). A CPU store
;;;; over a texture is not sent yet: the cache then keeps the old copy.
;;;;
;;;;   (texcache-find address format w h d levels layout tile pitch bytes)
;;;;              -> the entry's index. *TEXCACHE-FRESH* is 1 when the caller
;;;;              must upload (a new entry, or one written since its upload)
;;;;   (texcache-uploaded i)    the upload of entry I is done
;;;;   (texcache-image i)       the host's handle of entry I (the caller's,
;;;;                            SETF it after the upload)
;;;;   (texcache-wrote address bytes)
;;;;   (texcache-range-now address bytes)     mark the range's buckets asked
;;;;                            and return TEXCACHE-NOW (for progs.lisp)
;;;;   (texcache-range-valid address bytes serial)   1 when no write over
;;;;                            the bytes came after SERIAL (TEXCACHE-NOW
;;;;                            or TEXCACHE-RANGE-NOW when their copy was
;;;;                            made): the buckets, for another cache of
;;;;                            guest bytes (progs.lisp)
;;;;   (texcache-reset)         every entry gone (the caller freed the images)
;;;;   (texcache-say)           the counts, said once at the end

(in-package :present)

(defmacro +texcache-entries+ () 256)
(defmacro +texcache-buckets+ () 4096)

(defstruct (texcache (:conc-name tcx-))
  (address (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (format (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (size (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0) ; w | h << 16 | d << 32 | levels << 48
   :type (simple-array (unsigned-byte 64) (256)))
  (layout (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0) ; layout | tile << 8
   :type (simple-array (unsigned-byte 32) (256)))
  (pitch (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (bytes (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (serial (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (hash (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (check-serial (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (256)))
  (image (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (256)))
  (bucket (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (4096)))
  (asked (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (4096)))
  (count 0 :type (unsigned-byte 32)) (next 0 :type (unsigned-byte 32))
  (now 1 :type (unsigned-byte 64))      ; the write serial: the next write's is one more
  (hits 0 :type (unsigned-byte 32)) (uploads 0 :type (unsigned-byte 32)) (written 0 :type (unsigned-byte 32))
  (evicted 0 :type (unsigned-byte 32))
  (bumped 0 :type (unsigned-byte 64)) (skipped 0 :type (unsigned-byte 64)))

(declaim (type texcache *texcache*) (type (unsigned-byte 32) *texcache-fresh* *texcache-evicted*))
(defparameter *texcache* (make-texcache))
(defparameter *texcache-fresh* 0)       ; 1: the entry TEXCACHE-FIND gave must be uploaded
(defparameter *texcache-evicted* 0)     ; the host image of the entry TEXCACHE-FIND took over, 0 for none

(defun texcache-reset ()
  (let ((c *texcache*))
    (dotimes (b (+texcache-buckets+))
      (setf (aref (tcx-bucket c) b) 0
            (aref (tcx-asked c) b) 0))
    (dotimes (i (+texcache-entries+))
      (setf (aref (tcx-image c) i) 0 (aref (tcx-hash c) i) 0 (aref (tcx-check-serial c) i) 0))
    (setf (tcx-count c) 0 (tcx-next c) 0 (tcx-now c) 1 (tcx-hits c) 0 (tcx-uploads c) 0 (tcx-written c) 0
          (tcx-evicted c) 0 (tcx-bumped c) 0 (tcx-skipped c) 0))
  nil)

(defun texcache-pages (address bytes)
  "the number of 4 KiB pages from ADDRESS for BYTES bytes (at least one), at most the buckets'"
  (declare (type (unsigned-byte 64) address bytes))
  (let ((first (ash address -12)) (last (ash (+ address (max bytes 1) -1) -12)))
    (declare (type (unsigned-byte 64) first last))
    (min (+ 1 (- last first)) (+texcache-buckets+))))

(defun texcache-mark (address bytes)
  "mark each page bucket of BYTES bytes from ADDRESS as asked so a write after this read bumps it"
  (declare (type (unsigned-byte 64) address bytes))
  (let* ((c *texcache*) (page (ash address -12)) (n (texcache-pages address bytes)))
    (declare (type (unsigned-byte 64) page n))
    (dotimes (k n)
      (let ((b (logand (+ page k) (- (+texcache-buckets+) 1))))
        (when (= (aref (tcx-asked c) b) 0)
          (setf (aref (tcx-asked c) b) 1)))))
  nil)

(defun texcache-wrote (address bytes)
  "BYTES bytes of guest memory from ADDRESS were written: bump asked buckets and skip unread buckets"
  (declare (type (unsigned-byte 64) address bytes))
  (let* ((c *texcache*) (page (ash address -12)) (n (texcache-pages address bytes)) (now 0) (bumped 0))
    (declare (type (unsigned-byte 64) page n now bumped))
    (dotimes (k n)
      (let ((b (logand (+ page k) (- (+texcache-buckets+) 1))))
        (when (/= (aref (tcx-asked c) b) 0)
          (when (= now 0)
            (setq now (+ (tcx-now c) 1))
            (setf (tcx-now c) now))
          (setf (aref (tcx-asked c) b) 0
                (aref (tcx-bucket c) b) now
                bumped (+ bumped 1)))))
    (setf (tcx-bumped c) (+ (tcx-bumped c) bumped)
          (tcx-skipped c) (+ (tcx-skipped c) (- n bumped))))
  nil)

(defun texcache-range-valid (address bytes serial)
  "1 when no bucket of the BYTES bytes from ADDRESS was written after the write serial SERIAL (TEXCACHE-NOW
   when a copy of them was made): the page buckets of any cache of guest bytes (the program cache's too,
   progs.lisp)"
  (declare (type (unsigned-byte 64) address bytes serial))
  (let* ((c *texcache*) (page (ash address -12)) (n (texcache-pages address bytes)) (ok 1))
    (declare (type (unsigned-byte 64) page n) (type (unsigned-byte 32) ok))
    (dotimes (k n)
      (let ((b (logand (+ page k) (- (+texcache-buckets+) 1))))
        (when (= (aref (tcx-asked c) b) 0) (setf (aref (tcx-asked c) b) 1))
        (when (> (aref (tcx-bucket c) b) serial) (setq ok 0))))
    ok))

(defun texcache-now ()
  "the write serial now: a copy made now is good while no write over its bytes has a later one"
  (tcx-now *texcache*))

(defun texcache-range-now (address bytes)
  "mark each bucket of BYTES bytes from ADDRESS asked and return the write serial now"
  (declare (type (unsigned-byte 64) address bytes))
  (texcache-mark address bytes)
  (tcx-now *texcache*))

(defun texcache-valid (i)
  "1 when no bucket of entry I's bytes was written after its upload"
  (declare (type (unsigned-byte 32) i))
  (let ((c *texcache*))
    (texcache-range-valid (aref (tcx-address c) i) (aref (tcx-bytes c) i) (aref (tcx-serial c) i))))

(defun texcache-find (address format width height depth levels layout tile pitch bytes)
  "the entry of the texture of this key (made when there is none) -> its index; *TEXCACHE-FRESH* 1 when it must be
   uploaded, *TEXCACHE-EVICTED* the host image of the entry it took over"
  (declare (type (unsigned-byte 64) address bytes)
           (type (unsigned-byte 32) format width height depth levels layout tile pitch))
  (let* ((c *texcache*)
         (size (logior (logand width #xFFFF) (ash (logand height #xFFFF) 16) (ash (logand depth #xFFFF) 32)
                       (ash (logand levels #xFFFF) 48)))
         (lt (logior (logand layout #xFF) (ash (logand tile #xFFFFFF) 8)))
         (found (+texcache-entries+)))
    (declare (type (unsigned-byte 64) size) (type (unsigned-byte 32) lt found))
    (setq *texcache-evicted* 0)
    (dotimes (i (tcx-count c))
      (when (and (= found (+texcache-entries+)) (= (aref (tcx-address c) i) address) (= (aref (tcx-format c) i) format)
                 (= (aref (tcx-size c) i) size) (= (aref (tcx-layout c) i) lt) (= (aref (tcx-pitch c) i) pitch)
                 (= (aref (tcx-bytes c) i) bytes))
        (setq found i)))
    (cond
      ((< found (+texcache-entries+))
       (if (= (texcache-valid found) 1)
           (setf *texcache-fresh* 0 (tcx-hits c) (+ (tcx-hits c) 1))
           (setf *texcache-fresh* 1 (tcx-written c) (+ (tcx-written c) 1)))
       found)
      (t
       (let ((i (if (< (tcx-count c) (+texcache-entries+))
                    (prog1 (tcx-count c) (setf (tcx-count c) (+ (tcx-count c) 1)))
                    (prog1 (tcx-next c)
                      (setf (tcx-next c) (mod (+ (tcx-next c) 1) (+texcache-entries+))
                            (tcx-evicted c) (+ (tcx-evicted c) 1))))))
         (declare (type (unsigned-byte 32) i))
         (setf *texcache-evicted* (aref (tcx-image c) i)
               (aref (tcx-image c) i) 0
               (aref (tcx-address c) i) address (aref (tcx-format c) i) format (aref (tcx-size c) i) size
               (aref (tcx-layout c) i) lt (aref (tcx-pitch c) i) pitch (aref (tcx-bytes c) i) bytes
               (aref (tcx-serial c) i) 0
               (aref (tcx-hash c) i) 0
               (aref (tcx-check-serial c) i) 0
               *texcache-fresh* 1)
         i)))))

(defun texcache-uploaded (i)
  "entry I's upload is done: mark its buckets asked and record the write serial until a write over its bytes"
  (declare (type (unsigned-byte 32) i))
  (let ((c *texcache*))
    (texcache-mark (aref (tcx-address c) i) (aref (tcx-bytes c) i))
    (setf (aref (tcx-serial c) i) (tcx-now c) (tcx-uploads c) (+ (tcx-uploads c) 1)))
  nil)

(defun texcache-image (i)
  "the host's handle of entry I's copy, 0 for none"
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-image *texcache*) i))

(defun texcache-set-image (i image)
  (declare (type (unsigned-byte 32) i image))
  (setf (aref (tcx-image *texcache*) i) image)
  nil)

(defun texcache-hash (i)
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-hash *texcache*) i))

(defun texcache-set-hash (i hash)
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) hash))
  (setf (aref (tcx-hash *texcache*) i) hash)
  nil)

(defun texcache-check-serial (i)
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-check-serial *texcache*) i))

(defun texcache-set-check-serial (i serial)
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) serial))
  (setf (aref (tcx-check-serial *texcache*) i) serial)
  nil)

(defun texcache-invalidate (i)
  "mark cached texture entry I stale so the caller re-uploads it"
  (declare (type (unsigned-byte 32) i) (ignore i))
  (let ((c *texcache*))
    (setf *texcache-fresh* 1 (tcx-written c) (+ (tcx-written c) 1)))
  nil)

(defmacro texcache-recheck-hash (slot size sync-gen hash-expr &optional (max-bytes (* 4 1024 1024)))
  "When cached texture SLOT is up to MAX-BYTES and hasn't been verified at SYNC-GEN, compare HASH-EXPR and invalidate on mismatch."
  `(when (and (= *texcache-fresh* 0) (<= ,size ,max-bytes)
              (/= (texcache-check-serial ,slot) ,sync-gen))
     (let ((cur-hash ,hash-expr))
       (declare (type (unsigned-byte 64) cur-hash))
       (when (/= cur-hash (texcache-hash ,slot))
         (texcache-invalidate ,slot))
       (texcache-set-check-serial ,slot ,sync-gen))))

(defun texcache-say ()
  (let ((c *texcache*))
    (host-write-string "present: textures ") (host-write-udec (tcx-count c))
    (host-write-string " of ") (host-write-udec (+texcache-entries+))
    (host-write-string ", uploads ") (host-write-udec (tcx-uploads c))
    (host-write-string ", hits ") (host-write-udec (tcx-hits c))
    (host-write-string ", written over ") (host-write-udec (tcx-written c))
    (host-write-string ", taken over ") (host-write-udec (tcx-evicted c))
    (host-newline))
  nil)

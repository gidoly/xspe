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
;;;; src/sys/nx/gpudraw.lisp defines again over TEXCACHE-WROTE). A CPU store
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

(defmacro +texcache-entries+ () 2048)
(defmacro +texcache-ht-cap+ () 4096)
(defmacro +texcache-ht-mask+ () 4095)
(defmacro +texcache-buckets+ () 65536)
(defconstant +texcache-recheck-max-bytes+ (* 16 1024 1024)
  "Maximum texture size (bytes) revalidated via whole-texture CPU-write hash/wmem recheck when pitch-banded hashing is not active.")

(defmacro define-texcache-struct ()
  "Define texcache SoA struct with DRAM channel-decorrelating array padding (core:dram-decorrelated-length)."
  (let* ((pad-fn (and (fboundp 'dram-decorrelated-length) #'dram-decorrelated-length))
         (e64 (if pad-fn (funcall pad-fn 2048 8) 2048))
         (e32 (if pad-fn (funcall pad-fn 2048 4) 2048))
         (e8  (if pad-fn (funcall pad-fn 2048 1) 2048))
         (b64 (if pad-fn (funcall pad-fn 65536 8) 65536))
         (b8  (if pad-fn (funcall pad-fn 65536 1) 65536)))
    `(defstruct (texcache (:conc-name tcx-))
       (address (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (format (make-array ,e32 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,e32)))
       (size (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0) ; w | h << 16 | d << 32 | levels << 48
        :type (simple-array (unsigned-byte 64) (,e64)))
       (layout (make-array ,e32 :element-type '(unsigned-byte 32) :initial-element 0) ; layout | tile << 8
        :type (simple-array (unsigned-byte 32) (,e32)))
       (pitch (make-array ,e32 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,e32)))
       (bytes (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (serial (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (hash (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (check-serial (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (watch-seen (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (image (make-array ,e32 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (,e32)))
       (dirty-lo (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element #xFFFFFFFFFFFFFFFF)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (dirty-hi (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (rt-gen (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (cwb-gen (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (nonrt-hash (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (used (make-array ,e8 :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (,e8)))
       (clean (make-array ,e8 :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (,e8)))
       (pitch-slot (make-array 4 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF)
        :type (simple-array (unsigned-byte 32) (4)))
       (pitch-nbands (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)
        :type (simple-array (unsigned-byte 32) (4)))
       (pitch-hashes (make-array ,e64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,e64)))
       (pitch-next 0 :type (unsigned-byte 32))
       (bucket (make-array ,b64 :element-type '(unsigned-byte 64) :initial-element 0)
        :type (simple-array (unsigned-byte 64) (,b64)))
       (asked (make-array ,b8 :element-type '(unsigned-byte 8) :initial-element 0)
        :type (simple-array (unsigned-byte 8) (,b8)))
       (ht (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 2048)
        :type (simple-array (unsigned-byte 32) (4096)))
       (count 0 :type (unsigned-byte 32)) (next 0 :type (unsigned-byte 32))
       (now 1 :type (unsigned-byte 64))      ; the write serial: the next write's is one more
       (hits 0 :type (unsigned-byte 32)) (uploads 0 :type (unsigned-byte 32)) (written 0 :type (unsigned-byte 32))
       (evicted 0 :type (unsigned-byte 32))
       (bumped 0 :type (unsigned-byte 64)) (skipped 0 :type (unsigned-byte 64)))))

(define-texcache-struct)

(declaim (type texcache *texcache*) (type (unsigned-byte 32) *texcache-fresh* *texcache-evicted*))
(defparameter *texcache* (make-texcache))
(defparameter *texcache-fresh* 0)       ; 1: the entry TEXCACHE-FIND gave must be uploaded
(defparameter *texcache-evicted* 0)     ; the host image of the entry TEXCACHE-FIND took over, 0 for none

(defmacro texcache-ensure-tmemo-hook ()
  "Define a no-op PRESENT-TMEMO-INVALIDATE fallback for presenters that load texcache.lisp without common.lisp."
  (unless (fboundp 'present-tmemo-invalidate)
    `(progn
       (declaim (notinline present-tmemo-invalidate))
       (defun present-tmemo-invalidate () nil))))
(texcache-ensure-tmemo-hook)

(defun texcache-reset ()
  (let ((c *texcache*))
    (dotimes (b (+texcache-buckets+))
      (setf (aref (tcx-bucket c) b) 0
            (aref (tcx-asked c) b) 0))
    (dotimes (b (+texcache-ht-cap+))
      (setf (aref (tcx-ht c) b) (+texcache-entries+)))
    (dotimes (i (+texcache-entries+))
      (setf (aref (tcx-image c) i) 0 (aref (tcx-hash c) i) 0 (aref (tcx-check-serial c) i) 0
            (aref (tcx-watch-seen c) i) 0
            (aref (tcx-dirty-lo c) i) #xFFFFFFFFFFFFFFFF (aref (tcx-dirty-hi c) i) 0
            (aref (tcx-rt-gen c) i) 0 (aref (tcx-cwb-gen c) i) 0 (aref (tcx-nonrt-hash c) i) 0
            (aref (tcx-used c) i) 0
            (aref (tcx-pitch-hashes c) i) 0))
    (dotimes (k 4)
      (setf (aref (tcx-pitch-slot c) k) #xFFFFFFFF (aref (tcx-pitch-nbands c) k) 0))
    (setq *texcache-pin-n* 0)
    (setf (tcx-pitch-next c) 0
          (tcx-count c) 0 (tcx-next c) 0 (tcx-now c) 1 (tcx-hits c) 0 (tcx-uploads c) 0 (tcx-written c) 0
          (tcx-evicted c) 0 (tcx-bumped c) 0 (tcx-skipped c) 0))
  (present-tmemo-invalidate)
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

(defun texcache-dirty-lo (i)
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-dirty-lo *texcache*) i))

(defun texcache-dirty-hi (i)
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-dirty-hi *texcache*) i))

(defun texcache-clear-dirty (i)
  "Reset the tracked dirty guest byte range for texcache slot I."
  (declare (type (unsigned-byte 32) i))
  (let ((c *texcache*))
    (setf (aref (tcx-dirty-lo c) i) #xFFFFFFFFFFFFFFFF
          (aref (tcx-dirty-hi c) i) 0))
  nil)

(defun texcache-mark-dirty (i lo hi)
  "Expand the dirty guest byte range of texcache slot I to cover [LO, HI)."
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) lo hi))
  (let ((c *texcache*))
    (setf (aref (tcx-clean c) i) 0
          (aref (tcx-rt-gen c) i) 0
          (aref (tcx-cwb-gen c) i) 0)
    (when (and (= lo 0) (= hi #xFFFFFFFFFFFFFFFF))
      (setf (aref (tcx-nonrt-hash c) i) 0))
    (when (< lo (aref (tcx-dirty-lo c) i))
      (setf (aref (tcx-dirty-lo c) i) lo))
    (when (> hi (aref (tcx-dirty-hi c) i))
      (setf (aref (tcx-dirty-hi c) i) hi)))
  (present-tmemo-invalidate)
  nil)

(defun texcache-dirty-row-band (dlo dhi level-gva level-bytes lrows bl lwb bh lpitch)
  "Convert dirty guest byte range [DLO, DHI) into a dirty block-row band [ROW0, ROW1) for a 2D texture level at
   [LEVEL-GVA, LEVEL-GVA + LEVEL-BYTES) with LROWS block-rows. BL /= 0 selects tiled 64B x (8 << BH) block-linear
   strips (row width LWB bytes); BL = 0 selects pitch-linear rows (stride LPITCH bytes).
   Returns (values 0 0) when the level does not overlap [DLO, DHI)."
  (declare (type (unsigned-byte 64) dlo dhi level-gva level-bytes)
           (type (unsigned-byte 32) lrows lwb bh lpitch)
           (type (unsigned-byte 8) bl))
  (when (or (= lrows 0) (= level-bytes 0) (>= dlo dhi))
    (return-from texcache-dirty-row-band (values 0 0)))
  (when (and (= dlo 0) (= dhi #xFFFFFFFFFFFFFFFF))
    (return-from texcache-dirty-row-band (values 0 lrows)))
  (let ((level-end (wrap 64 (+ level-gva level-bytes))))
    (declare (type (unsigned-byte 64) level-end))
    (when (or (<= dhi level-gva) (>= dlo level-end))
      (return-from texcache-dirty-row-band (values 0 0)))
    (let ((rel-lo (if (> dlo level-gva) (- dlo level-gva) 0))
          (rel-hi (if (< dhi level-end) (- dhi level-gva) level-bytes)))
      (declare (type (unsigned-byte 64) rel-lo rel-hi))
      (when (>= rel-lo rel-hi)
        (return-from texcache-dirty-row-band (values 0 0)))
      (if (/= bl 0)
          (let* ((gobs-x (ash (+ lwb 63) -6))
                 (blk-rows (ash 8 bh))
                 (row-blk-bytes (* (the (unsigned-byte 64) gobs-x) (ash 512 bh))))
            (declare (type (unsigned-byte 32) gobs-x blk-rows)
                     (type (unsigned-byte 64) row-blk-bytes))
            (when (= row-blk-bytes 0)
              (return-from texcache-dirty-row-band (values 0 lrows)))
            (let* ((by0 (floor rel-lo row-blk-bytes))
                   (by1 (floor (+ rel-hi row-blk-bytes -1) row-blk-bytes))
                   (row0 (min lrows (* (wrap 32 by0) blk-rows)))
                   (row1 (min lrows (* (wrap 32 by1) blk-rows))))
              (declare (type (unsigned-byte 64) by0 by1)
                       (type (unsigned-byte 32) row0 row1))
              (if (>= row0 row1) (values 0 0) (values row0 row1))))
          (let ((p64 lpitch))
            (declare (type (unsigned-byte 64) p64))
            (when (= p64 0)
              (return-from texcache-dirty-row-band (values 0 lrows)))
            (let ((row0 (min lrows (wrap 32 (floor rel-lo p64))))
                  (row1 (min lrows (wrap 32 (floor (+ rel-hi p64 -1) p64)))))
              (declare (type (unsigned-byte 32) row0 row1))
              (if (>= row0 row1) (values 0 0) (values row0 row1))))))))

(defun texcache-pitch-find (slot)
  "Pitch-band hash slot for texcache entry SLOT, or 4 if none."
  (declare (type (unsigned-byte 32) slot))
  (let ((c *texcache*))
    (dotimes (k 4 4)
      (when (= (aref (tcx-pitch-slot c) k) slot)
        (return-from texcache-pitch-find k)))))

(defun texcache-pitch-alloc (slot nbands)
  "Allocate or reset a pitch-band hash slot for texcache entry SLOT with NBANDS bands -> 0..3."
  (declare (type (unsigned-byte 32) slot nbands))
  (let ((c *texcache*)
        (k (texcache-pitch-find slot)))
    (declare (type (unsigned-byte 32) k))
    (when (= k 4)
      (setq k (tcx-pitch-next c))
      (setf (tcx-pitch-next c) (mod (+ k 1) 4)))
    (setf (aref (tcx-pitch-slot c) k) slot
          (aref (tcx-pitch-nbands c) k) nbands)
    (dotimes (b 64)
      (setf (aref (tcx-pitch-hashes c) (+ (* k 64) b)) 0))
    k))

(defun texcache-pitch-drop (slot)
  "Clear any pitch-band hash slot belonging to texcache entry SLOT."
  (declare (type (unsigned-byte 32) slot))
  (let ((c *texcache*))
    (dotimes (k 4)
      (when (= (aref (tcx-pitch-slot c) k) slot)
        (setf (aref (tcx-pitch-slot c) k) #xFFFFFFFF
              (aref (tcx-pitch-nbands c) k) 0))))
  nil)

(defun texcache-pitch-nbands (pslot)
  (declare (type (unsigned-byte 32) pslot))
  (aref (tcx-pitch-nbands *texcache*) pslot))

(defun texcache-pitch-hash (pslot b)
  (declare (type (unsigned-byte 32) pslot b))
  (aref (tcx-pitch-hashes *texcache*) (+ (* pslot 64) b)))

(defun texcache-set-pitch-hash (pslot b hash)
  (declare (type (unsigned-byte 32) pslot b) (type (unsigned-byte 64) hash))
  (setf (aref (tcx-pitch-hashes *texcache*) (+ (* pslot 64) b)) hash)
  nil)

(defmacro texcache-mark-dirty-range (gva bytes &optional translate-fn cwb-flush-gen)
  "Mark cached textures overlapping [GVA, GVA + BYTES) dirty (including physical aliases via TRANSLATE-FN) and invalidate buckets.
   When CWB-FLUSH-GEN is non-zero, any entry completely covered by [GVA, GVA + BYTES) whose recorded cwb-gen matches CWB-FLUSH-GEN
   already holds the flushed GPU pixels: skip marking it dirty, refresh its upload serial, and re-arm its wmem-watch for future CPU writes."
  (let ((tc (gensym "TC")) (g (gensym "G")) (n (gensym "N")) (end (gensym "END"))
        (cfg (gensym "CFG"))
        (w-tr (gensym "WTR")) (w-cpu (gensym "WCPU")) (w-cend (gensym "WCEND"))
        (i (gensym "I")) (tb (gensym "TB")) (ts (gensym "TS")) (te (gensym "TE"))
        (lo (gensym "LO")) (hi (gensym "HI"))
        (t-tr (gensym "TTR")) (t-cpu (gensym "TCPU")) (t-cend (gensym "TCEND"))
        (olo (gensym "OLO")) (ohi (gensym "OHI")))
    `(let* ((,tc *texcache*) (,g ,gva) (,n ,bytes) (,end (wrap 64 (+ ,g ,n)))
            ,@(when cwb-flush-gen `((,cfg ,cwb-flush-gen)))
            (,w-tr ,(if translate-fn `(if (> ,n 0) (,translate-fn ,g) 0) 0))
            (,w-cpu (if (/= ,w-tr 0) (ldb (byte 39 0) ,w-tr) 0))
            (,w-cend (if (/= ,w-tr 0) (wrap 64 (+ ,w-cpu ,n)) 0)))
       (declare (type (unsigned-byte 64) ,g ,n ,end ,@(when cwb-flush-gen `(,cfg)) ,w-tr ,w-cpu ,w-cend))
       (texcache-wrote ,g ,n)
       (when (> ,n 0)
         (dotimes (,i (tcx-count ,tc))
           (when (/= (aref (tcx-image ,tc) ,i) 0)
             (let* ((,tb (aref (tcx-address ,tc) ,i))
                    (,ts (aref (tcx-bytes ,tc) ,i))
                    (,te (wrap 64 (+ ,tb ,ts))))
               (declare (type (unsigned-byte 64) ,tb ,ts ,te))
               (cond
                 ((and (> ,ts 0) (< ,g ,te) (< ,tb ,end))
                  ,(if cwb-flush-gen
                       `(if (and (/= ,cfg 0) (= (aref (tcx-cwb-gen ,tc) ,i) ,cfg)
                                 (<= ,g ,tb) (<= ,te ,end))
                            (progn
                              (setf (aref (tcx-cwb-gen ,tc) ,i) 0)
                              (texcache-uploaded ,i)
                              (setf (aref (tcx-watch-seen ,tc) ,i)
                                    (texcache-wmem-arm-range ,tb ,ts)))
                            (let ((,lo (if (> ,g ,tb) ,g ,tb))
                                  (,hi (if (< ,end ,te) ,end ,te)))
                              (declare (type (unsigned-byte 64) ,lo ,hi))
                              (setf (aref (tcx-cwb-gen ,tc) ,i) 0)
                              (texcache-mark-dirty ,i ,lo ,hi)))
                       `(let ((,lo (if (> ,g ,tb) ,g ,tb))
                              (,hi (if (< ,end ,te) ,end ,te)))
                          (declare (type (unsigned-byte 64) ,lo ,hi))
                          (setf (aref (tcx-cwb-gen ,tc) ,i) 0)
                          (texcache-mark-dirty ,i ,lo ,hi))))
                 ,@(when translate-fn
                     `(((and (> ,ts 0) (/= ,w-tr 0))
                        (let ((,t-tr (,translate-fn ,tb)))
                          (declare (type (unsigned-byte 64) ,t-tr))
                          (when (/= ,t-tr 0)
                            (let* ((,t-cpu (ldb (byte 39 0) ,t-tr))
                                   (,t-cend (wrap 64 (+ ,t-cpu ,ts))))
                              (declare (type (unsigned-byte 64) ,t-cpu ,t-cend))
                              (when (and (< ,w-cpu ,t-cend) (< ,t-cpu ,w-cend))
                                (let* ((,olo (if (> ,w-cpu ,t-cpu) (- ,w-cpu ,t-cpu) 0))
                                       (,ohi (if (< ,w-cend ,t-cend) (- ,w-cend ,t-cpu) ,ts))
                                       (,lo (wrap 64 (+ ,tb ,olo)))
                                       (,hi (wrap 64 (+ ,tb ,ohi))))
                                  (declare (type (unsigned-byte 64) ,olo ,ohi ,lo ,hi))
                                  (setf (aref (tcx-cwb-gen ,tc) ,i) 0)
                                  (texcache-mark-dirty ,i ,lo ,hi)
                                  (texcache-wrote ,lo (- ,hi ,lo)))))))))))))))
       nil)))

(defun texcache-valid (i)
  "1 when no bucket of entry I's bytes was written after its upload"
  (declare (type (unsigned-byte 32) i))
  (let ((c *texcache*))
    (texcache-range-valid (aref (tcx-address c) i) (aref (tcx-bytes c) i) (aref (tcx-serial c) i))))

(defun texcache-hash-bucket (address format size lt pitch bytes)
  "0..511 open-addressed hash bucket for texcache key"
  (declare (type (unsigned-byte 64) address size bytes) (type (unsigned-byte 32) format lt pitch))
  (let ((h (logxor (ash address -4) (logxor size (logxor bytes (logior format (ash lt 32)) (ash pitch 16))))))
    (declare (type (unsigned-byte 64) h))
    (setq h (logxor h (ash h -33)))
    (setq h (wrap 64 (* h #xFF51AFD7ED558CCD)))
    (logand (ash h -32) (+texcache-ht-mask+))))

(defun texcache-ht-insert (c idx address format size lt pitch bytes)
  (declare (type texcache c) (type (unsigned-byte 32) idx format lt pitch) (type (unsigned-byte 64) address size bytes))
  (let ((ht (tcx-ht c))
        (b (texcache-hash-bucket address format size lt pitch bytes)))
    (declare (type (unsigned-byte 32) b))
    (dotimes (step (+texcache-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type (unsigned-byte 32) cur))
        (when (or (= cur (+texcache-entries+)) (= cur idx))
          (setf (aref ht b) idx)
          (return-from texcache-ht-insert nil)))
      (setq b (logand (+ b 1) (+texcache-ht-mask+)))))
  nil)

(defun texcache-ht-remove (c idx address format size lt pitch bytes)
  "Remove IDX from tcx-ht using backward-shift deletion so no tombstones accumulate."
  (declare (type texcache c) (type (unsigned-byte 32) idx format lt pitch) (type (unsigned-byte 64) address size bytes))
  (let ((ht (tcx-ht c))
        (b (texcache-hash-bucket address format size lt pitch bytes))
        (hole (+texcache-ht-cap+)))
    (declare (type (unsigned-byte 32) b hole))
    (dotimes (step (+texcache-ht-cap+))
      (declare (ignore step))
      (let ((cur (aref ht b)))
        (declare (type (unsigned-byte 32) cur))
        (when (= cur (+texcache-entries+)) (return-from texcache-ht-remove nil))
        (when (= cur idx) (setq hole b) (return)))
      (setq b (logand (+ b 1) (+texcache-ht-mask+))))
    (when (< hole (+texcache-ht-cap+))
      (setf (aref ht hole) (+texcache-entries+))
      (let ((cur-b (logand (+ hole 1) (+texcache-ht-mask+))))
        (declare (type (unsigned-byte 32) cur-b))
        (dotimes (step (+texcache-ht-cap+))
          (declare (ignore step))
          (let ((e (aref ht cur-b)))
            (declare (type (unsigned-byte 32) e))
            (when (= e (+texcache-entries+)) (return))
            (let* ((home (texcache-hash-bucket (aref (tcx-address c) e) (aref (tcx-format c) e)
                                               (aref (tcx-size c) e) (aref (tcx-layout c) e)
                                               (aref (tcx-pitch c) e) (aref (tcx-bytes c) e)))
                   (dist-cur (logand (- cur-b home) (+texcache-ht-mask+)))
                   (dist-hole (logand (- hole home) (+texcache-ht-mask+))))
              (declare (type (unsigned-byte 32) home dist-cur dist-hole))
              (when (< dist-hole dist-cur)
                (setf (aref ht hole) e
                      (aref ht cur-b) (+texcache-entries+)
                      hole cur-b))))
          (setq cur-b (logand (+ cur-b 1) (+texcache-ht-mask+)))))))
  nil)

(defun texcache-probe (address format width height depth levels layout tile pitch bytes)
  "Read-only lookup of the texture key in *TEXCACHE* -> slot index (< +TEXCACHE-ENTRIES+) or +TEXCACHE-ENTRIES+ on miss.
   Does not allocate, evict, or update hit/written counters."
  (declare (type (unsigned-byte 64) address bytes)
           (type (unsigned-byte 32) format width height depth levels layout tile pitch))
  (let* ((c *texcache*)
         (size (logior (logand width #xFFFF) (ash (logand height #xFFFF) 16) (ash (logand depth #xFFFF) 32)
                       (ash (logand levels #xFFFF) 48)))
         (lt (logior (logand layout #xFF) (ash (logand tile #xFFFFFF) 8)))
         (ht (tcx-ht c))
         (b (texcache-hash-bucket address format size lt pitch bytes)))
    (declare (type (unsigned-byte 64) size) (type (unsigned-byte 32) lt b))
    (dotimes (step (+texcache-ht-cap+))
      (declare (ignore step))
      (let ((i (aref ht b)))
        (declare (type (unsigned-byte 32) i))
        (when (= i (+texcache-entries+)) (return-from texcache-probe (+texcache-entries+)))
        (when (and (= (aref (tcx-address c) i) address) (= (aref (tcx-format c) i) format)
                   (= (aref (tcx-size c) i) size) (= (aref (tcx-layout c) i) lt)
                   (= (aref (tcx-pitch c) i) pitch) (= (aref (tcx-bytes c) i) bytes))
          (return-from texcache-probe i)))
      (setq b (logand (+ b 1) (+texcache-ht-mask+)))))
  (+texcache-entries+))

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
    (let ((ht (tcx-ht c))
          (b (texcache-hash-bucket address format size lt pitch bytes)))
      (declare (type (unsigned-byte 32) b))
      (dotimes (step (+texcache-ht-cap+))
        (declare (ignore step))
        (let ((i (aref ht b)))
          (declare (type (unsigned-byte 32) i))
          (when (= i (+texcache-entries+)) (return))
          (when (and (= (aref (tcx-address c) i) address) (= (aref (tcx-format c) i) format)
                     (= (aref (tcx-size c) i) size) (= (aref (tcx-layout c) i) lt)
                     (= (aref (tcx-pitch c) i) pitch) (= (aref (tcx-bytes c) i) bytes))
            (setq found i)
            (return)))
        (setq b (logand (+ b 1) (+texcache-ht-mask+)))))
    (cond
      ((< found (+texcache-entries+))
       (setf (aref (tcx-used c) found) 1)
       (if (= (texcache-valid found) 1)
           (setf *texcache-fresh* 0 (tcx-hits c) (+ (tcx-hits c) 1))
           (setf *texcache-fresh* 1 (tcx-written c) (+ (tcx-written c) 1)))
       found)
      (t
       (let* ((evicting (>= (tcx-count c) (+texcache-entries+)))
              (i (if (not evicting)
                     (prog1 (tcx-count c) (setf (tcx-count c) (+ (tcx-count c) 1)))
                     (let ((cur (tcx-next c)))
                       (declare (type (unsigned-byte 32) cur))
                       (dotimes (step (+texcache-entries+))
                         (declare (ignore step))
                         (if (/= (aref (tcx-used c) cur) 0)
                             (setf (aref (tcx-used c) cur) 0
                                   cur (mod (+ cur 1) (+texcache-entries+)))
                             (return)))
                       (setf (tcx-next c) (mod (+ cur 1) (+texcache-entries+)))
                       (when (/= (aref (tcx-image c) cur) 0)
                         (setf (tcx-evicted c) (+ (tcx-evicted c) 1)))
                       cur))))
         (declare (type (unsigned-byte 32) i))
         (when evicting
           (texcache-ht-remove c i (aref (tcx-address c) i) (aref (tcx-format c) i) (aref (tcx-size c) i)
                               (aref (tcx-layout c) i) (aref (tcx-pitch c) i) (aref (tcx-bytes c) i))
           (present-tmemo-invalidate))
         (setf *texcache-evicted* (aref (tcx-image c) i)
               (aref (tcx-image c) i) 0
               (aref (tcx-address c) i) address (aref (tcx-format c) i) format (aref (tcx-size c) i) size
               (aref (tcx-layout c) i) lt (aref (tcx-pitch c) i) pitch (aref (tcx-bytes c) i) bytes
               (aref (tcx-serial c) i) 0
               (aref (tcx-hash c) i) 0
               (aref (tcx-check-serial c) i) 0
               (aref (tcx-watch-seen c) i) 0
               (aref (tcx-clean c) i) 0
               (aref (tcx-dirty-lo c) i) #xFFFFFFFFFFFFFFFF
               (aref (tcx-dirty-hi c) i) 0
               (aref (tcx-rt-gen c) i) 0
               (aref (tcx-cwb-gen c) i) 0
               (aref (tcx-nonrt-hash c) i) 0
               (aref (tcx-used c) i) 1
               *texcache-fresh* 1)
         (texcache-ht-insert c i address format size lt pitch bytes)
         (texcache-pitch-drop i)
         i)))))

(defconstant +texcache-pin-max+ 64)
(declaim (type (simple-array (unsigned-byte 32) (64)) *texcache-pin-img*)
         (type (unsigned-byte 32) *texcache-pin-n*))
(defvar *texcache-pin-img* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *texcache-pin-n* 0)

(defun texcache-pin-reset ()
  "Clear the set of texture images pinned for the current draw or dispatch."
  (setq *texcache-pin-n* 0)
  nil)

(defun texcache-pin-image (img)
  "Pin host texture image IMG for the remainder of the current draw or dispatch."
  (declare (type (unsigned-byte 32) img))
  (when (and (/= img 0) (< *texcache-pin-n* +texcache-pin-max+))
    (dotimes (k *texcache-pin-n*)
      (when (= (aref *texcache-pin-img* k) img)
        (return-from texcache-pin-image nil)))
    (setf (aref *texcache-pin-img* *texcache-pin-n*) img
          *texcache-pin-n* (+ *texcache-pin-n* 1)))
  nil)

(defun texcache-pinned-p (img)
  "1 when host texture image IMG is pinned for the current draw or dispatch, else 0."
  (declare (type (unsigned-byte 32) img))
  (when (or (= img 0) (= *texcache-pin-n* 0))
    (return-from texcache-pinned-p 0))
  (dotimes (k *texcache-pin-n* 0)
    (when (= (aref *texcache-pin-img* k) img)
      (return 1))))

(defun texcache-evict-lru (skip-slot)
  "Evict one live texcache entry (image /= 0, slot /= SKIP-SLOT, not pinned) using clock LRU, unlink it from the hash table,
   clear its slot metadata, and return (values evicted-slot evicted-image), or (values +TEXCACHE-ENTRIES+ 0) if none."
  (declare (type (unsigned-byte 32) skip-slot))
  (let* ((c *texcache*)
         (n (tcx-count c)))
    (declare (type (unsigned-byte 32) n))
    (when (= n 0)
      (return-from texcache-evict-lru (values (+texcache-entries+) 0)))
    (let ((cur (mod (tcx-next c) n))
          (victim (+texcache-entries+)))
      (declare (type (unsigned-byte 32) cur victim))
      (dotimes (pass 2)
        (declare (ignore pass))
        (dotimes (step n)
          (declare (ignore step))
          (let ((img (aref (tcx-image c) cur)))
            (declare (type (unsigned-byte 32) img))
            (when (and (/= cur skip-slot) (/= img 0) (= (texcache-pinned-p img) 0))
              (if (/= (aref (tcx-used c) cur) 0)
                  (setf (aref (tcx-used c) cur) 0)
                  (progn (setq victim cur) (return)))))
          (setq cur (mod (+ cur 1) n)))
        (when (< victim (+texcache-entries+)) (return)))
      (when (= victim (+texcache-entries+))
        (return-from texcache-evict-lru (values (+texcache-entries+) 0)))
      (let ((eimg (aref (tcx-image c) victim)))
        (declare (type (unsigned-byte 32) eimg))
        (texcache-ht-remove c victim (aref (tcx-address c) victim) (aref (tcx-format c) victim)
                            (aref (tcx-size c) victim) (aref (tcx-layout c) victim)
                            (aref (tcx-pitch c) victim) (aref (tcx-bytes c) victim))
        (texcache-pitch-drop victim)
        (setf (aref (tcx-image c) victim) 0
              (aref (tcx-address c) victim) 0
              (aref (tcx-format c) victim) 0
              (aref (tcx-size c) victim) 0
              (aref (tcx-layout c) victim) 0
              (aref (tcx-pitch c) victim) 0
              (aref (tcx-bytes c) victim) 0
              (aref (tcx-serial c) victim) 0
              (aref (tcx-hash c) victim) 0
              (aref (tcx-check-serial c) victim) 0
              (aref (tcx-watch-seen c) victim) 0
              (aref (tcx-clean c) victim) 0
              (aref (tcx-dirty-lo c) victim) #xFFFFFFFFFFFFFFFF
              (aref (tcx-dirty-hi c) victim) 0
              (aref (tcx-rt-gen c) victim) 0
              (aref (tcx-cwb-gen c) victim) 0
              (aref (tcx-nonrt-hash c) victim) 0
              (aref (tcx-used c) victim) 0
              (tcx-next c) (mod (+ victim 1) n)
              (tcx-evicted c) (+ (tcx-evicted c) 1))
        (present-tmemo-invalidate)
        (values victim eimg)))))

(defun texcache-uploaded (i)
  "entry I's upload is done: mark its buckets asked and record the write serial until a write over its bytes"
  (declare (type (unsigned-byte 32) i))
  (let ((c *texcache*))
    (texcache-mark (aref (tcx-address c) i) (aref (tcx-bytes c) i))
    (setf (aref (tcx-serial c) i) (tcx-now c)
          (aref (tcx-rt-gen c) i) 0
          (aref (tcx-cwb-gen c) i) 0
          (aref (tcx-nonrt-hash c) i) 0
          (tcx-uploads c) (+ (tcx-uploads c) 1)))
  (present-tmemo-invalidate)
  nil)

(defun texcache-watch-seen (i)
  "wmem-watch clock token recorded for texcache entry I, or 0 when not watched."
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-watch-seen *texcache*) i))

(defun texcache-set-watch-seen (i tok)
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) tok))
  (setf (aref (tcx-watch-seen *texcache*) i) tok)
  nil)

(defmacro define-texcache-wmem-ops ()
  "Define hardware wmem-watch texcache helpers when common.lisp is loaded, or 0-returning stubs for presenters
   that load texcache.lisp without common.lisp (e.g. XSPE_PRESENT_VD / XSPE_PRESENT_PC)."
  (if (and (boundp '*present-wpg*)
           (fboundp 'present-wpg-arm-and-now)
           (fboundp 'present-wpg-hw-clock)
           (fboundp 'present-wpg-guest-dirty-span))
      `(progn
         (defun texcache-wmem-arm-range (gva sz)
           "Arm hardware wmem-watch on [GVA, GVA + SZ) (<= +texcache-recheck-max-bytes+) before reading guest RAM -> watch token or 0.
            Caller must invoke this BEFORE reading guest memory and record the returned token on completion
            so any concurrent CPU write during upload faults and is detected on the next recheck."
           (declare (type (unsigned-byte 64) gva sz))
           (if (and (/= (pwpg-hw *present-wpg*) 0)
                    (/= gva 0) (> sz 0) (<= sz +texcache-recheck-max-bytes+))
               (present-wpg-arm-and-now gva sz)
               0))

         (defun texcache-wmem-recheck (i gva total-bytes gen)
           "Check hardware wmem-watch dirty pages for texcache entry I since its recorded token:
            0 = not watched / unsupported (caller falls back to content hash),
            1 = clean (0 dirty pages; note-clean updated, skip hash and upload),
            2 = partial dirty (<= 50% pages dirty; tight [dlo, dhi) marked, invalidated),
            3 = full dirty (> 50% pages dirty; full range marked, invalidated)."
           (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gva total-bytes gen))
           (when (= (pwpg-hw *present-wpg*) 0)
             (setf (aref (tcx-watch-seen *texcache*) i) 0)
             (return-from texcache-wmem-recheck 0))
           (let ((wseen (aref (tcx-watch-seen *texcache*) i)))
             (declare (type (unsigned-byte 64) wseen))
             (when (or (= wseen 0) (= total-bytes 0) (> total-bytes +texcache-recheck-max-bytes+))
               (return-from texcache-wmem-recheck 0))
             (let ((scan-tok (present-wpg-hw-clock)))
               (declare (type (unsigned-byte 64) scan-tok))
               (multiple-value-bind (dlo dhi dpages tpages)
                   (present-wpg-guest-dirty-span gva total-bytes wseen)
                 (declare (type (unsigned-byte 64) dlo dhi) (type (unsigned-byte 32) dpages tpages))
                 (when (= tpages 0)
                   (setf (aref (tcx-watch-seen *texcache*) i) 0)
                   (return-from texcache-wmem-recheck 0))
                 (cond
                   ((= dpages 0)
                    (when (/= scan-tok 0)
                      (setf (aref (tcx-watch-seen *texcache*) i) scan-tok))
                    (texcache-note-clean i gen)
                    1)
                   ((and (>= tpages 2) (<= dpages (ash tpages -1)) (< dlo dhi))
                    (texcache-mark-dirty i dlo dhi)
                    (texcache-invalidate i)
                    (texcache-reset-clean i gen)
                    2)
                   (t
                    (texcache-mark-dirty i 0 #xFFFFFFFFFFFFFFFF)
                    (texcache-invalidate i)
                    (texcache-reset-clean i gen)
                    3))))))

         (defun texcache-wmem-prepare-upload (i gva total-bytes partial-p)
           "Prepare hardware wmem-watch state BEFORE reading guest RAM for texcache entry I -> watch token to store on completion.
            On full upload (PARTIAL-P nil), arms [GVA, GVA + TOTAL-BYTES) and returns the pre-read token.
            On partial upload (PARTIAL-P non-nil), scans present-wpg-guest-dirty-span even when *texcache-fresh* = 1
            to union any CPU-dirty pages into [dlo, dhi) (promoting to full upload if unsupported or > 50% dirty),
            re-arms before reading, and returns min(scan-tok, pre-wseen) (or wseen if scan-tok = 0, or 0 if unwatched/arm failed)."
           (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gva total-bytes))
           (when (or (= (pwpg-hw *present-wpg*) 0) (= gva 0) (= total-bytes 0) (> total-bytes +texcache-recheck-max-bytes+))
             (return-from texcache-wmem-prepare-upload 0))
           (unless partial-p
             (return-from texcache-wmem-prepare-upload (texcache-wmem-arm-range gva total-bytes)))
           (let ((wseen (aref (tcx-watch-seen *texcache*) i)))
             (declare (type (unsigned-byte 64) wseen))
             (when (or (= *texcache-all-due* 1) (= wseen 0))
               (texcache-mark-dirty i 0 #xFFFFFFFFFFFFFFFF)
               (return-from texcache-wmem-prepare-upload (texcache-wmem-arm-range gva total-bytes)))
             (let ((scan-tok (present-wpg-hw-clock)))
               (declare (type (unsigned-byte 64) scan-tok))
               (multiple-value-bind (cdlo cdhi dpages tpages)
                   (present-wpg-guest-dirty-span gva total-bytes wseen)
                 (declare (type (unsigned-byte 64) cdlo cdhi) (type (unsigned-byte 32) dpages tpages))
                 (cond
                   ((or (= tpages 0)
                        (and (> dpages 0)
                             (not (and (>= tpages 2) (<= dpages (ash tpages -1)) (< cdlo cdhi)))))
                    (texcache-mark-dirty i 0 #xFFFFFFFFFFFFFFFF)
                    (texcache-wmem-arm-range gva total-bytes))
                   (t
                    (when (> dpages 0)
                      (texcache-mark-dirty i cdlo cdhi))
                    (let ((pre-wseen (texcache-wmem-arm-range gva total-bytes)))
                      (declare (type (unsigned-byte 64) pre-wseen))
                      (cond
                        ((= pre-wseen 0) 0)
                        ((= scan-tok 0) wseen)
                        (t (min scan-tok pre-wseen)))))))))))
      `(progn
         (defun texcache-wmem-arm-range (gva sz)
           (declare (type (unsigned-byte 64) gva sz) (ignorable gva sz))
           0)
         (defun texcache-wmem-recheck (i gva total-bytes gen)
           (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gva total-bytes gen)
                    (ignorable i gva total-bytes gen))
           0)
         (defun texcache-wmem-prepare-upload (i gva total-bytes partial-p)
           (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gva total-bytes)
                    (ignorable i gva total-bytes partial-p))
           0))))
(define-texcache-wmem-ops)

(defun texcache-wmem-arm (i)
  "Arm hardware wmem-watch on texcache entry I (<= 4 MiB) when active -> watch token or 0."
  (declare (type (unsigned-byte 32) i))
  (let* ((c *texcache*)
         (tok (texcache-wmem-arm-range (aref (tcx-address c) i) (aref (tcx-bytes c) i))))
    (declare (type (unsigned-byte 64) tok))
    (setf (aref (tcx-watch-seen c) i) tok)
    tok))

(defun texcache-image (i)
  "the host's handle of entry I's copy, 0 for none"
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-image *texcache*) i))

(defun texcache-set-image (i image)
  (declare (type (unsigned-byte 32) i image))
  (let ((c *texcache*))
    (setf (aref (tcx-image c) i) image
          (aref (tcx-rt-gen c) i) 0
          (aref (tcx-cwb-gen c) i) 0
          (aref (tcx-nonrt-hash c) i) 0))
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

(defun texcache-rt-gen (i)
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-rt-gen *texcache*) i))

(defun texcache-set-rt-gen (i gen)
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gen))
  (setf (aref (tcx-rt-gen *texcache*) i) gen)
  nil)

(defun texcache-cwb-gen (i)
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-cwb-gen *texcache*) i))

(defun texcache-set-cwb-gen (i gen)
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gen))
  (setf (aref (tcx-cwb-gen *texcache*) i) gen)
  nil)

(defun texcache-nonrt-hash (i)
  (declare (type (unsigned-byte 32) i))
  (aref (tcx-nonrt-hash *texcache*) i))

(defun texcache-set-nonrt-hash (i hash)
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) hash))
  (setf (aref (tcx-nonrt-hash *texcache*) i) hash)
  nil)

(declaim (type (unsigned-byte 8) *texcache-all-due*))
(defparameter *texcache-all-due* 0 "1: other memory may lie behind the textures' addresses, so each is looked at when it is used next")

(defun texcache-needs-recheck-p (i gen)
  "1 when texcache entry I is due for a CPU-write hash recheck at the time GEN (TEXCACHE-LOOK-GEN), else 0."
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gen))
  (when (= *texcache-all-due* 1)
    (setq *texcache-all-due* 0)
    (dotimes (k (+texcache-entries+))
      (setf (aref (tcx-clean *texcache*) k) 0 (aref (tcx-check-serial *texcache*) k) 0
            (aref (tcx-watch-seen *texcache*) k) 0 (aref (tcx-cwb-gen *texcache*) k) 0)))
  (let ((next (aref (tcx-check-serial *texcache*) i)))
    (declare (type (unsigned-byte 64) next))
    (if (or (= next 0) (>= gen next)) 1 0)))

;;; When a texture's memory is looked at again. A program's processor writes into it without a word to anybody, but only once the
;;; card has said that it is done with it: after a signal, a job's end or a frame. So the time counts those (TEXCACHE-LOOK-GEN):
;;; the frame above, the signals and jobs below. A texture that is new or was just written is looked at after each of them. One
;;; that stayed the same is looked at every few frames.

(declaim (type (unsigned-byte 64) *texcache-signals*))
(defparameter *texcache-signals* 0 "how often the card has said that it is done with something")
(defun texcache-signal () (setq *texcache-signals* (wrap 64 (+ *texcache-signals* 1))) nil)

(defun texcache-look-gen (frames jobs)
  "the time now: FRAMES so far, JOBS so far -> a number that only grows, never 0"
  (declare (type (unsigned-byte 32) frames) (type (unsigned-byte 64) jobs))
  (max 1 (logior (ash (the (unsigned-byte 64) frames) 32) (wrap 32 (+ jobs *texcache-signals*)))))

(defun texcache-look-epoch (frames jobs)
  "the same in 32 bits, for who only asks whether it is another time"
  (declare (type (unsigned-byte 32) frames) (type (unsigned-byte 64) jobs))
  (wrap 32 (+ frames jobs *texcache-signals*)))

(defun texcache-submit-epoch (frames jobs)
  "32-bit epoch advancing on frame or command-buffer submission boundaries (independent of intra-submit GPU signals)"
  (declare (type (unsigned-byte 32) frames) (type (unsigned-byte 64) jobs))
  (wrap 32 (+ frames jobs)))

(defconstant +texcache-recheck-most+ 8
  "the most frames between two looks at a texture whose memory did not change: as long can its old picture stay")

(defun texcache-note-clean (i gen)
  "entry I was looked at at the time GEN and is as it was. The next look: after the next signal, job or frame at first, then in 2, 4
   and at most +TEXCACHE-RECHECK-MOST+ frames"
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gen))
  (let* ((c *texcache*)
         (n (min 64 (+ (aref (tcx-clean c) i) 1))))
    (declare (type (unsigned-byte 8) n))
    (setf (aref (tcx-clean c) i) n
          (aref (tcx-check-serial c) i)
          (if (< n 4)
              (+ gen 1)
              (ash (+ (ash gen -32) (min +texcache-recheck-most+ (ash 1 (min 8 (- n 3))))) 32))))
  nil)

(defun texcache-reset-clean (i gen)
  "Reset clean-check streak for entry I after an upload or modification: looked at after the next signal, job or frame."
  (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) gen))
  (let ((c *texcache*))
    (setf (aref (tcx-clean c) i) 0
          (aref (tcx-check-serial c) i) (+ gen 1)))
  nil)

(defun texcache-invalidate (i)
  "mark cached texture entry I stale so the caller re-uploads it"
  (declare (type (unsigned-byte 32) i))
  (let ((c *texcache*))
    (setf (aref (tcx-clean c) i) 0
          (aref (tcx-rt-gen c) i) 0
          (aref (tcx-cwb-gen c) i) 0
          (aref (tcx-nonrt-hash c) i) 0
          *texcache-fresh* 1
          (tcx-written c) (+ (tcx-written c) 1)))
  nil)

(declaim (notinline present-guest-bytes-hash))
(defun present-guest-bytes-hash (address bytes)
  "Hash BYTES of guest memory at ADDRESS -> non-zero 64-bit hash, or 0 when no machine hook is installed."
  (declare (type (unsigned-byte 64) address bytes) (ignorable address bytes))
  0)

(declaim (type (simple-array (unsigned-byte 32) (128))
               *texcache-rt-ov-img* *texcache-rt-ov-sub* *texcache-rt-ov-w* *texcache-rt-ov-h*
               *texcache-rt-nonrt-sub*)
         (type (simple-array (unsigned-byte 8) (128)) *texcache-rt-ov-alias*)
         (type (simple-array (unsigned-byte 64) (128))
               *texcache-rt-ov-addr* *texcache-rt-ov-end* *texcache-rt-nonrt-addr* *texcache-rt-nonrt-len*)
         (type (unsigned-byte 64) *texcache-rt-ov-nonrt-hash*)
         (type (unsigned-byte 8) *texcache-rt-ov-attached* *texcache-rt-ov-note-clean*))
(defvar *texcache-rt-ov-img* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *texcache-rt-ov-sub* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *texcache-rt-ov-w*   (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *texcache-rt-ov-h*   (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *texcache-rt-ov-alias* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *texcache-rt-ov-addr* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *texcache-rt-ov-end*  (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *texcache-rt-nonrt-sub*  (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *texcache-rt-nonrt-addr* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *texcache-rt-nonrt-len*  (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defconstant +texcache-rt-overlay-max-layers+ 2048
  "Maximum 2D/cube array layer count supported by RT overlay (2048 in DX12, Metal, and Vulkan 1.4 / VP_KHR_roadmap_2022; Vulkan 1.0-1.3 minimum is 256).")
(defconstant +texcache-rt-overlay-max-levels+ 15
  "Maximum mipmap level count (1..15, up to 16384x16384) supported by RT overlay.")
(defparameter *texcache-rt-ov-nonrt-hash* 0)
(defparameter *texcache-rt-ov-attached* 0)
(defparameter *texcache-rt-ov-note-clean* 0)

(defun texcache-rt-nonrt-hash-step (nh sub addr len)
  "Fold one non-RT subresource (SUB, ADDR, LEN) into FNV-1a hash NH via PRESENT-GUEST-BYTES-HASH -> new hash or 0."
  (declare (type (unsigned-byte 64) nh addr len) (type (unsigned-byte 32) sub))
  (let ((sh (present-guest-bytes-hash addr len)))
    (declare (type (unsigned-byte 64) sh))
    (when (= sh 0)
      (return-from texcache-rt-nonrt-hash-step 0))
    (setq nh (logxor (wrap 64 (* nh #x100000001B3)) (the (unsigned-byte 64) sub)))
    (setq nh (logxor (wrap 64 (* nh #x100000001B3)) addr))
    (setq nh (logxor (wrap 64 (* nh #x100000001B3)) len))
    (setq nh (logxor (wrap 64 (* nh #x100000001B3)) sh))
    (if (= nh 0) 1 nh)))

(defun texcache-rt-nonrt-hash-compute (nonrt)
  "Hash the NONRT recorded non-RT subresources (mixing subresource id, base VA, byte length, and guest bytes)
   via PRESENT-GUEST-BYTES-HASH -> non-zero 64-bit hash, or 0 if any subresource cannot be hashed."
  (declare (type (unsigned-byte 32) nonrt))
  (let ((nh #xCBF29CE484222325))
    (declare (type (unsigned-byte 64) nh))
    (dotimes (k nonrt)
      (setq nh (texcache-rt-nonrt-hash-step nh
                                            (aref *texcache-rt-nonrt-sub* k)
                                            (aref *texcache-rt-nonrt-addr* k)
                                            (aref *texcache-rt-nonrt-len* k)))
      (when (= nh 0)
        (return-from texcache-rt-nonrt-hash-compute 0)))
    (if (= nh 0) 1 nh)))

(defun texcache-seed-nonrt-hash (iv base host-fmt w h layers levels layer-stride total-bytes mip-offs mip-count)
  "After a guaranteed-clean full upload of texcache slot IV, hash only the non-RT subresources of
   [BASE, BASE + TOTAL-BYTES) incrementally and store in TCX-NONRT-HASH when both active RT and
   non-RT subresources are present (hybrid texture)."
  (declare (type (unsigned-byte 32) iv host-fmt w h layers levels mip-count)
           (type (unsigned-byte 64) base layer-stride total-bytes)
           (type (simple-array (unsigned-byte 64) (16)) mip-offs))
  (when (or (= w 0) (= h 0) (= layers 0) (> layers +texcache-rt-overlay-max-layers+) (= levels 0) (> levels +texcache-rt-overlay-max-levels+)
            (and (= layers 1) (<= levels 1))
            (= layer-stride 0) (= total-bytes 0) (= host-fmt 0)
            (and (> levels 1) (< mip-count levels))
            (= (rtcache-occupied-p) 0))
    (return-from texcache-seed-nonrt-hash 0))
  (let ((any-rt 0))
    (declare (type (unsigned-byte 8) any-rt))
    (do-rtcache-overlapping (slot base total-bytes)
      (when (< slot (+rtcache-entries+))
        (setq any-rt 1)
        (return)))
    (when (= any-rt 0)
      (return-from texcache-seed-nonrt-hash 0)))
  (let ((tex-end (wrap 64 (+ base total-bytes)))
        (matched 0)
        (nonrt 0)
        (nh #xCBF29CE484222325))
    (declare (type (unsigned-byte 64) tex-end nh)
             (type (unsigned-byte 32) matched nonrt))
    (dotimes (sl layers)
      (let ((sbase (wrap 64 (+ base (* (the (unsigned-byte 64) sl) layer-stride)))))
        (declare (type (unsigned-byte 64) sbase))
        (dotimes (lv levels)
          (let* ((moff (if (= lv 0) 0 (aref mip-offs lv)))
                 (mend (if (< (+ lv 1) levels) (aref mip-offs (+ lv 1)) layer-stride)))
            (declare (type (unsigned-byte 64) moff mend))
            (when (or (>= moff layer-stride) (<= mend moff))
              (return-from texcache-seed-nonrt-hash 0))
            (let* ((mbase (wrap 64 (+ sbase moff)))
                   (mstop (min (wrap 64 (+ sbase mend)) tex-end)))
              (declare (type (unsigned-byte 64) mbase mstop))
              (when (<= mstop mbase)
                (return-from texcache-seed-nonrt-hash 0))
              (let ((rtm (rtcache-at mbase))
                    (sub (logior lv (ash sl 8))))
                (declare (type (unsigned-byte 32) rtm sub))
                (if (/= rtm 0)
                    (setq matched (+ matched 1))
                    (progn
                      (setq nh (texcache-rt-nonrt-hash-step nh sub mbase (- mstop mbase)))
                      (when (= nh 0)
                        (return-from texcache-seed-nonrt-hash 0))
                      (setq nonrt (+ nonrt 1))))))))))
    (when (and (> matched 0) (> nonrt 0))
      (let ((fin (if (= nh 0) 1 nh)))
        (declare (type (unsigned-byte 64) fin))
        (setf (aref (tcx-nonrt-hash *texcache*) iv) fin)
        (return-from texcache-seed-nonrt-hash fin))))
  0)

(defun texcache-rt-overlay-plan (iv gfx base host-fmt w h layers levels layer-stride total-bytes mip-offs mip-count look-gen compat-fmt)
  "Side-effect-free validator for hybrid GPU-to-GPU RT overlay onto texcache slot IV. Validates every
   (layer, level) subresource of [BASE, BASE + TOTAL-BYTES), records matched RT copies in *TEXCACHE-RT-OV-*,
   and outputs *TEXCACHE-RT-OV-NONRT-HASH* and *TEXCACHE-RT-OV-NOTE-CLEAN* for the caller to commit only
   after all backend checks and copies succeed. When COMPAT-FMT is non-zero (e.g. D16_UNORM for R16_UNORM
   or D32_SFLOAT for R32_SFLOAT), matching depth RTs are accepted and tagged in *TEXCACHE-RT-OV-ALIAS*.
   Clean, unattached non-matched interior RTs outside matched RT subresources are allowed; returns
   (values matched gh any-attached), or (values 0 0 0) on any mismatch, dirty non-RT subresource,
   dirty/attached/zero-span/matched-RT-overlapping interior RT, or failed/unseeded due CPU recheck."
  (declare (type (unsigned-byte 32) iv host-fmt w h layers levels mip-count compat-fmt)
           (type core:gfx gfx)
           (type (unsigned-byte 64) base layer-stride total-bytes look-gen)
           (type (simple-array (unsigned-byte 64) (16)) mip-offs))
  (setq *texcache-rt-ov-nonrt-hash* 0
        *texcache-rt-ov-note-clean* 0)
  (when (or (= w 0) (= h 0) (= layers 0) (> layers +texcache-rt-overlay-max-layers+) (= levels 0) (> levels +texcache-rt-overlay-max-levels+)
            (and (= layers 1) (<= levels 1))
            (= layer-stride 0) (= total-bytes 0) (= host-fmt 0)
            (and (> levels 1) (< mip-count levels))
            (= (rtcache-occupied-p) 0)
            (= *texcache-all-due* 1))
    (return-from texcache-rt-overlay-plan (values 0 0 0)))
  (let ((any-rt 0))
    (declare (type (unsigned-byte 8) any-rt))
    (do-rtcache-overlapping (slot base total-bytes)
      (when (< slot (+rtcache-entries+))
        (setq any-rt 1)
        (return)))
    (when (= any-rt 0)
      (return-from texcache-rt-overlay-plan (values 0 0 0))))
  (let* ((c *texcache*)
         (dlo (aref (tcx-dirty-lo c) iv))
         (dhi (aref (tcx-dirty-hi c) iv))
         (serial (aref (tcx-serial c) iv))
         (prev (aref (tcx-nonrt-hash c) iv))
         (recheck-due (and (/= look-gen 0) (/= (texcache-needs-recheck-p iv look-gen) 0)))
         (need-hash (and (/= look-gen 0) (or recheck-due (= prev 0))))
         (has-dirty (< dlo dhi))
         (tex-end (wrap 64 (+ base total-bytes)))
         (matched 0)
         (nonrt 0)
         (nh #xCBF29CE484222325)
         (nh-ok 1)
         (gh 1)
         (any-attached 0))
    (declare (type (unsigned-byte 64) dlo dhi serial prev tex-end nh gh)
             (type (unsigned-byte 32) matched nonrt)
             (type (unsigned-byte 8) nh-ok any-attached))
    (when (and (not has-dirty) (= (texcache-valid iv) 0))
      (return-from texcache-rt-overlay-plan (values 0 0 0)))
    (dotimes (sl layers)
      (let ((sbase (wrap 64 (+ base (* (the (unsigned-byte 64) sl) layer-stride)))))
        (declare (type (unsigned-byte 64) sbase))
        (dotimes (lv levels)
          (let* ((moff (if (= lv 0) 0 (aref mip-offs lv)))
                 (mend (if (< (+ lv 1) levels) (aref mip-offs (+ lv 1)) layer-stride)))
            (declare (type (unsigned-byte 64) moff mend))
            (when (or (>= moff layer-stride) (<= mend moff))
              (return-from texcache-rt-overlay-plan (values 0 0 0)))
            (let* ((mbase (wrap 64 (+ sbase moff)))
                   (mstop (min (wrap 64 (+ sbase mend)) tex-end)))
              (declare (type (unsigned-byte 64) mbase mstop))
              (when (<= mstop mbase)
                (return-from texcache-rt-overlay-plan (values 0 0 0)))
              (let ((rtm (rtcache-at mbase))
                    (sub (logior lv (ash sl 8))))
                (declare (type (unsigned-byte 32) rtm sub))
                (if (/= rtm 0)
                    (let* ((lw (max 1 (ash w (- lv))))
                           (lh (max 1 (ash h (- lv))))
                           (rslot (rtcache-slot-of rtm))
                           (rspan (if (< rslot (+rtcache-entries+)) (aref (rtc-span-bytes *rtcache*) rslot) 0)))
                      (declare (type (unsigned-byte 32) lw lh rslot)
                               (type (unsigned-byte 64) rspan))
                      (unless (and (< matched 128) (> rspan 0) (<= rspan (- mstop mbase)))
                        (return-from texcache-rt-overlay-plan (values 0 0 0)))
                      (multiple-value-bind (mw mh mfmt) (rtcache-dims rtm)
                        (declare (type (unsigned-byte 32) mw mh mfmt))
                        (let ((is-alias (and (/= mfmt host-fmt) (/= compat-fmt 0) (= mfmt compat-fmt))))
                          (unless (and (or (= mfmt host-fmt) is-alias) (>= mw lw) (>= mh lh))
                            (return-from texcache-rt-overlay-plan (values 0 0 0)))
                          (setf (aref *texcache-rt-ov-img* matched) rtm
                                (aref *texcache-rt-ov-sub* matched) sub
                                (aref *texcache-rt-ov-w* matched) lw
                                (aref *texcache-rt-ov-h* matched) lh
                                (aref *texcache-rt-ov-alias* matched) (if is-alias 1 0)
                                (aref *texcache-rt-ov-addr* matched) mbase
                                (aref *texcache-rt-ov-end* matched) mstop)
                          (setq matched (+ matched 1)))
                        (rtcache-touch-slot *rtcache* rslot)
                        (when (rtcache-attached-p gfx rtm nil)
                          (setq any-attached 1))
                        (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (the (unsigned-byte 64) sub)))
                        (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (the (unsigned-byte 64) rtm)))
                        (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (rtcache-epoch rtm)))
                        (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (wrap 64 (+ 1 (rtcache-write-gen rtm)))))))
                    (let ((mlen (- mstop mbase)))
                      (declare (type (unsigned-byte 64) mlen))
                      (when (or (and has-dirty (< dlo mstop) (< mbase dhi))
                                (= (texcache-range-valid mbase mlen serial) 0))
                        (return-from texcache-rt-overlay-plan (values 0 0 0)))
                      (when (and need-hash (= nh-ok 1))
                        (if (and recheck-due (= prev 0))
                            (return-from texcache-rt-overlay-plan (values 0 0 0))
                            (progn
                              (setq nh (texcache-rt-nonrt-hash-step nh sub mbase mlen))
                              (when (= nh 0) (setq nh-ok 0)))))
                      (setq nonrt (+ nonrt 1))))))))))
    (when (= matched 0)
      (return-from texcache-rt-overlay-plan (values 0 0 0)))
    (let ((rc *rtcache*))
      (do-rtcache-overlapping (slot base total-bytes)
        (let ((img (aref (rtc-image rc) slot))
              (found 0))
          (declare (type (unsigned-byte 32) img) (type (unsigned-byte 8) found))
          (dotimes (k matched)
            (when (= (aref *texcache-rt-ov-img* k) img)
              (setq found 1)
              (return)))
          (when (= found 0)
            (let* ((rlo (aref (rtc-address rc) slot))
                   (rspan (aref (rtc-span-bytes rc) slot))
                   (rhi (wrap 64 (+ rlo rspan))))
              (declare (type (unsigned-byte 64) rlo rspan rhi))
              (when (or (/= (aref (rtc-dirty rc) slot) 0)
                        (rtcache-attached-p gfx img nil)
                        (= rspan 0)
                        (<= rhi rlo))
                (return-from texcache-rt-overlay-plan (values 0 0 0)))
              (dotimes (k matched)
                (when (and (< rlo (aref *texcache-rt-ov-end* k))
                           (< (aref *texcache-rt-ov-addr* k) rhi))
                  (return-from texcache-rt-overlay-plan (values 0 0 0)))))))))
    (if (= nonrt 0)
        ;; 100%-RT: skip CPU recheck; on commit clear nonrt-hash, clean streak, and check-serial
        ;; so Hybrid->100%-RT->Hybrid is immediately due (needs-recheck-p == 1) and bails on prev == 0.
        (setq *texcache-rt-ov-nonrt-hash* 0
              *texcache-rt-ov-note-clean* 2)
        (let ((fin (if (= nh-ok 1) (if (= nh 0) 1 nh) 0)))
          (declare (type (unsigned-byte 64) fin))
          (cond ((= look-gen 0)
                 (setq *texcache-rt-ov-nonrt-hash* prev
                       *texcache-rt-ov-note-clean* 0))
                (recheck-due
                 ;; Due recheck: never accept prev == 0 (unverified RAM); require exact hash match.
                 (when (or (= prev 0) (= fin 0) (/= fin prev))
                   (return-from texcache-rt-overlay-plan (values 0 0 0)))
                 (setq *texcache-rt-ov-nonrt-hash* prev
                       *texcache-rt-ov-note-clean* 1))
                (t
                 ;; Not yet due (guaranteed clean since upload): seed nonrt-hash if unseeded.
                 (setq *texcache-rt-ov-nonrt-hash* (if (= prev 0) fin prev)
                       *texcache-rt-ov-note-clean* 0)))))
    (when (= gh 0) (setq gh 1))
    (values matched gh any-attached)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(texcache-rt-3d-comp-plan) :present))

(defun texcache-rt-3d-comp-plan (iv gfx base host-fmt w h d levels bw bh bpb bl-bh bl-bd total-bytes look-gen compat0 compat1)
  "Side-effect-free validator for 3D texture slice composition from active 2D render targets — both uncompressed
   (bw=1, bh=1, bpb in {1,2,4,8,16}) and block-compressed (bw>1, bh>1, bpb in {8,16}, e.g. RG32UI/RGBA16UI or
   RGBA32UI rendered a texel per block), including both contiguous (lbd=0 or 1x1-block XY) and interleaved-Z
   (lbd>0, gobs-x>1 or blocks-y>1, matching rt-bd=lbd) block-linear 3D layouts. Walks mip/Z slice offsets,
   matches active 2D RTs whose format is COMPAT0 or COMPAT1 and whose dimensions cover ceil(tw/bw) x ceil(th/bh),
   and records matched slice copies in *TEXCACHE-RT-OV-* (sub = (logior lv (ash z 8))) -> (values matched gh any-attached),
   or (values 0 0 0)."
  (declare (type (unsigned-byte 32) iv host-fmt w h d levels bw bh bpb bl-bh bl-bd compat0 compat1)
           (type core:gfx gfx)
           (type (unsigned-byte 64) base total-bytes look-gen))
  (setq *texcache-rt-ov-nonrt-hash* 0
        *texcache-rt-ov-note-clean* 0)
  (when (or (= w 0) (= h 0) (<= d 1) (= levels 0) (> levels +texcache-rt-overlay-max-levels+)
            (not (or (and (= bw 1) (= bh 1) (or (= bpb 1) (= bpb 2) (= bpb 4) (= bpb 8) (= bpb 16)))
                     (and (> bw 1) (> bh 1) (or (= bpb 8) (= bpb 16)))))
            (> bl-bh 5) (> bl-bd 5)
            (= total-bytes 0) (= host-fmt 0) (and (= compat0 0) (= compat1 0))
            (= (rtcache-occupied-p) 0) (= *texcache-all-due* 1))
    (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
  (let* ((c *texcache*)
         (dlo (aref (tcx-dirty-lo c) iv))
         (dhi (aref (tcx-dirty-hi c) iv))
         (serial (aref (tcx-serial c) iv))
         (has-dirty (< dlo dhi))
         (tex-end (wrap 64 (+ base total-bytes)))
         (level-off 0)
         (matched 0)
         (nonrt 0)
         (gh 1)
         (any-attached 0))
    (declare (type (unsigned-byte 64) dlo dhi serial tex-end level-off gh)
             (type (unsigned-byte 32) matched nonrt)
             (type (unsigned-byte 8) any-attached))
    (when (or (<= tex-end base)
              (and (not has-dirty) (= (texcache-valid iv) 0)))
      (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
    (dotimes (lv levels)
      (let* ((tw (max 1 (ash w (- lv))))
             (th (max 1 (ash h (- lv))))
             (td (max 1 (ash d (- lv))))
             (blk-w (floor (+ tw (- bw 1)) bw))
             (blk-h (floor (+ th (- bh 1)) bh))
             (lbh (core:gfx-bl-level-bh blk-h bl-bh))
             (lbd (core:gfx-bl-level-bd td bl-bd 0)))
        (declare (type (unsigned-byte 32) tw th td blk-w blk-h lbh lbd))
        (let* ((gobs-x (ash (+ (* blk-w bpb) 63) -6))
               (blocks-y (ash (+ (ash (+ blk-h 7) -3) (- (ash 1 lbh) 1)) (- lbh)))
               (block-size (ash 512 lbh))
               (slab-size (* (the (unsigned-byte 64) gobs-x)
                             (the (unsigned-byte 64) blocks-y)
                             (the (unsigned-byte 64) block-size)))
               (bd-mask (- (ash 1 lbd) 1))
               (zslab-size (ash slab-size lbd))
               (interleaved-p (and (> lbd 0) (or (> gobs-x 1) (> blocks-y 1))))
               (slice-reach (- zslab-size (* (the (unsigned-byte 64) bd-mask)
                                             (the (unsigned-byte 64) block-size))))
               (td-pad (logand (+ td bd-mask) (lognot bd-mask)))
               (level-size (* slab-size (the (unsigned-byte 64) td-pad)))
               (lbase (wrap 64 (+ base level-off))))
          (declare (type (unsigned-byte 32) gobs-x blocks-y block-size bd-mask td-pad)
                   (type (unsigned-byte 64) slab-size zslab-size slice-reach level-size lbase))
          (when (or (= level-size 0) (> level-size (- total-bytes level-off)))
            (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
          (dotimes (z td)
            (let* ((zoff (+ (* (the (unsigned-byte 64) (ash z (- lbd))) zslab-size)
                            (* (the (unsigned-byte 64) (logand z bd-mask))
                               (the (unsigned-byte 64) block-size))))
                   (sbase (wrap 64 (+ lbase zoff)))
                   (rtm (rtcache-at sbase))
                   (sub (logior lv (ash z 8))))
              (declare (type (unsigned-byte 64) zoff sbase)
                       (type (unsigned-byte 32) rtm sub))
              (if (/= rtm 0)
                  (let* ((rc *rtcache*)
                         (rslot (rtcache-slot-of rtm))
                         (rspan (if (< rslot (+rtcache-entries+)) (aref (rtc-span-bytes rc) rslot) 0))
                         (rtile (if (< rslot (+rtcache-entries+)) (aref (rtc-tile-mode rc) rslot) 0))
                         (rt-bh (logand rtile 15))
                         (rt-bd (ash rtile -4))
                         (eff-rspan (cond (interleaved-p
                                           (if (and (= rt-bd lbd) (= rspan zslab-size))
                                               slice-reach
                                               0))
                                          ((and (= gobs-x 1) (= blocks-y 1) (> rt-bd 0)
                                                (= rspan (ash slab-size rt-bd)))
                                           slab-size)
                                          (t rspan)))
                         (rstop (wrap 64 (+ sbase eff-rspan))))
                    (declare (type (unsigned-byte 32) rslot)
                             (type (unsigned-byte 8) rtile rt-bh rt-bd)
                             (type (unsigned-byte 64) rspan eff-rspan rstop))
                    (when (or (>= matched 128) (>= rslot (+rtcache-entries+))
                              (= eff-rspan 0) (> eff-rspan slice-reach) (<= rstop sbase) (> rstop tex-end)
                              (/= (aref (rtc-depth-p rc) rslot) 0)
                              (/= (aref (rtc-layout rc) rslot) (core:gfx-code texture-layout block-linear)))
                      (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
                    (multiple-value-bind (mw mh mfmt) (rtcache-dims rtm)
                      (declare (type (unsigned-byte 32) mw mh mfmt))
                      (unless (and (or (and (/= compat0 0) (= mfmt compat0))
                                       (and (/= compat1 0) (= mfmt compat1)))
                                   (>= mw blk-w) (>= mh blk-h)
                                   (if interleaved-p
                                       (= rt-bd lbd)
                                       (or (= rt-bd 0) (and (= gobs-x 1) (= blocks-y 1))))
                                   (= (core:gfx-bl-level-bh mh rt-bh) lbh)
                                   (= (ash (+ (* mw bpb) 63) -6) gobs-x))
                        (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
                      (setf (aref *texcache-rt-ov-img* matched) rtm
                            (aref *texcache-rt-ov-sub* matched) sub
                            (aref *texcache-rt-ov-w* matched) blk-w
                            (aref *texcache-rt-ov-h* matched) blk-h
                            (aref *texcache-rt-ov-alias* matched) 2
                            (aref *texcache-rt-ov-addr* matched) sbase
                            (aref *texcache-rt-ov-end* matched) rstop)
                      (setq matched (+ matched 1)))
                    (rtcache-touch-slot *rtcache* rslot)
                    (when (rtcache-attached-p gfx rtm nil)
                      (setq any-attached 1))
                    (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (the (unsigned-byte 64) sub)))
                    (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (the (unsigned-byte 64) rtm)))
                    (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (rtcache-epoch rtm)))
                    (setq gh (logxor (wrap 64 (* gh #x100000001B3)) (wrap 64 (+ 1 (rtcache-write-gen rtm))))))
                  (let* ((slen (min slice-reach (- tex-end sbase))))
                    (declare (type (unsigned-byte 64) slen))
                    (when (or (>= nonrt 128) (= slen 0)
                              (and has-dirty (< dlo (wrap 64 (+ sbase slen))) (< sbase dhi))
                              (= (texcache-range-valid sbase slen serial) 0))
                      (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
                    (setf (aref *texcache-rt-nonrt-sub* nonrt) sub
                          (aref *texcache-rt-nonrt-addr* nonrt) sbase
                          (aref *texcache-rt-nonrt-len* nonrt) slen)
                    (setq nonrt (+ nonrt 1))))))
          (setq level-off (wrap 64 (+ level-off level-size))))))
    (when (= matched 0)
      (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
    (let ((rc *rtcache*))
      (do-rtcache-overlapping (slot base total-bytes)
        (let ((img (aref (rtc-image rc) slot))
              (found 0))
          (declare (type (unsigned-byte 32) img) (type (unsigned-byte 8) found))
          (dotimes (k matched)
            (when (= (aref *texcache-rt-ov-img* k) img)
              (setq found 1)
              (return)))
          (when (= found 0)
            (let* ((rlo (aref (rtc-address rc) slot))
                   (rspan (aref (rtc-span-bytes rc) slot))
                   (rhi (wrap 64 (+ rlo rspan))))
              (declare (type (unsigned-byte 64) rlo rspan rhi))
              (when (or (/= (aref (rtc-dirty rc) slot) 0)
                        (rtcache-attached-p gfx img nil)
                        (= rspan 0) (<= rhi rlo))
                (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
              (dotimes (k matched)
                (when (and (< rlo (aref *texcache-rt-ov-end* k))
                           (< (aref *texcache-rt-ov-addr* k) rhi))
                  (return-from texcache-rt-3d-comp-plan (values 0 0 0)))))))))
    (if (= nonrt 0)
        (setq *texcache-rt-ov-nonrt-hash* 0
              *texcache-rt-ov-note-clean* 2)
        (let ((prev (aref (tcx-nonrt-hash c) iv)))
          (declare (type (unsigned-byte 64) prev))
          (cond ((= look-gen 0)
                 (setq *texcache-rt-ov-nonrt-hash* prev
                       *texcache-rt-ov-note-clean* 0))
                ((/= (texcache-needs-recheck-p iv look-gen) 0)
                 (when (= prev 0)
                   (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
                 (let ((nh (texcache-rt-nonrt-hash-compute nonrt)))
                   (declare (type (unsigned-byte 64) nh))
                   (when (or (= nh 0) (/= nh prev))
                     (return-from texcache-rt-3d-comp-plan (values 0 0 0)))
                   (setq *texcache-rt-ov-nonrt-hash* prev
                         *texcache-rt-ov-note-clean* 1)))
                (t
                 (setq *texcache-rt-ov-nonrt-hash*
                       (if (= prev 0) (texcache-rt-nonrt-hash-compute nonrt) prev)
                       *texcache-rt-ov-note-clean* 0)))))
    (when (= gh 0) (setq gh 1))
    (values matched gh any-attached)))

(defmacro texcache-recheck-hash (slot size sync-gen hash-expr &optional (max-bytes '+texcache-recheck-max-bytes+) on-clean)
  "When cached texture SLOT is up to MAX-BYTES and due for recheck at SYNC-GEN, query wmem-watch dirty pages
   first (narrowing <= 50% CPU writes to [dlo, dhi) partial-band uploads), falling back to HASH-EXPR."
  `(when (and (= *texcache-fresh* 0) (<= ,size ,max-bytes)
              (/= (texcache-needs-recheck-p ,slot ,sync-gen) 0))
     (let ((wres (texcache-wmem-recheck ,slot (aref (tcx-address *texcache*) ,slot) ,size ,sync-gen)))
       (declare (type (unsigned-byte 8) wres))
       (cond
         ((= wres 1)
          ,@(when on-clean (list on-clean)))
         ((/= wres 0) nil)
         (t
          (let ((cur-hash ,hash-expr))
            (declare (type (unsigned-byte 64) cur-hash))
            (if (/= cur-hash (texcache-hash ,slot))
                (progn
                  (texcache-mark-dirty ,slot 0 #xFFFFFFFFFFFFFFFF)
                  (texcache-invalidate ,slot)
                  (texcache-reset-clean ,slot ,sync-gen))
                (progn
                  (texcache-note-clean ,slot ,sync-gen)
                  ,@(when on-clean (list on-clean))))))))))

(defun texcache-sync-gen (uploads jobs now)
  "Non-zero generation key used to revalidate CPU-writable texture cache entries."
  (declare (type (unsigned-byte 32) uploads) (type (unsigned-byte 64) jobs now))
  (let ((g (wrap 64 (+ 1 (logxor uploads (ash jobs 20) (ash now 36))))))
    (declare (type (unsigned-byte 64) g))
    (if (= g 0) 1 g)))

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

(defun rtcache-finish-writeback (slot gva &optional (mark-dirty t))
  "Notify texcache of GPU writeback at GVA (unless MARK-DIRTY is nil because caller already invalidated with translation) and clear dirty flag for target SLOT."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) gva))
  (let ((rc *rtcache*))
    (when mark-dirty
      (texcache-mark-dirty-range gva (aref (rtc-span-bytes rc) slot)))
    (setf (aref (rtc-dirty rc) slot) 0)
    (core:rtcache-dirty-remove rc slot))
  nil)

(declaim (type (simple-array (unsigned-byte 32) (512)) *rtcache-evict-slots* *rtcache-evict-imgs*)
         (type (simple-array (unsigned-byte 64) (512)) *rtcache-evict-addrs*))
(defvar *rtcache-evict-slots* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *rtcache-evict-imgs*  (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *rtcache-evict-addrs* (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0))

(defun rtcache-full-color-clear-p (g x y w h rw rh)
  "1 when G's clear event overwrites the entire colour surface [0, RW) x [0, RH) with full write mask #xF."
  (declare (type core:gfx g) (type (signed-byte 32) x y) (type (unsigned-byte 32) w h rw rh))
  (if (and (= x 0) (= y 0) (> rw 0) (> rh 0) (>= w rw) (>= h rh)
           (= (logand (core:gfx-ref g clear write-mask) #xF) #xF))
      1 0))

(defun rtcache-full-depth-clear-p (g aspects has-stencil x y w h rw rh)
  "1 when G's clear event overwrites the entire depth (and stencil, when HAS-STENCIL /= 0) surface [0, RW) x [0, RH)."
  (declare (type core:gfx g) (type (unsigned-byte 32) aspects has-stencil w h rw rh)
           (type (signed-byte 32) x y))
  (if (and (= x 0) (= y 0) (> rw 0) (> rh 0) (>= w rw) (>= h rh)
           (logbitp 1 aspects)
           (or (= has-stencil 0)
               (and (logbitp 2 aspects)
                    (= (core:gfx-ref g clear stencil-mask) #xFF))))
      1 0))

(defun rtcache-evict-covered (gfx img &optional (cleared-span 0) (bpp 0))
  "Evict every unattached cached RT slot J /= SLOT whose guest bytes are provably 100%-overwritten by a full
   clear of IMG (texel size BPP bytes):
   - exact-match geometry (same address, span, width, height, layout, pitch, tile-mode) when SPAN >= RSPAN; or
   - strictly contained inside the zero-padding proven-covered prefix [addr, addr + covered-span):
     * tightly-packed linear (pitch == 0 or pitch == width * bpp): min(span, width * bpp * height),
     * single-row linear (height == 1): min(span, width * bpp) (excludes row-tail padding),
     * multi-row non-tight linear (height > 1, pitch > width * bpp): 0 (never evicts row-tail padding),
     * block-linear (bd == 0, (width * bpp) mod 64 == 0): min(span, (width*bpp/64) * (512<<bh) * floor(h/(8<<bh)))
       (excludes both horizontal GOB tail padding and any partial trailing block-row).
   Snapshots matching slots before calling RTCACHE-CLEAR-SLOT so dirty/hash lists are never mutated mid-scan,
   invalidates rt-tmemo when any slot is evicted, and returns the evicted count."
  (declare (type core:gfx gfx) (type (unsigned-byte 32) img bpp) (type (unsigned-byte 64) cleared-span))
  (when (or (= img 0) (= (rtcache-occupied-p) 0))
    (return-from rtcache-evict-covered 0))
  (let* ((rc *rtcache*)
         (slot (rtcache-slot-of img)))
    (declare (type (unsigned-byte 32) slot))
    (when (>= slot (+rtcache-entries+))
      (return-from rtcache-evict-covered 0))
    (let* ((addr (aref (rtc-address rc) slot))
           (rspan (aref (rtc-span-bytes rc) slot))
           (w (aref (rtc-width rc) slot))
           (h (aref (rtc-height rc) slot))
           (layout (aref (rtc-layout rc) slot))
           (pitch (aref (rtc-pitch rc) slot))
           (tile (aref (rtc-tile-mode rc) slot))
           (span (if (> cleared-span 0) (min cleared-span rspan) rspan))
           (row-bytes (if (and (> w 0) (> bpp 0)) (* (the (unsigned-byte 64) w) bpp) 0))
           (covered-span 0)
           (total 0))
      (declare (type (unsigned-byte 64) addr rspan span row-bytes covered-span)
               (type (unsigned-byte 32) w h pitch total)
               (type (unsigned-byte 8) layout tile))
      (when (or (= addr 0) (= span 0) (= w 0) (= h 0))
        (return-from rtcache-evict-covered 0))
      (when (> row-bytes 0)
        (cond
          ((= layout (core:gfx-code texture-layout linear))
           (cond
             ((or (= pitch 0) (= pitch row-bytes))
              (setq covered-span (min span (* row-bytes h))))
             ((= h 1)
              (setq covered-span (min span row-bytes)))))
          ((= layout (core:gfx-code texture-layout block-linear))
           (let ((bh (logand tile 15))
                 (bd (ash tile -4)))
             (declare (type (unsigned-byte 32) bh bd))
             (when (and (= bd 0) (<= bh 5) (= (logand row-bytes 63) 0))
               (let* ((blk-h (ash 8 bh))
                      (full-blk-rows (floor h blk-h))
                      (gobs-x (ash row-bytes -6))
                      (blk-bytes (ash (the (unsigned-byte 64) 512) bh))
                      (bl-cov (* gobs-x blk-bytes full-blk-rows)))
                 (declare (type (unsigned-byte 32) blk-h full-blk-rows)
                          (type (unsigned-byte 64) gobs-x blk-bytes bl-cov))
                 (setq covered-span (min span bl-cov))))))))
      (let ((n 0))
        (declare (type (unsigned-byte 32) n))
        (dotimes (j (+rtcache-entries+))
          (when (and (/= j slot) (< n 512))
            (let ((jimg (aref (rtc-image rc) j))
                  (tg (aref (rtc-address rc) j))
                  (ts (aref (rtc-span-bytes rc) j)))
              (declare (type (unsigned-byte 32) jimg) (type (unsigned-byte 64) tg ts))
              (when (and (/= jimg 0) (/= tg 0) (> ts 0)
                         (or (and (= tg addr) (= ts rspan) (>= span rspan)
                                  (= (aref (rtc-width rc) j) w)
                                  (= (aref (rtc-height rc) j) h)
                                  (= (aref (rtc-layout rc) j) layout)
                                  (= (aref (rtc-pitch rc) j) pitch)
                                  (= (aref (rtc-tile-mode rc) j) tile))
                             (and (> covered-span 0)
                                  (<= addr tg)
                                  (<= (- tg addr) covered-span)
                                  (<= ts (- covered-span (- tg addr)))))
                         (not (rtcache-attached-p gfx jimg nil)))
                (setf (aref *rtcache-evict-slots* n) j
                      (aref *rtcache-evict-imgs* n) jimg
                      (aref *rtcache-evict-addrs* n) tg)
                (setq n (+ n 1))))))
        (dotimes (k n)
          (rtcache-clear-slot rc (aref *rtcache-evict-slots* k)))
        (setq total n))
      (when (> total 0)
        (present-rt-tmemo-invalidate))
      total)))

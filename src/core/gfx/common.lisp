;;;; common.lisp - backend-neutral presenter logic shared by Vulkan, Metal, and future backends.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Holds no GPU API symbols (no isa.vk, isa.mtl, or future isa.wgpu):
;;;;   - 64-bit FNV-1a key hashing (PRESENT-MIX, DEFINE-PRESENT-KEY-FN)
;;;;   - abstract graphics state copying (PRESENT-COPY-GFX)
;;;;   - guest surface format names and depth check
;;;;   - shared state resets, upload chunk tracking, target/pipeline cache
;;;;     lookup and round-robin eviction, aspect-preserving fit rectangles,
;;;;     alignment, skip counters, and one-time missing-format reporting.

(in-package :present)

(defun present-mix (h v)
  "FNV-1a over 64-bit values"
  (declare (type (unsigned-byte 64) h v))
  (wrap 64 (* (logxor h v) #x100000001B3)))

(defmacro define-present-key-fn (name fields-fn)
  "Define (NAME gfx) hashing the fields returned by FIELDS-FN with FNV-1a"
  (flet ((value (f form) (if (eq (gfx-lisp-type (gff-type f)) 'single-float) `(f32-bits ,form) form)))
    `(defun ,name (gfx)
       "the hash of the fields of GFX a state object bakes"
       (declare (type gfx gfx))
       (let ((h #xCBF29CE484222325))
         (declare (type (unsigned-byte 64) h))
         ,@(mapcar (lambda (f)
                     (let ((acc (gfx-sym 'gfx (gff-slot f))))
                       (if (and (gff-index f) (not (gff-count f)))
                           `(dotimes (i ,(gff-index f))
                              (setq h (present-mix h ,(value f `(aref (,acc gfx) i)))))
                           `(setq h (present-mix h ,(value f `(,acc gfx)))))))
                   (funcall fields-fn))
         h))))

(defmacro define-present-copy-gfx ()
  `(defun present-copy-gfx (to from)
     "every field of FROM into TO"
     (declare (type gfx to from))
     ,@(mapcar (lambda (f)
                 (let ((acc (gfx-sym 'gfx (gff-slot f))))
                   (if (and (gff-index f) (not (gff-count f)))
                       `(dotimes (i ,(gff-index f)) (setf (aref (,acc to) i) (aref (,acc from) i)))
                       `(setf (,acc to) (,acc from)))))
               *gfx-fields*)
     nil))
(define-present-copy-gfx)

(defmacro define-present-surface-names ()
  "PRESENT-SURFACE-NAME and PRESENT-SURFACE-DEPTH-P of the guests' surface formats, as case tables"
  (let ((fs (remove-if-not (lambda (f) (and (not (tf-host f)) (intersection '(:color :depth) (tf-usage f))))
                           *texfmts*)))
    `(progn
       (defun present-surface-name (code)
         "the name of surface format CODE"
         (declare (type u32 code))
         (case code ,@(mapcar (lambda (f) `(,(tf-code f) ,(string-downcase (symbol-name (tf-name f))))) fs)
           (otherwise "?")))
       (defun present-surface-depth-p (code)
         "1 when surface format CODE is a depth (and stencil) format"
         (declare (type u32 code))
         (case code (,(mapcar #'tf-code (remove-if-not (lambda (f) (member :depth (tf-usage f))) fs)) 1)
           (otherwise 0))))))
(define-present-surface-names)

(defun present-reset-common (p)
  "Reset backend-neutral fields of PRESENT P"
  (declare (type present p))
  (setf (pr-open p) 0 (pr-quit p) 0 (pr-cb p) 0 (pr-upload p) 0 (pr-pass-open p) 0 (pr-pass-count p) 0
        (pr-pass-depth p) 0 (pr-pass-width p) 0 (pr-pass-height p) 0 (pr-target-count p) 0
        (pr-target-next p) 0 (pr-target-stamp p) 0 (pr-pipe-count p) 0 (pr-pipe-next p) 0 (pr-pipeline p) 0 (pr-frames p) 0 (pr-uploads p) 0
        (pr-draws p) 0 (pr-clears p) 0 (pr-skipped p) 0 (pr-pic-image p) 0 (pr-pic-width p) 0
        (pr-pic-height p) 0 (pr-no-format p) 0 (pr-no-format-said p) 0 (pr-aspect-w p) 0 (pr-aspect-h p) 0
        (pr-place p) 0 (pr-in-flight p) 1 (pr-slot p) 0 (pr-upload-limit p) 0
        (pr-pipe-retired-count p) 0 (pr-pipe-retired-prev-count p) 0
        (pr-mod-retired-count p) 0 (pr-mod-retired-prev-count p) 0)
  (dotimes (i 8) (setf (aref (pr-skip-why p) i) 0 (aref (pr-no-format-codes p) i) 0))
  (dotimes (i 4) (setf (aref (pr-pass-color p) i) 0))
  (dotimes (i (present-targets))
    (setf (aref (pr-target-layers p) i) 1 (aref (pr-target-use p) i) 0))
  (dotimes (i (present-max-images)) (setf (aref (pr-sampled p) i) 0))
  nil)

(defun present-upload-chunk-at (p at)
  "fill the upload space from AT within the active slot's range"
  (declare (type present p) (type u32 at))
  (let* ((chunk (max 1 (pr-upload-chunk p)))
         (k (floor at chunk))
         (chunk-end (* (+ k 1) chunk)))
    (setf (pr-upload p) at
          (pr-upload-size p) (min (pr-upload-limit p) chunk-end)
          (pr-upload-buffer p) (aref (pr-upload-buffers p) (min k 7))))
  nil)

(defun present-upload-room (p bytes)
  "BYTES of room in the chunk being filled, or the next chunk in the active slot (if there is one)"
  (declare (type present p) (type u32 bytes))
  (when (and (> (+ (pr-upload p) bytes) (pr-upload-size p)) (< (pr-upload-size p) (pr-upload-limit p)))
    (present-upload-chunk-at p (pr-upload-size p)))
  nil)

(defun present-upload-buffer-of (p at)
  "the buffer of the chunk that offset AT of the upload space falls in"
  (declare (type present p) (type u32 at))
  (aref (pr-upload-buffers p) (min 7 (floor at (max 1 (pr-upload-chunk p))))))

(defun present-upload-local (p at)
  "offset AT of the upload space in its chunk's buffer"
  (declare (type present p) (type u32 at))
  (mod at (max 1 (pr-upload-chunk p))))

(defun present-fit-rect (sw sh aw ah)
  "the place of a picture of aspect AW:AH in a shown image SW x SH: the largest of that shape, centred, as x |
   y << 16 | w << 32 | h << 48; 0 (all of it) when AW or AH is 0"
  (declare (type u32 sw sh aw ah))
  (if (or (= aw 0) (= ah 0) (= sw 0) (= sh 0))
      0
      (let* ((wide (if (> (* sw ah) (* sh aw)) 1 0))
             (w (if (= wide 1) (min sw (floor (+ (* sh aw) (floor ah 2)) ah)) sw))
             (h (if (= wide 1) sh (min sh (floor (+ (* sw ah) (floor aw 2)) aw))))
             (x (floor (- sw w) 2)) (y (floor (- sh h) 2)))
        (declare (type u64 w h x y))
        (logior (ldb (byte 16 0) x) (ash (ldb (byte 16 0) y) 16) (ash (ldb (byte 16 0) w) 32)
                (ash (ldb (byte 16 0) h) 48)))))

(defun present-note-no-format (p width height format backend)
  "Count missing format and log once per surface format code -> 1 if newly reported, 0 if already said"
  (declare (type present p) (type u32 width height format) (type string backend))
  (setf (pr-no-format p) (+ (pr-no-format p) 1))
  (dotimes (i (pr-no-format-said p))
    (when (= (aref (pr-no-format-codes p) i) format)
      (return-from present-note-no-format 0)))
  (when (< (pr-no-format-said p) 8)
    (setf (aref (pr-no-format-codes p) (pr-no-format-said p)) format
          (pr-no-format-said p) (+ (pr-no-format-said p) 1))
    (host-write-string "present: render target ")
    (host-write-udec width) (host-write-string "x") (host-write-udec height)
    (host-write-string " of surface format ")
    (host-write-string (present-surface-name format))
    (host-write-string " (#x") (host-write-hex format 5)
    (host-write-string ") has no ")
    (host-write-string backend)
    (host-write-string " format under this build's limits; not made")
    (host-newline)
    (return-from present-note-no-format 1))
  0)

(defun present-target-find-slot (p address width height format)
  "Find cached render target slot matching ADDRESS, WIDTH, HEIGHT, FORMAT -> slot or -1"
  (declare (type present p) (type u64 address) (type u32 width height format))
  (dotimes (i (pr-target-count p))
    (when (and (= (aref (pr-target-address p) i) address) (= (aref (pr-target-format p) i) format)
               (= (aref (pr-target-width p) i) width) (= (aref (pr-target-height p) i) height))
      (return-from present-target-find-slot i)))
  -1)

(defun present-target-find (p address width height format)
  "Find cached render target image id matching ADDRESS, WIDTH, HEIGHT, FORMAT -> image id or 0"
  (declare (type present p) (type u64 address) (type u32 width height format))
  (let ((slot (present-target-find-slot p address width height format)))
    (declare (type s32 slot))
    (if (< slot 0) 0 (aref (pr-target-image p) slot))))

(defun present-target-store (p address width height format image &optional (layers 1))
  "Store IMAGE in render target cache -> evicted image id or 0"
  (declare (type present p) (type u64 address) (type u32 width height format image layers))
  (let* ((slot (if (< (pr-target-count p) (present-targets))
                   (prog1 (pr-target-count p) (setf (pr-target-count p) (+ (pr-target-count p) 1)))
                   (prog1 (pr-target-next p)
                     (setf (pr-target-next p) (mod (+ (pr-target-next p) 1) (present-targets))))))
         (evicted (aref (pr-target-image p) slot)))
    (declare (type u32 slot evicted))
    (let ((stamp (wrap 32 (+ (pr-target-stamp p) 1))))
      (setf (pr-target-stamp p) stamp
            (aref (pr-target-address p) slot) address
            (aref (pr-target-format p) slot) format
            (aref (pr-target-width p) slot) width
            (aref (pr-target-height p) slot) height
            (aref (pr-target-image p) slot) image
            (aref (pr-target-layers p) slot) layers
            (aref (pr-target-use p) slot) stamp))
    evicted))

(defun present-align (p)
  (declare (type present p))
  (setf (pr-upload p) (logand (+ (pr-upload p) 15) (lognot 15)))
  (pr-upload p))

(defun present-pipeline-find (p key)
  "Find cached pipeline handle matching KEY -> handle or 0"
  (declare (type present p) (type u64 key))
  (dotimes (i (pr-pipe-count p))
    (when (and (/= (aref (pr-pipe-handle p) i) 0) (= (aref (pr-pipe-key p) i) key))
      (return-from present-pipeline-find (aref (pr-pipe-handle p) i))))
  0)

(defun present-pipeline-room-p (p)
  "T when the cache can take one more pipeline in this frame"
  (declare (type present p))
  (or (< (pr-pipe-count p) (present-pipelines)) (< (pr-pipe-retired-count p) (present-pipelines))))

(defun present-pipeline-store (p key handle &optional (vs 0) (fs 0))
  "keep HANDLE under KEY: in a free slot, else in the next by round robin, whose pipeline is retired (destroyed when
   the next frame begins, the GPU done with this one)"
  (declare (type present p) (type u64 key handle vs fs))
  (let ((slot (if (< (pr-pipe-count p) (present-pipelines))
                  (prog1 (pr-pipe-count p) (setf (pr-pipe-count p) (+ (pr-pipe-count p) 1)))
                  (let ((s (pr-pipe-next p)))
                    (setf (pr-pipe-next p) (mod (+ s 1) (present-pipelines)))
                    (unless (= (aref (pr-pipe-handle p) s) 0)
                      (setf (aref (pr-pipe-retired p) (pr-pipe-retired-count p)) (aref (pr-pipe-handle p) s)
                            (pr-pipe-retired-count p) (+ (pr-pipe-retired-count p) 1)))
                    s))))
    (setf (aref (pr-pipe-key p) slot) key (aref (pr-pipe-handle p) slot) handle
          (aref (pr-pipe-vs p) slot) vs (aref (pr-pipe-fs p) slot) fs)
    nil))

(defun present-skip (p why)
  "a draw not made; WHY counts in PR-SKIP-WHY: 0 programs, 1 no rendering or an empty
   viewport or scissor, 2 indices, 3 vertex input, 4 pipeline"
  (declare (type present p) (type u8 why))
  (setf (pr-skipped p) (+ (pr-skipped p) 1)
        (aref (pr-skip-why p) why) (+ (aref (pr-skip-why p) why) 1))
  nil)
